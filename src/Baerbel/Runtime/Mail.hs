{-# LANGUAGE DeriveFunctor #-}
module Baerbel.Runtime.Mail
  ( Mail(..), OwnerMail(..), NoteDelivery, withMail, ownerMailTools, runMailWorker, QueueAction(..), pollMail, forwardMail, sendFromOwner ) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Call (Call)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.JSON (decodeValue)
import Baerbel.Core.Mail
import Baerbel.Core.MailConfig (MailConfig(..))
import Baerbel.Core.MailTask (reportDraft)
import Baerbel.Core.MIME (transcriptFile)
import Baerbel.Runtime.Effects (within)
import Baerbel.Runtime.Port.HTTP (Client, rawSend)
import Baerbel.Runtime.InboundMime (Reader, TextPart(PlainText), withMimeReader)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Ledger (accountLedger, durable)
import Baerbel.Runtime.MailAWS
import Baerbel.Runtime.MailTasks (AccountCall, ContactLookup, PhoneTask(..), PhoneInstruction(..), emailCommand, messageText, phoneCommand)
import Baerbel.Runtime.Store.Mail
import Baerbel.Runtime.Store.Mailbox (ensureAccountMailboxes)
import Baerbel.Runtime.OutboundCall (PlaceCall)
import Baerbel.Runtime.Provider (Execute)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTQueueIO, newTVarIO, readTQueue, stateTVar, writeTQueue)
import Control.Exception (mask, onException)
import Control.Monad (forever, unless, void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson (FromJSON(..), Value, object, withObject, (.:), (.:?), (.!=), (.=))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime)

data Mail = Mail
  { mailDomain :: Text, mailConfigBucket :: Text, mailDailyLimit :: Int, mailAPI :: MailAWS
  , parseMIME :: ByteString -> IO (Result Text)
  , mailReport :: Report
  -- Queue a task the owner gave by phone; the task worker runs it after the call.
  , mailDelegate :: PhoneTask -> IO ()
  }

withMail :: Client -> Maybe MailConfig -> Database -> Report -> PlaceCall -> AccountCall -> ContactLookup -> (Maybe Mail -> IO a) -> IO a
withMail _ Nothing _ _ _ _ _ action = action Nothing
withMail client (Just conf) database report place callFor contacts action = withMimeReader (either stopped initialize)
  where
    MailConfig domain bucket region queue limit keys target names taskLimit limits = conf
    timeout = secondsToMicros taskLimit
    send = rawSend client
    aws = mailAWS send limits region keys bucket queue
    initialize parse = ensureAccountMailboxes database >>= either stopped (const start)
      where start = newTQueueIO >>= launch parse
    launch parse tasks = report "mail_worker_started" [] *> withAsync worker runTasks
      where
        mail = Mail domain bucket limit aws (parse PlainText) report (atomically . writeTQueue tasks)
        worker = runMailWorker (pruneAndPoll parse) (threadDelay . secondsToMicros) logFailure
        taskWorker = forever (atomically (readTQueue tasks) >>= runPhoneTask)
        runTasks _ = withAsync taskWorker (const (action (Just mail)))
    runPhoneTask task = getCurrentTime >>= run >>= either failed finished
      where
        run now = within deadline timeout (phoneCommand callFor contacts domain limit report send aws place now task)
        deadline = failure "phone_task_deadline"
        failed err = report "phone_task_failed" ["error" .= failureCode err]
        finished _ = report "phone_task_finished" []
    pruneAndPoll parse = runExceptT (prune *> ExceptT (pollMail aws bucket index report))
      where
        prune = lift getCurrentTime >>= ExceptT . pruneMail database
        deadline = failure "mail_task_deadline"
        index time message = runExceptT (ExceptT (indexMail database domain time message) >>= afterIndex)
          where
            afterIndex count = unless (count == 0) (dispatch time message) *> fmap (count <$) (ExceptT forward)
            forward = forwardMail database report aws parse names domain target message
        dispatch time message = ExceptT (within deadline timeout command)
          where command = emailCommand callFor contacts database domain limit report send aws place parse time message
    stopped err = report "mail_worker_unavailable" ["error" .= failureCode err] >> action Nothing
    logFailure err = report "mail_worker_retry" ["error" .= failureCode err]

-- A confirmed SES rejection allows a fresh attempt. After a lost response or
-- interruption the receipt prevents another submission on queue redelivery.
forwardMail :: Database -> Report -> MailAWS -> Reader -> [Text] -> Text -> Text -> Notification -> IO (Result (QueueAction ()))
forwardMail database report aws parse names domain target message = case forwardedPrefixes names domain message of
  [] -> pure (Right (Acknowledge ()))
  alias : _ -> runExceptT (receipt forwardStatus >>= resume (prepare alias))
  where
    receipt lookupState = lift getCurrentTime >>= ExceptT . lookupState database message
    resume _ PendingForward = pure Defer
    resume _ AcceptedForward = pure (Acknowledge ())
    resume _ UncertainForward = Acknowledge <$> lift unknown
    resume action NewForward = action
    prepare alias = ExceptT (fetchMail aws (mailKey message)) >>= ExceptT . messageText parse >>= claim alias
    claim alias text = receipt reserveForward >>= resume (Acknowledge <$> submit sender draft)
      where
        sender = forwardSender domain alias message
        draft = forwardDraft target message text
    submit sender draft = ExceptT $ mask $ \restore ->
      (restore (submitMail aws sender draft) `onException` interrupted) >>= runExceptT . finish
    interrupted = void (finishForward database message (Left (Failure "mail_forward_interrupted" True)))
    finish result = ExceptT (finishForward database message result) *> case result of
      Right _ -> lift (report "mail_forwarded" [])
      Left issue | failureUncertain issue -> lift unknown
                 | otherwise -> except (Left issue)
    unknown = report "mail_forward_outcome_unknown" ["message_id" .= mailId message]

runMailWorker :: IO (Result ()) -> (Int -> IO ()) -> (Failure -> IO ()) -> IO ()
runMailWorker poll wait report = next 1
  where
    next delay = poll >>= either (retry delay) (const (next 1))
    retry delay err = report err *> wait delay *> next slower
      where slower = min 60 (delay * 2)

data QueueAction a = Acknowledge a | Defer deriving (Functor)

pollMail :: MailAWS -> Text -> (UTCTime -> Notification -> IO (Result (QueueAction Int))) -> Report -> IO (Result ())
pollMail aws bucket index report = runExceptT (ExceptT (receiveMail aws) >>= mapM_ handle)
  where
    handle message = case notification bucket (queueBody message) of
      Left _ -> acknowledge (report "mail_notification_rejected" [])
      Right mail -> lift getCurrentTime >>= ExceptT . flip index mail >>= complete
      where
        acknowledge logged = ExceptT (acknowledgeMail aws (queueReceipt message)) *> lift logged
        complete Defer = pure ()
        complete (Acknowledge count) = acknowledge (report "mail_notification_indexed" ["matched_accounts" .= count])

type NoteDelivery = Text -> Text -> Text -> IO (Result Value)

data OwnerMail = OwnerMail
  { executeMail :: Execute, observeMail :: Value -> IO (), queueMeeting :: Text -> Text -> IO ()
  , deliverNote :: NoteDelivery }

ownerMailTools :: Mail -> AccountStore -> Call -> IO OwnerMail
ownerMailTools mail store call = tools <$> newTVarIO initialSpeech
  where
    tools speech = OwnerMail (ownerTool mail store consume) observe meeting (sendNote mail store call)
      where
        observe event = atomically (modifyTVar' speech (observeSpeech event))
        consume instruction quote = atomically (stateTVar speech (useInstruction instruction quote))
    meeting ident transcript = mailDelegate mail (PhoneTask store ident (Meeting transcript))

-- Keep the note's content out of the delivery log. The ledger fingerprints
-- the inputs and stores the outcome so an interrupted send is never repeated.
sendNote :: Mail -> AccountStore -> Call -> NoteDelivery
sendNote mail store call ident transcript summary = first noteIssue <$> durable ledger key "owner_note" payload submit
  where
    -- Existing owner-note IDs live in this receipt namespace, including on
    -- installations that predate SES delivery. Reusing it prevents a resend.
    ledger = accountLedger store "gmail"
    key = "owner-note:" <> ident
    payload = object ["transcript" .= transcript, "summary" .= summary]
    file = transcriptFile "note-transcript.txt" transcript
    draft (email, _) = reportDraft call email "" summary [file]
    submit = first noteIssue <$> runExceptT (ExceptT (taskContact store) >>= except . draft >>= send)
    send message = sent <$ (lift getCurrentTime >>= submitAt message)
    submitAt message now = ExceptT (sendFromOwner (mailReport mail) (mailAPI mail) (mailDomain mail) (mailDailyLimit mail) store now key message)
    sent = object ["status" .= ("ok" :: Text), "result" .= ("sent" :: Text)]

noteIssue :: Failure -> Failure
noteIssue issue
  | failureUncertain issue = Failure "note_send_outcome_unknown_do_not_retry" True
  | otherwise = failure "note_send_failed"

data SendArgs = SendArgs Text Draft
instance FromJSON SendArgs where
  parseJSON value = withObject "mail send" parse value
    where parse o = SendArgs <$> o .: "instruction" <*> parseJSON value

data TaskArgs = TaskArgs Text Text (Maybe ReportChannel)
instance FromJSON TaskArgs where
  parseJSON = withObject "task delegation" $ \o ->
    TaskArgs <$> o .: "instruction" <*> o .: "task" <*> o .:? "report" .!= Nothing

newtype ReadArgs = ReadArgs Text
instance FromJSON ReadArgs where
  parseJSON = withObject "mail read" (fmap ReadArgs . (.: "reference"))

ownerTool :: Mail -> AccountStore -> (Instruction -> Text -> IO Bool) -> Execute
ownerTool mail store consume name args ident = runExceptT $ case name of
  "mail_address" -> address <$> addressed
  "mail_list" -> addressed >> list
  "mail_read" -> addressed >> except (decodeValue "mail_reference_invalid" args) >>= readMessage
  "mail_send" -> except (decodeValue "mail_draft_invalid" args) >>= send
  "task_delegate" -> except (decodeValue "task_invalid" args) >>= delegate
  _ -> except (Left (failure "tool_unavailable"))
  where
    addressed = ExceptT (mailPrefix store)
    instructed action quote = lift (consume action quote) >>= flip unless denied
    denied = except (Left (failure "mail_owner_instruction_required"))
    delegate (TaskArgs quote task channel) = instructed DelegateTask quote *> (queued <$ lift (mailDelegate mail instruction))
      where
        instruction = PhoneTask store ident (Delegation (T.take 2000 task) channel)
        queued = result ["queued" .= True]
    address prefix = result ["address" .= emailAddress (mailDomain mail) prefix]
    list = lift getCurrentTime >>= fmap listed . ExceptT . listMail store
      where listed messages = result ["messages" .= map mailSummary messages]
    readMessage (ReadArgs ref) = rendered <$> (lift getCurrentTime >>= locate >>= fetch >>= ExceptT . parseMIME mail)
      where
        locate now = ExceptT (mailObject store now ref)
        fetch (bucket, key)
          | bucket == mailConfigBucket mail = ExceptT (fetchMail (mailAPI mail) key)
          | otherwise = except (Left (failure "mail_message_unavailable"))
        rendered body = result ["untrusted_plain_text" .= body]
    send (SendArgs quote draft) = instructed SendMail quote *> (lift getCurrentTime >>= fmap accepted . ExceptT . submit)
      where
        submit now = sendFromOwner (mailReport mail) (mailAPI mail) (mailDomain mail) (mailDailyLimit mail) store now ident draft
        accepted message = result ["accepted_by_ses" .= True, "message_id" .= message]
    result fields = object (("status" .= ("ok" :: Text)) : fields)

sendFromOwner :: Report -> MailAWS -> Text -> Int -> AccountStore -> UTCTime -> Text -> Draft -> IO (Result Text)
sendFromOwner report aws domain limit store now ident draft = runExceptT (ExceptT reserved >>= ExceptT . submit)
  where
    reserved = reserveMail store limit now ident
    submit prefix = submitAccountMail report store aws (baerbelSender domain prefix) draft
