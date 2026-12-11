module Baerbel.Runtime.Mail
  ( Mail(..), OwnerMail(..), NoteDelivery, withMail, ownerMailTools, runMailWorker, pollMail, sendFromOwner ) where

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
import Baerbel.Runtime.InboundMime (TextPart(PlainText), withMimeReader)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Ledger (accountLedger, durable)
import Baerbel.Runtime.MailAWS
import Baerbel.Runtime.MailTasks (AccountCall, ContactLookup, PhoneTask(..), PhoneInstruction(..), emailCommand, messageText, phoneCommand)
import Baerbel.Runtime.Store.Mail
import Baerbel.Runtime.Store.Portal (initializePortal)
import Baerbel.Runtime.OutboundCall (PlaceCall)
import Baerbel.Runtime.Provider (Execute)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTQueueIO, newTVarIO, readTQueue, stateTVar, writeTQueue)
import Control.Monad (forever, unless)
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
  -- Queue a task the owner gave by phone; the task worker runs it after the call.
  , mailDelegate :: PhoneTask -> IO ()
  }

withMail :: Client -> Maybe MailConfig -> Database -> Report -> PlaceCall -> AccountCall -> ContactLookup -> (Maybe Mail -> IO a) -> IO a
withMail _ Nothing _ _ _ _ _ action = action Nothing
withMail client (Just conf) database report place callFor contacts action = withMimeReader (either stopped initialize)
  where
    MailConfig domain bucket region queue limit keys target names taskLimit phoneLimit limits = conf
    initialize parse = do
      initialized <- initializePortal database
      either stopped (const start) initialized
      where
        start = do
          tasks <- newTQueueIO
          let send = rawSend client
              aws = mailAWS send limits region keys bucket queue
              mail = Mail domain bucket limit aws (parse PlainText) (atomically . writeTQueue tasks)
              worker = runMailWorker (pruneAndPoll aws send parse) (threadDelay . secondsToMicros) logFailure
              taskWorker = forever (atomically (readTQueue tasks) >>= runPhoneTask aws send)
          report "mail_worker_started" []
          withAsync worker (\_ -> withAsync taskWorker (const (action (Just mail))))
    runPhoneTask aws send task = do
      now <- getCurrentTime
      let command = phoneCommand callFor contacts domain limit report send aws place now task
      result <- within (failure "phone_task_deadline") (secondsToMicros phoneLimit) command
      either (\err -> report "phone_task_failed" ["error" .= failureCode err]) (const (report "phone_task_finished" [])) result
    pruneAndPoll aws send parse = runExceptT $ do
      now <- lift getCurrentTime
      ExceptT (pruneMail database now)
      ExceptT (pollMail aws bucket index report)
      where
        deadline = failure "mail_task_deadline"
        index time message = runExceptT $ do
          count <- ExceptT (indexMail database domain time message)
          unless (count == 0) (dispatch time message)
          ExceptT (forwardMail aws parse message)
          pure count
        dispatch time message = do
          let command = emailCommand callFor contacts database domain limit report send aws place parse time message
          ExceptT (within deadline (secondsToMicros taskLimit) command)
    -- Mail to a forwarded username goes on as text to the forwarding address,
    -- sent from the first forwarded address it was written to.
    forwardMail aws parse message = case forwardedPrefixes names domain message of
      [] -> pure (Right ())
      alias : _ -> runExceptT $ do
        raw <- ExceptT (fetchMail aws (mailKey message))
        text <- ExceptT (messageText parse raw)
        let draft = forwardDraft target message text
        _ <- ExceptT (submitMail aws (forwardSender domain alias message) draft)
        lift (report "mail_forwarded" [])
    stopped err = report "mail_worker_unavailable" ["error" .= failureCode err] >> action Nothing
    logFailure err = report "mail_worker_retry" ["error" .= failureCode err]

runMailWorker :: IO (Result ()) -> (Int -> IO ()) -> (Failure -> IO ()) -> IO ()
runMailWorker poll wait report = next 1
  where
    next delay = do
      result <- poll
      case result of
        Right () -> next 1
        Left err -> do
          report err
          wait delay
          let slower = min 60 (delay * 2)
          next slower

pollMail :: MailAWS -> Text -> (UTCTime -> Notification -> IO (Result Int)) -> Report -> IO (Result ())
pollMail aws bucket index report = runExceptT (ExceptT (receiveMail aws) >>= mapM_ handle)
  where
    handle message = do
      outcome <- process message
      ExceptT (acknowledgeMail aws (queueReceipt message))
      lift (logOutcome outcome)
    logOutcome Nothing = report "mail_notification_rejected" []
    logOutcome (Just accounts) = report "mail_notification_indexed" ["matched_accounts" .= accounts]
    process message = case notification bucket (queueBody message) of
      Left _ -> pure Nothing
      Right mail -> do
        now <- lift getCurrentTime
        Just <$> ExceptT (index now mail)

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
        consume quote = atomically (stateTVar speech (useInstruction quote))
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
    submitAt message now = ExceptT (sendFromOwner (mailAPI mail) (mailDomain mail) (mailDailyLimit mail) store now key message)
    sent = object ["status" .= ("ok" :: Text), "result" .= ("sent" :: Text)]

noteIssue :: Failure -> Failure
noteIssue issue
  | failureUncertain issue = Failure "note_send_outcome_unknown_do_not_retry" True
  | otherwise = failure "note_send_failed"

useInstruction :: Text -> Speech -> (Bool, Speech)
useInstruction quote speech
  | authorizeSend quote speech = (True, speech {speechUsed = True})
  | otherwise = (False, speech)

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

ownerTool :: Mail -> AccountStore -> (Text -> IO Bool) -> Execute
ownerTool mail store consume name args ident = runExceptT $ case name of
  "mail_address" -> address <$> ExceptT (mailPrefix store)
  "mail_list" -> addressed >> list
  "mail_read" -> addressed >> except (decodeValue "mail_reference_invalid" args) >>= readMessage
  "mail_send" -> except (decodeValue "mail_draft_invalid" args) >>= send
  "task_delegate" -> except (decodeValue "task_invalid" args) >>= delegate
  _ -> except (Left (failure "tool_unavailable"))
  where
    addressed = ExceptT (mailPrefix store)
    instructed quote = do
      allowed <- lift (consume quote)
      unless allowed (except (Left (failure "mail_owner_instruction_required")))
    delegate (TaskArgs quote task channel) = do
      instructed quote
      lift (mailDelegate mail (PhoneTask store ident (Delegation (T.take 2000 task) channel)))
      pure (result ["queued" .= True])
    address prefix = result ["address" .= emailAddress (mailDomain mail) prefix]
    list = do
      now <- lift getCurrentTime
      messages <- ExceptT (listMail store now)
      pure (result ["messages" .= map mailSummary messages])
    readMessage (ReadArgs ref) = do
      now <- lift getCurrentTime
      (bucket, key) <- ExceptT (mailObject store now ref)
      unless (bucket == mailConfigBucket mail) (except (Left (failure "mail_message_unavailable")))
      raw <- ExceptT (fetchMail (mailAPI mail) key)
      body <- ExceptT (parseMIME mail raw)
      pure (result ["untrusted_plain_text" .= body])
    send (SendArgs quote draft) = do
      instructed quote
      now <- lift getCurrentTime
      message <- ExceptT (sendFromOwner (mailAPI mail) (mailDomain mail) (mailDailyLimit mail) store now ident draft)
      pure (result ["accepted_by_ses" .= True, "message_id" .= message])
    result fields = object (("status" .= ("ok" :: Text)) : fields)

sendFromOwner :: MailAWS -> Text -> Int -> AccountStore -> UTCTime -> Text -> Draft -> IO (Result Text)
sendFromOwner aws domain limit store now ident draft = runExceptT $ do
  prefix <- ExceptT (reserveMail store limit now ident)
  ExceptT (submitMail aws (baerbelSender domain prefix) draft)
