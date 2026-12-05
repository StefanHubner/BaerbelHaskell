module Baerbel.Runtime.Mail
  ( Mail(..), withMail, ownerMailTools, runMailWorker, pollMail, sendFromOwner ) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.JSON (decodeValue)
import Baerbel.Core.Mail
import Baerbel.Core.MailConfig (MailConfig(..))
import Baerbel.Runtime.Effects (continue, within)
import Baerbel.Runtime.HTTP (newRawSender)
import Baerbel.Runtime.InboundMime (TextPart(PlainText), withMimeReader)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.MailAWS
import Baerbel.Runtime.MailTasks (AccountCall, ContactLookup, PhoneTask(..), emailCommand, messageText, phoneCommand)
import Baerbel.Runtime.Store.Mail
import Baerbel.Runtime.Store.Portal (initializePortal)
import Baerbel.Runtime.OutboundCall (PlaceCall)
import Baerbel.Runtime.Provider (Execute)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM (atomically, modifyTVar', newTQueueIO, newTVarIO, readTQueue, stateTVar, writeTQueue)
import Control.Monad (forever)
import Data.Aeson (FromJSON(..), Value, object, withObject, (.:), (.:?), (.!=), (.=))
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

withMail :: Maybe MailConfig -> Database -> Report -> PlaceCall -> AccountCall -> ContactLookup -> (Maybe Mail -> IO a) -> IO a
withMail Nothing _ _ _ _ _ action = action Nothing
withMail (Just conf) database report place callFor contacts action = withMimeReader (either stopped initialize)
  where
    MailConfig domain bucket region queue limit keys target names taskLimit phoneLimit = conf
    initialize parse = do
      initialized <- initializePortal database
      either stopped (const start) initialized
      where
        start = do
          send <- newRawSender
          tasks <- newTQueueIO
          let aws = mailAWS send region keys bucket queue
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
    pruneAndPoll aws send parse = do
      now <- getCurrentTime
      pruned <- pruneMail database now
      let index time message = do
            indexed <- indexMail database domain time message
            dispatched <- continue (dispatch time message) indexed
            continue (\count -> fmap (fmap (const count)) (forwardMail aws parse message)) dispatched
          dispatch time message count
            | count == 0 = pure (Right count)
            | otherwise = do
                let command = emailCommand callFor contacts database domain limit report send aws place parse time message
                    deadline = failure "mail_task_deadline"
                fmap (fmap (const count)) (within deadline (secondsToMicros taskLimit) command)
      continue (const (pollMail aws bucket index report)) pruned
    -- Mail to a forwarded username goes on as text to the forwarding address,
    -- sent from the first forwarded address it was written to.
    forwardMail aws parse message = case forwardedPrefixes names domain message of
      [] -> pure (Right ())
      alias : _ -> do
        raw <- fetchMail aws (mailKey message)
        text <- continue (messageText parse) raw
        sent <- continue (submitMail aws (forwardSender domain alias message) . forwardDraft target message) text
        continue (const (report "mail_forwarded" [] >> pure (Right ()))) sent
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
pollMail aws bucket index report = receiveMail aws >>= continue each
  where
    each [] = pure (Right ())
    each (message : rest) = do
      processed <- process message
      saved <- continue (acknowledge message) processed
      continue (const (each rest)) saved
    acknowledge message outcome = do
      ack <- acknowledgeMail aws (queueReceipt message)
      continue (const (logOutcome outcome >> pure (Right ()))) ack
    logOutcome Nothing = report "mail_notification_rejected" []
    logOutcome (Just accounts) = report "mail_notification_indexed" ["matched_accounts" .= accounts]
    process message = case notification bucket (queueBody message) of
      Left _ -> pure (Right Nothing)
      Right mail -> do
        now <- getCurrentTime
        fmap (fmap Just) (index now mail)

ownerMailTools :: Mail -> AccountStore -> IO (Execute, Value -> IO (), Text -> Text -> IO ())
ownerMailTools mail store = do
  speech <- newTVarIO initialSpeech
  let observe event = atomically (modifyTVar' speech (observeSpeech event))
      consume quote = atomically (stateTVar speech (useInstruction quote))
      execute = ownerTool mail store consume
      -- Run by the task worker like a task given on the phone; the result goes by email.
      emailTask ident text = mailDelegate mail (PhoneTask store ident text (Just ReportByEmail))
  pure (execute, observe, emailTask)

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
ownerTool mail store consume name args ident = case name of
  "mail_address" -> fmap (fmap address) (mailPrefix store)
  "mail_list" -> withAddress $ do
    now <- getCurrentTime
    fmap (fmap summaries) (listMail store now)
  "mail_read" -> withAddress (continue readMessage (decodeValue "mail_reference_invalid" args))
  "mail_send" -> continue send (decodeValue "mail_draft_invalid" args)
  "task_delegate" -> continue delegate (decodeValue "task_invalid" args)
  _ -> pure (Left (failure "tool_unavailable"))
  where
    delegate (TaskArgs quote task channel) = do
      allowed <- consume quote
      if allowed
        then mailDelegate mail (PhoneTask store ident (T.take 2000 task) channel) >> pure (Right (result ["queued" .= True]))
        else pure (Left (failure "mail_owner_instruction_required"))
    withAddress action = mailPrefix store >>= continue (const action)
    address prefix = result ["address" .= emailAddress (mailDomain mail) prefix]
    summaries messages = result ["messages" .= map mailSummary messages]
    readMessage (ReadArgs ref) = do
      now <- getCurrentTime
      located <- mailObject store now ref
      continue readObject located
    readObject (bucket, key)
      | bucket == mailConfigBucket mail = do
          raw <- fetchMail (mailAPI mail) key
          text <- continue (parseMIME mail) raw
          pure (fmap (\body -> result ["untrusted_plain_text" .= body]) text)
      | otherwise = pure (Left (failure "mail_message_unavailable"))
    send (SendArgs quote draft) = do
      allowed <- consume quote
      if allowed then submit draft else pure (Left (failure "mail_owner_instruction_required"))
    submit draft = do
      now <- getCurrentTime
      sent <- sendFromOwner (mailAPI mail) (mailDomain mail) (mailDailyLimit mail) store now ident draft
      pure (fmap (\message -> result ["accepted_by_ses" .= True, "message_id" .= message]) sent)
    result fields = object (("status" .= ("ok" :: Text)) : fields)

sendFromOwner :: MailAWS -> Text -> Int -> AccountStore -> UTCTime -> Text -> Draft -> IO (Result Text)
sendFromOwner aws domain limit store now ident draft = do
  reserved <- reserveMail store limit now ident
  continue send reserved
  where
    send prefix = submitMail aws (baerbelSender domain prefix) draft
