module Baerbel.Runtime.Trace (Reports(reportEvent), CallRole(..), callKind, observeCall, withTrace) where

import Baerbel.Core.Error (Failure(..), Result)
import Baerbel.Core.Logging (Traced, traced, projectSpeech)
import Baerbel.Core.JSON (textField)
import Baerbel.Runtime.Logging (Report, reportMetadata)
import Control.Applicative ((<|>))
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM (atomically, check, flushTQueue, newTQueueIO, newTVarIO, readTQueue, readTVar, writeTQueue, writeTVar)
import Control.Exception (finally)
import Control.Monad (when)
import Data.Aeson (Value, (.=))
import Data.Text (Text)
import Data.Time (getCurrentTime)

data Reports = Reports
  { reportEvent :: Report
  , reportSpeech :: CallRole -> Report }

data CallRole = OwnerCall | ScreenedCall | TaskCall deriving (Eq)

callKind :: CallRole -> Text
callKind OwnerCall = "owner"
callKind ScreenedCall = "public"
callKind TaskCall = "task"

-- The journal records owner speech. Other call dialogue goes directly to the same database writer.
observeCall :: CallRole -> Reports -> Report -> Text -> Text -> Value -> IO ()
observeCall role reports metered account call event = case projectSpeech event of
  Just (name, fields) -> reportSpeech reports role name ("account" .= account : "call_id" .= call : fields)
  Nothing | role == TaskCall && not closed -> pure ()
          | otherwise -> reportMetadata (role == OwnerCall) metered call event
  where closed = textField "type" event == Just "phone.session_closed"

-- Reports every account's events to the database too, kept for the given days. A writer of its own saves them, so that
-- no call waits for the database; it saves what is left when the action ends.
withTrace :: ([Traced] -> IO (Result ())) -> Report -> (Reports -> IO a) -> IO a
withTrace persist output action = ((,) <$> newTQueueIO <*> newTVarIO False) >>= uncurry run
  where
    run events closed = withAsync writer use
      where
        enqueue name fields = getCurrentTime >>= atomically . mapM_ (writeTQueue events) . entries
          where entries now = traced now name fields
        report name fields = output name fields *> enqueue name fields
        speech role name fields = enqueue name fields *> when (role == OwnerCall) (output name fields)
        batch = (:) <$> readTQueue events <*> flushTQueue events
        next = (Just <$> batch) <|> (Nothing <$ (readTVar closed >>= check))
        writer = atomically next >>= mapM_ save
        save found = (persist found >>= either failed pure) *> writer
        use running = action (Reports report speech) `finally` (atomically (writeTVar closed True) *> wait running)
    failed err = output "call_trace_failed" ["error" .= failureCode err]
