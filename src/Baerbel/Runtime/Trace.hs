module Baerbel.Runtime.Trace (withTrace) where

import Baerbel.Core.Error (Failure(..))
import Baerbel.Core.Logging (traced)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Store.Database (Database)
import Baerbel.Runtime.Store.Trace (saveTrace)
import Control.Applicative ((<|>))
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM (atomically, check, flushTQueue, newTQueueIO, newTVarIO, readTQueue, readTVar, writeTQueue, writeTVar)
import Control.Exception (finally)
import Data.Aeson ((.=))
import Data.Time (getCurrentTime)

-- Reports every account's events to the database too, kept for the given days. A writer of its own saves them, so that
-- no call waits for the database; it saves what is left when the action ends.
withTrace :: Database -> Int -> Report -> (Report -> IO a) -> IO a
withTrace database days output action = do
  events <- newTQueueIO
  closed <- newTVarIO False
  let report name fields = do
        output name fields
        now <- getCurrentTime
        atomically (mapM_ (writeTQueue events) (traced now name fields))
      batch = (:) <$> readTQueue events <*> flushTQueue events
      next = (Just <$> batch) <|> (Nothing <$ (readTVar closed >>= check))
      save found = saveTrace database days found >>= either (\err -> output "call_trace_failed" ["error" .= failureCode err]) pure
      writer = atomically next >>= mapM_ (\found -> save found >> writer)
  withAsync writer (\running -> action report `finally` (atomically (writeTVar closed True) >> wait running))
