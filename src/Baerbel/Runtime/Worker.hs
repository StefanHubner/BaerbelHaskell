module Baerbel.Runtime.Worker (withWorker) where

import Baerbel.Runtime.Error ( Result )
import Control.Concurrent.Async ( withAsync, wait )
import Control.Concurrent.STM
    ( atomically,
      newEmptyTMVar,
      putTMVar,
      readTMVar,
      newTQueueIO,
      readTQueue,
      writeTQueue,
      TMVar,
      TQueue )
import Control.Exception ( finally )

-- Accepted requests belong to this scope; cancelling a waiter does not remove
-- its queued operation. Closing appends the stop marker after all accepted work.
data Work request response = Work request (TMVar (Result response)) | Stop

withWorker :: (request -> IO (Result response)) -> ((request -> IO (Result response)) -> IO (Result a)) -> IO (Result a)
withWorker operation action = newTQueueIO >>= start
  where
    start queue = withAsync (runWorker operation queue) (use queue)
    use queue worker = action (submit queue) `finally` (atomically (writeTQueue queue Stop) *> wait worker)

submit :: TQueue (Work request response) -> request -> IO (Result response)
submit queue request = atomically (newEmptyTMVar >>= enqueue) >>= atomically . readTMVar
  where enqueue response = response <$ writeTQueue queue (Work request response)

runWorker :: (request -> IO (Result response)) -> TQueue (Work request response) -> IO ()
runWorker operation queue = atomically (readTQueue queue) >>= process
  where
    process Stop = pure ()
    process (Work request result) = (operation request >>= atomically . putTMVar result) *> runWorker operation queue
