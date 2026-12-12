module Baerbel.Runtime.Concurrent (raceSame, raceWorkers, awaitReady, hasElapsed, stateMVar, updateMVar, paceStream) where

import Baerbel.Core.Concurrent ( hasElapsed, frameSchedule )
import Baerbel.Runtime.Error ( Result, failure )
import Control.Concurrent ( threadDelay )
import Control.Monad ( when )
import Control.Concurrent.Async ( race )
import Control.Concurrent.MVar ( MVar, modifyMVar, modifyMVar_ )
import Control.Concurrent.STM
    ( atomically, retry, check, TVar, readTVar )
import Data.Text ( Text )
import Data.Word ( Word64 )
import GHC.Clock ( getMonotonicTimeNSec )
import System.Timeout ( timeout )

raceSame :: IO a -> IO a -> IO a
raceSame left right = either id id <$> race left right

raceWorkers :: [IO (Result ())] -> IO (Result ())
raceWorkers [] = pure (Right ())
raceWorkers [worker] = worker
raceWorkers (worker : workers) = raceSame worker (raceWorkers workers)

awaitReady :: Text -> Int -> TVar Bool -> IO (Result ())
awaitReady code duration started = timeout duration ready >>= maybe timedOut wait
  where
    ready = atomically (readTVar started >>= check)
    timedOut = pure (Left (failure code))
    wait () = atomically retry

stateMVar :: MVar s -> (s -> (s, a)) -> IO a
stateMVar cell step = modifyMVar cell (pure . step)

updateMVar :: MVar s -> (s -> s) -> IO ()
updateMVar cell step = modifyMVar_ cell (pure . step)

paceStream :: Int -> Word64 -> IO Word64
paceStream duration deadline = getMonotonicTimeNSec >>= pause . frameSchedule duration deadline
  where pause (delay, next) = next <$ when (delay > 0) (threadDelay delay)
