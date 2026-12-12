module Baerbel.Runtime.Ringback (RingRules(..), ringFrame, withRingback) where

import Baerbel.Core.Concurrent (microsToNanos)
import Baerbel.Core.AudioMetrics ( AudioDelivery(..) )
import Baerbel.Core.Error ( Result )
import Baerbel.Core.Ringback ( RingRules(..), ringFrame )
import Baerbel.Runtime.Port.Media (Media(..))
import Baerbel.Runtime.Speech ( audiblePCM )
import Control.Concurrent ( threadDelay )
import Baerbel.Runtime.Concurrent (raceSame)
import Control.Concurrent.MVar ( MVar, newMVar, withMVar )
import Control.Concurrent.STM
    ( atomically, retry, TVar, newTVarIO, readTVarIO, writeTVar )
import Control.Monad ( when, void )
import Data.Word ( Word64 )
import GHC.Clock ( getMonotonicTimeNSec )
import qualified Data.ByteString as BS
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)

data Ring = Ring { ringActive :: TVar Bool, ringUntil :: TVar Word64, ringLock :: MVar () }

withRingback :: RingRules -> Media -> (Media -> IO (Result a)) -> IO (Result a)
withRingback rules media action = newRing >>= play
  where
    newRing = Ring <$> newTVarIO True <*> newTVarIO 0 <*> newMVar ()
    play ring = mediaEpoch media >>= \epoch ->
      let wrapped = media {sendAudio = writeSpeech media ring}
          tones = runTone rules media ring epoch 0
      in raceSame tones (action wrapped)

runTone :: RingRules -> Media -> Ring -> Int -> Int -> IO (Result a)
runTone rules media ring epoch index = runExceptT (lift checkMedia *> ExceptT tone *> ExceptT advance)
  where
    changed current paused = paused || current /= epoch
    checkMedia = (changed <$> mediaEpoch media <*> mediaPaused media) >>= flip when stop
    stop = atomically (writeTVar (ringActive ring) False)
    tone = withMVar (ringLock ring) (const (writeTone rules media ring index))
    advance = readTVarIO (ringActive ring) >>= continue
    continue False = atomically retry
    continue True = waitTone ring *> runTone rules media ring epoch (index + 1)

writeTone :: RingRules -> Media -> Ring -> Int -> IO (Result ())
writeTone rules media ring index = readTVarIO (ringActive ring) >>= play
  where
    play False = pure (Right ())
    play True = void <$> sendAudio media frame <* (getMonotonicTimeNSec >>= schedule)
    frame = ringFrame rules index
    duration = microsToNanos (ringFrameMicros rules)
    schedule now = atomically (writeTVar (ringUntil ring) (now + duration))

writeSpeech :: Media -> Ring -> BS.ByteString -> IO (Result AudioDelivery)
writeSpeech media ring frame = readTVarIO (ringActive ring) >>= play
  where
    play True | not (audiblePCM frame) = pure (Right Suppressed)
    play _ = atomically (writeTVar (ringActive ring) False) *> withMVar (ringLock ring) (const deliver)
    deliver = waitTone ring *> sendAudio media frame

waitTone :: Ring -> IO ()
waitTone ring = (remaining <$> readTVarIO (ringUntil ring) <*> getMonotonicTimeNSec) >>= threadDelay
  where
    remaining deadline now
      | deadline > now = fromIntegral ((deadline - now) `div` 1000)
      | otherwise = 0
