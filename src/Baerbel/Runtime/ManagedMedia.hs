{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.ManagedMedia
  ( Registry, ManagedCall(..), newRegistry, withManaged
  ) where

import Baerbel.Core.Concurrent (microsToNanos, secondsToMicros)
import Baerbel.Core.AudioMetrics ( AudioDelivery(..) )
import Baerbel.Core.Error ( Failure, Result, failure )
import Baerbel.Runtime.Concurrent (raceSame)
import Baerbel.Core.ManagedMedia
import Baerbel.Runtime.Port.AudioSocket
    ( SocketRules,
      boundedWritePacket,
      Packet(..),
      PacketKind(..),
      readPacketOrEOF )
import Baerbel.Runtime.Port.Media (LiveControls, Media(..))
import Control.Concurrent.Async ( race, withAsync )
import Control.Concurrent.STM
    ( atomically,
      check, retry,
      STM,
      TVar,
      stateTVar,
      newTVar,
      newTVarIO,
      readTVar,
      readTVarIO,
      writeTVar,
      modifyTVar' )
import Control.Exception ( finally )
import Control.Monad ( join )
import Data.ByteString ( ByteString )
import Data.Maybe ( isJust )
import Data.Text ( Text )
import Data.Word ( Word64 )
import GHC.Clock ( getMonotonicTimeNSec )
import Network.Socket ( Socket )
import System.Timeout ( timeout )
import qualified Baerbel.Runtime.Effects as Effects
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import qualified Data.Map.Strict as M

data Attachment = Attachment { attachmentSocket :: Socket, attachmentSerial :: Int }
data MediaState = MediaState
  { activeAttachment :: Attachment, mediaEnded :: Bool, stateEpoch :: Int
  , stateDeadline :: Maybe Word64, stateFailure :: Maybe Failure }

statePaused :: MediaState -> Bool
statePaused = isJust . stateDeadline

data Entry = Entry
  { entryState :: TVar MediaState
  , entryControls :: TVar (Maybe LiveControls)
  , entryKeypad :: TVar (ByteString -> IO ())
  , entryReattachAllowed :: TVar (IO Bool), entryPauseMicros :: Int, entrySocketRules :: SocketRules }
data Registry = Registry SocketRules Int (TVar (M.Map Text Entry))

data ManagedCall = ManagedCall
  { managedMedia :: Media, pauseManaged :: IO (), resumeManaged :: IO ()
  , waitManaged :: Int -> IO (Result ()), managedControls :: IO (Maybe LiveControls)
  , managedPaused :: IO Bool, managedEpoch :: IO Int
  , setKeypad :: (ByteString -> IO ()) -> IO ()
  , setReattachAllowed :: IO Bool -> IO () }

newRegistry :: SocketRules -> Int -> IO Registry
newRegistry rules pauseMicros = Registry rules pauseMicros <$> newTVarIO M.empty

newEntry :: SocketRules -> Int -> Socket -> STM Entry
newEntry rules pauseMicros connection = entry <$> newTVar initial <*> newTVar Nothing <*> newTVar (const (pure ())) <*> newTVar (pure True)
  where
    entry state controls keypad allowed = Entry state controls keypad allowed pauseMicros rules
    initial :: MediaState
    initial = MediaState (Attachment connection 0) False 0 Nothing Nothing

register :: Registry -> Text -> Socket -> IO (Result (Entry, Bool, Int))
register (Registry rules pauseMicros registry) identifier connection =
  readTVarIO registry >>= maybe create reuse . M.lookup identifier
  where
    create = atomically (insertEntry rules pauseMicros registry identifier connection)
    reuse entry = join (readTVarIO (entryReattachAllowed entry)) >>= attach
      where
        attach False = pure (Left (failure "call_has_left_assistant"))
        attach True = getMonotonicTimeNSec >>= \now -> atomically (reattach now entry connection)

insertEntry :: SocketRules -> Int -> TVar (M.Map Text Entry) -> Text -> Socket -> STM (Result (Entry, Bool, Int))
insertEntry rules pauseMicros registry identifier connection = readTVar registry >>= insert
  where
    insert calls
      | M.member identifier calls = pure (Left (failure "call_already_attached"))
      | otherwise = newEntry rules pauseMicros connection >>= registerNew calls
    registerNew calls entry = Right (entry, True, 0) <$ writeTVar registry (M.insert identifier entry calls)

reattach :: Word64 -> Entry -> Socket -> STM (Result (Entry, Bool, Int))
reattach now entry connection = readTVar cell >>= either (pure . Left) save . reattached now connection
  where
    cell = entryState entry
    save next = Right (entry, False, serial) <$ writeTVar cell next
      where serial = attachmentSerial (activeAttachment next)

reattached :: Word64 -> Socket -> MediaState -> Result MediaState
reattached now connection state
  | maybe False (now <) (stateDeadline state) && not (mediaEnded state) = Right next
  | otherwise = Left (failure "call_already_attached")
  where
    serial = attachmentSerial (activeAttachment state) + 1
    next = state {activeAttachment = Attachment connection serial,
      stateEpoch = stateEpoch state + 1, stateDeadline = Nothing}

withManaged :: Registry -> Text -> Socket -> (ManagedCall -> IO (Result ())) -> IO (Result ())
withManaged registry identifier connection action = runExceptT (ExceptT (register registry identifier connection) >>= ExceptT . run)
  where
    run (entry, True, _) = withAsync (watchPause entry) (const (action (managed entry))) `finally` unregister registry identifier entry
    run (entry, False, serial) = Right <$> atomically (waitDetached entry serial)

unregister :: Registry -> Text -> Entry -> IO ()
unregister (Registry _ _ registry) identifier entry = atomically $
  markEnded entry *> modifyTVar' registry (M.delete identifier)

waitDetached :: Entry -> Int -> STM ()
waitDetached entry = awaitChange entry (attachmentSerial . activeAttachment)

awaitChange :: Eq a => Entry -> (MediaState -> a) -> a -> STM ()
awaitChange entry current previous = readTVar (entryState entry) >>= check . changed
  where changed state = mediaEnded state || current state /= previous

managed :: Entry -> ManagedCall
managed entry = ManagedCall (media entry) (setPaused entry True) (setPaused entry False) (waitResume entry) controls paused epoch keypad allow
  where
    paused :: IO Bool
    paused = statePaused <$> readTVarIO (entryState entry)
    epoch :: IO Int
    epoch = stateEpoch <$> readTVarIO (entryState entry)
    controls :: IO (Maybe LiveControls)
    controls = readTVarIO (entryControls entry)
    allow :: IO Bool -> IO ()
    allow checkAllowed = atomically (writeTVar (entryReattachAllowed entry) checkAllowed)
    keypad :: (ByteString -> IO ()) -> IO ()
    keypad callback = atomically (writeTVar (entryKeypad entry) callback)

media :: Entry -> Media
media entry = Media
  { receiveAudio = receive entry
  , sendAudio = send entry
  , finishCall = finish entry
  , observeEvent = const (pure ())
  , mediaPaused = statePaused <$> readTVarIO (entryState entry)
  , mediaEpoch = stateEpoch <$> readTVarIO (entryState entry)
  , muteInput = pure False
  , progressSuppressed = pure False
  , beforeTool = \_ _ -> pure (Right ())
  , afterTool = \_ _ -> pure ()
  , installControls = atomically . writeTVar (entryControls entry) . Just
  }

setPaused :: Entry -> Bool -> IO ()
setPaused entry paused = getMonotonicTimeNSec >>= update
  where
    update now = atomically (modifyTVar' (entryState entry) (pauseState (entryPauseMicros entry) now paused))

pauseState :: Int -> Word64 -> Bool -> MediaState -> MediaState
pauseState duration now paused state = state
  {stateEpoch = stateEpoch state + 1, stateDeadline = deadline}
  where
    deadline | paused = Just (now + microsToNanos duration)
             | otherwise = Nothing

watchPause :: Entry -> IO ()
watchPause entry = atomically (awaitPaused entry) >>= mapM_ (uncurry (watchDeadline entry))

awaitPaused :: Entry -> STM (Maybe (Int, Word64))
awaitPaused entry = readTVar (entryState entry) >>= paused
  where
    paused state
      | mediaEnded state = pure Nothing
      | Just deadline <- stateDeadline state = pure (Just (stateEpoch state, deadline))
      | otherwise = retry

watchDeadline :: Entry -> Int -> Word64 -> IO ()
watchDeadline entry epoch deadline = getMonotonicTimeNSec >>= waitForChange
  where
    waitForChange now = timeout (remaining now) (atomically (awaitEpoch entry epoch))
      >>= maybe expire (const (pure ())) >> watchPause entry
    remaining now
      | deadline <= now = 0
      | otherwise = fromIntegral ((deadline - now + 999) `div` 1000)
    expire = atomically (modifyTVar' (entryState entry) (expirePause epoch))

awaitEpoch :: Entry -> Int -> STM ()
awaitEpoch entry = awaitChange entry stateEpoch

expirePause :: Int -> MediaState -> MediaState
expirePause previous state
  | stateEpoch state == previous && statePaused state = state {mediaEnded = True, stateFailure = Just (failure "call_resume_timeout")}
  | otherwise = state

waitResume :: Entry -> Int -> IO (Result ())
waitResume entry seconds = Effects.within (failure "call_resume_timeout") micros (atomically ready)
  where
    micros :: Int
    micros = secondsToMicros seconds
    ready :: STM (Result ())
    ready = readTVar (entryState entry) >>= resume
    resume state = resumeOutcome state <$ check (mediaEnded state || not (statePaused state))

resumeOutcome :: MediaState -> Result ()
resumeOutcome state = case attached state of
  Left err -> Left err
  Right Nothing -> Left (failure "call_ended")
  Right (Just _) -> Right ()

attached :: MediaState -> Result (Maybe Attachment)
attached state
  | Just err <- stateFailure state = Left err
  | mediaEnded state = Right Nothing
  | otherwise = Right (Just (activeAttachment state))

receive :: Entry -> IO (Result (Maybe ByteString))
receive entry = readTVarIO (entryState entry) >>= either (pure . Left) next . attached
  where next = maybe (pure (Right Nothing)) (receiveFrom entry)

receiveFrom :: Entry -> Attachment -> IO (Result (Maybe ByteString))
receiveFrom entry attachment = action >>= either (pure . Left) perform
  where
    serial = attachmentSerial attachment
    current = readTVarIO (entryState entry)
    packet = race (readPacketOrEOF (attachmentSocket attachment)) (atomically (waitDetached entry serial))
    action = decide <$> current <*> packet <*> current
    decide previous result latest
      | mediaEnded latest || attachmentSerial (activeAttachment latest) /= serial = Right ReceiveNext
      | otherwise = either (readPaused previous latest) (const (Right ReceiveNext)) result
    perform ReceiveNext = receive entry
    perform (AwaitResume epoch) = atomically (awaitEpoch entry epoch) *> receive entry
    perform (DeliverAudio audio) = pure (Right audio)
    perform (DeliverDigit digit) = (readTVarIO (entryKeypad entry) >>= ($ digit)) *> receive entry

readPaused :: MediaState -> MediaState -> Result (Maybe Packet) -> Result PacketAction
readPaused previous latest packet
  | statePaused latest && disconnected packet = Right (AwaitResume (stateEpoch latest))
  | statePaused latest || stateEpoch previous /= stateEpoch latest = Right ReceiveNext
  | otherwise = handlePacket packet

send :: Entry -> ByteString -> IO (Result AudioDelivery)
send entry pcm = readTVarIO (entryState entry) >>= deliver
  where
    deliver state
      | mediaEnded state || statePaused state = pure (Right Suppressed)
      | otherwise = sendCurrent entry state pcm

finish :: Entry -> IO (Result ())
finish entry = atomically (markEnded entry) >>= hangup . attachmentSocket . activeAttachment
  where hangup connection = boundedWritePacket (entrySocketRules entry) connection (Packet Hangup "")

markEnded :: Entry -> STM MediaState
markEnded entry = stateTVar (entryState entry) end
  where end state = (state, state {mediaEnded = True})

sendCurrent :: Entry -> MediaState -> ByteString -> IO (Result AudioDelivery)
sendCurrent entry state pcm = raceSame write suppressed
  where
    connection = attachmentSocket (activeAttachment state)
    write = fmap (const Delivered) <$> boundedWritePacket (entrySocketRules entry) connection (Packet Audio pcm)
    suppressed = Right Suppressed <$ atomically (awaitEpoch entry (stateEpoch state))
