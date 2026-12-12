{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Live
  ( LiveConfig(..), AudioDelivery(..), ToolLimits(..), ToolCall(..), ToolBatch(..)
  , ToolState, emptyToolState, stepTools, rememberOutput, cachedOutput
  , runLiveSession, playUntilComplete, closeSession, audioCommand, toolOutputCommand, decodeAudio, abandonUncommitted, recoverable, appendTranscript, observeStarted
  ) where

import Baerbel.Core.Concurrent (microsToNanos)
import Baerbel.Core.AudioMetrics
    ( AudioDelivery(..),
      AudioMetrics,
      AudioNotice(..),
      emptyMetrics,
      recordInputFrame,
      recordQueueDepth,
      recordDelivery,
      noticeValue,
      summaryValue )
import Baerbel.Core.Background
    ( BackgroundRules(..), Progress(..), progressStep )
import Baerbel.Core.Error ( Failure(..), Result, failure )
import Baerbel.Core.JSON ( textField )
import Baerbel.Core.CallTranscript (speechDelta)
import Baerbel.Core.Live
import Baerbel.Core.Protocol
    ( audioCommand,
      toolOutputCommand,
      decodeAudio,
      startCommand,
      closeCommand,
      continueCommand,
      appendCommand,
      announcementReady )
import Baerbel.Runtime.Concurrent
    ( raceSame, raceWorkers, awaitReady, paceStream )
import Baerbel.Runtime.Speech
    ( Resampler,
      resample,
      resetResampler,
      splitFrames,
      withResampler,
      audiblePCM )
import Baerbel.Runtime.Port.WebSocket ( withSecureSocket, socketResult )
import Control.Concurrent ( threadDelay )
import Control.Concurrent.MVar ( MVar, newMVar, withMVar )
import Control.Concurrent.STM
    ( atomically,
      retry,
      check,
      STM,
      TVar,
      newTVarIO,
      stateTVar,
      readTVar,
      readTVarIO,
      writeTVar,
      flushTBQueue,
      isEmptyTBQueue,
      isFullTBQueue,
      lengthTBQueue,
      newTBQueueIO,
      readTBQueue,
      tryReadTBQueue,
      writeTBQueue,
      modifyTVar',
      TBQueue )
import Control.Exception ( finally, onException )
import Control.Monad ( unless, when, void )
import Data.Aeson
    ( Value(..), decodeStrict', encode, object, (.=) )
import Data.Maybe ( isJust, mapMaybe )
import Data.Text ( Text )
import Data.Tuple (swap)
import Data.Word ( Word64 )
import GHC.Clock ( getMonotonicTimeNSec )
import qualified Data.ByteString as BS
import qualified Baerbel.Runtime.Effects as Effects
import Baerbel.Runtime.Port.Media (LiveControls(..), Media(..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Network.WebSockets as WS

data Runtime = Runtime
  { connection :: WS.Connection, config :: LiveConfig, media :: Media
  , inputQueue :: TBQueue BS.ByteString, outputQueue :: TBQueue PlaybackFrame
  , toolQueue :: TBQueue ToolBatch, toolState :: TVar ToolState
  , ready :: TVar Bool, startSent :: TVar Bool, writeLock :: MVar ()
  , preview :: TVar Bool, interrupted :: TVar Bool, playing :: TVar Bool
  , generation :: TVar Int, stopping :: TVar Bool, commandSequence :: TVar Int
  , previewMuted :: TVar Bool, playedSpeech :: TVar (Maybe Word64)
  , audioMetrics :: TVar AudioMetrics
  , runtimeStart :: Word64, finalStatus :: TVar (Bool, Maybe Value)
  , lastTranscript :: TVar Word64, noticeIds :: TVar (Set.Set Text), noticePending :: TVar (Maybe Text)
  }

type Execute = Text -> Value -> Text -> IO (Result Value)

runLiveSession :: LiveConfig -> Execute -> Media -> IO (Result ())
runLiveSession cfg execute transport = setup >>= run
  where
    capacity = fromIntegral (liveQueueFrames cfg)
    setup = (,,) <$> getMonotonicTimeNSec <*> newTBQueueIO capacity <*> newTVarIO False
    connect = withSecureSocket (liveMessageBytes cfg) (liveApiKey cfg) (liveHost cfg) (livePort cfg) (livePath cfg)
    run (startedAt, input, started) = raceSame audio session
      where
        audio = pumpAudio cfg transport input started BS.empty
        connected = connect (startSession cfg execute transport startedAt input started)
        session = raceWorkers [connected, setupWatchdog cfg started]

startSession :: LiveConfig -> Execute -> Media -> Word64 -> TBQueue BS.ByteString -> TVar Bool -> WS.Connection -> IO (Result ())
startSession cfg execute transport startedAt input started conn = newRuntime cfg transport startedAt input started conn >>= run
  where
    run runtime = installControls transport (controls runtime) *> finally (beginSession runtime execute) (finishSession runtime)

finishSession :: Runtime -> IO ()
finishSession runtime = finishProvider runtime `finally` reportClosed runtime

finishProvider :: Runtime -> IO ()
finishProvider runtime = readTVarIO (startSent runtime) >>= flip when (finalizeProvider runtime)

finalizeProvider :: Runtime -> IO ()
finalizeProvider runtime = status >>= uncurry close >>= mapM_ (mapM_ remember)
  where
    status = (,) <$> readTVarIO (ready runtime) <*> (fst <$> readTVarIO (finalStatus runtime))
    close started closed = closeSession (config runtime) started closed (connection runtime) (observeEvent (media runtime))
    remember = atomically . writeTVar (finalStatus runtime) . closedStatus

reportClosed :: Runtime -> IO ()
reportClosed runtime = event >>= observeEvent (media runtime)
  where event = closedEvent (runtimeStart runtime) <$> getMonotonicTimeNSec <*> readTVarIO (finalStatus runtime)

-- Bridge readers and writers have stopped before this bounded close exchange.
closeSession :: LiveConfig -> Bool -> Bool -> WS.Connection -> (Value -> IO ()) -> IO (Result (Maybe Value))
closeSession _ _ True _ _ = pure (Right Nothing)
closeSession cfg started False conn publish = socketResult limited
  where
    duration | started = liveCloseMicros cfg
             | otherwise = liveStartupCloseMicros cfg
    limited = Effects.within (failure "live_close_timeout") duration exchange
    command = encode closeCommand
    exchange = WS.sendTextData conn command >> finish
    finish | started = awaitFinal cfg conn publish
           | otherwise = pure (Right Nothing)

awaitFinal :: LiveConfig -> WS.Connection -> (Value -> IO ()) -> IO (Result (Maybe Value))
awaitFinal cfg conn publish = runExceptT (ExceptT (receiveMessage cfg conn) >>= ExceptT . observe)
  where
    observe event
      | textField "type" event == Just "session.closed" = pure (Right (Just event))
      | otherwise = when (isJust (speechDelta event)) (publish event) *> awaitFinal cfg conn publish

newRuntime :: LiveConfig -> Media -> Word64 -> TBQueue BS.ByteString -> TVar Bool -> WS.Connection -> IO Runtime
newRuntime cfg transport startedAt input started conn = assemble <$> queues <*> playback <*> lifecycle <*> notices
  where
    queues = (,,,) <$> newTBQueueIO (fromIntegral (liveQueueFrames cfg))
      <*> newTBQueueIO (fromIntegral (maxPendingResponses (liveToolLimits cfg))) <*> newTVarIO emptyToolState <*> newMVar ()
    playback = (,,,,,) <$> newTVarIO False <*> newTVarIO False <*> newTVarIO False
      <*> newTVarIO 0 <*> newTVarIO False <*> newTVarIO Nothing
    lifecycle = (,,,,) <$> newTVarIO False <*> newTVarIO False <*> newTVarIO 0
      <*> newTVarIO (emptyMetrics startedAt) <*> newTVarIO (False, Nothing)
    notices = (,,) <$> (getMonotonicTimeNSec >>= newTVarIO) <*> newTVarIO Set.empty <*> newTVarIO Nothing
    assemble (output, tools, state, lock) (previewing, interrupt, playingNow, epoch, muted, speech)
        (sent, stop, sequenceNumber, metrics, final) (transcriptTime, ids, pending) = Runtime
      { connection = conn, config = cfg, media = transport, inputQueue = input, outputQueue = output
      , toolQueue = tools, toolState = state, ready = started, startSent = sent, writeLock = lock
      , preview = previewing, interrupted = interrupt, playing = playingNow, generation = epoch
      , stopping = stop, commandSequence = sequenceNumber, previewMuted = muted, playedSpeech = speech
      , audioMetrics = metrics, runtimeStart = startedAt, finalStatus = final, lastTranscript = transcriptTime
      , noticeIds = ids, noticePending = pending }

beginSession :: Runtime -> Execute -> IO (Result ())
beginSession runtime execute = runExceptT (ExceptT start *> lift markSent *> ExceptT await *> ExceptT bridge)
  where
    cfg = config runtime
    start = sendEvent runtime (startCommand (liveSession cfg))
    markSent = atomically (writeTVar (startSent runtime) True)
    await = Effects.within (failure "live_setup_timeout") (liveSetupMicros cfg) (awaitStarted runtime)
    bridge = runBridge runtime execute

awaitStarted :: Runtime -> IO (Result ())
awaitStarted runtime = runExceptT listen
  where
    listen = ExceptT (receiveEvent runtime) >>= handle
    handle event = except (observeStarted event) >>= dispatch event
    dispatch event False = lift (publish event) *> listen
    dispatch _ True = lift (markReady *> (getMonotonicTimeNSec >>= publish . started))
    publish = observeEvent (media runtime)
    markReady = atomically (writeTVar (ready runtime) True)
    started = startedEvent (liveSession (config runtime)) (runtimeStart runtime)

runBridge :: Runtime -> Execute -> IO (Result ())
runBridge runtime execute = (getMonotonicTimeNSec >>= reset) *> finally bridge (reportAudioSummary runtime)
  where
    reset = atomically . writeTVar (audioMetrics runtime) . emptyMetrics
    bridge = bridgeWorkers runtime execute

bridgeWorkers :: Runtime -> Execute -> IO (Result ())
bridgeWorkers runtime execute = withResampler inputRate providerRate open
  where
    inputRate = liveInputRate (config runtime)
    providerRate = liveProviderRate (config runtime)
    open up = withResampler providerRate inputRate (start up)
    start up down = (workers up down <$> inputEpochs runtime <*> getMonotonicTimeNSec) >>= raceWorkers
    workers up down epochs deadline =
      [ runExceptT (sendInput runtime up False epochs deadline)
      , runExceptT (receiveOutput runtime down BS.empty 0)
      , playOutput runtime deadline
      , runExceptT (runTools runtime execute)
      , reportProgress runtime (Progress False 0)
      , waitStopped runtime
      ]

pumpAudio :: LiveConfig -> Media -> TBQueue BS.ByteString -> TVar Bool -> BS.ByteString -> IO (Result ())
pumpAudio cfg transport queue started pending = runExceptT (ExceptT (receiveAudio transport) >>= mapM_ forward)
  where
    forward bytes = checkQueue "live_input_overflow" enqueue *> ExceptT (pumpAudio cfg transport queue started rest)
      where
        (frames, rest) = splitFrames (liveFrameBytes cfg) (pending <> bytes)
        enqueue = enqueueInput cfg queue started frames

checkQueue :: Text -> STM Bool -> Effects.Run ()
checkQueue code enqueue = ExceptT (atomically (queueResult code <$> enqueue))

queueResult :: Text -> Bool -> Result ()
queueResult _ True = Right ()
queueResult code False = Left (failure code)

-- Before startup, keep only the most recent frames so caller audio stays current.
enqueueInput :: LiveConfig -> TBQueue BS.ByteString -> TVar Bool -> [BS.ByteString] -> STM Bool
enqueueInput cfg queue started = enqueueFrames queue trim
  where
    trim = (discard <$> readTVar started <*> lengthTBQueue queue) >>= flip when (void (readTBQueue queue))
    discard live count = not live && count >= fromIntegral (liveStartupFrames cfg)

enqueueFrames :: TBQueue a -> STM () -> [a] -> STM Bool
enqueueFrames queue prepare = enqueue
  where
    enqueue [] = pure True
    enqueue (value : values) = prepare *> isFullTBQueue queue >>= write
      where
        write True = pure False
        write False = writeTBQueue queue value *> enqueue values

sendInput :: Runtime -> Resampler -> Bool -> (Int, Int) -> Word64 -> Effects.Run ()
sendInput runtime converter greeted epochs deadline = ((,) <$> nextFrame <*> nextEpochs) >>= send
  where
    nextFrame = lift (paceStream (liveFrameMicros (config runtime)) deadline)
    nextEpochs = ExceptT (resetInputEpoch runtime converter epochs)
    convert frame = ExceptT (resample converter frame False)
    frameSent = lift (atomically (modifyTVar' (audioMetrics runtime) recordInputFrame))
    send (next, current) = lift (takeInput runtime) >>= convert >>= sendInputFrame runtime greeted >>= continue
      where continue spoken = frameSent *> sendInput runtime converter spoken current next

-- The next frame of caller audio, or silence while the caller is muted or nothing has arrived.
takeInput :: Runtime -> IO BS.ByteString
takeInput runtime = flip (selectInput (config runtime)) <$> next <*> suppressed
  where
    transport = media runtime
    next = atomically (tryReadTBQueue (inputQueue runtime))
    suppressed = or <$> sequence [muteInput transport, mediaPaused transport, readTVarIO (previewMuted runtime)]

sendInputFrame :: Runtime -> Bool -> BS.ByteString -> Effects.Run Bool
sendInputFrame runtime greeted pcm
  | BS.null pcm = pure greeted
  | otherwise = True <$ (send (audioCommand pcm) *> unless greeted (mapM_ send greeting))
  where
    send = ExceptT . sendEvent runtime
    greeting = liveGreeting (config runtime)

receiveEvent :: Runtime -> IO (Result Value)
receiveEvent runtime = receiveMessage (config runtime) (connection runtime)

receiveMessage :: LiveConfig -> WS.Connection -> IO (Result Value)
receiveMessage cfg conn = decodeEvent (liveMessageBytes cfg) <$> WS.receiveData conn

receiveOutput :: Runtime -> Resampler -> BS.ByteString -> Int -> Effects.Run ()
receiveOutput runtime converter pending epoch = ExceptT (receiveEvent runtime) >>= handle
  where
    handle event = lift (observeEvent (media runtime) event *> currentGeneration runtime) >>= dispatch event
    dispatch event current = reset *> observe *> dispatchEvent runtime converter rest current event
      where
        changed = current /= epoch
        reset = when changed (ExceptT (resetResampler converter))
        observe = lift (atomically (interruption event) *> trackBackground runtime event)
        rest | changed = BS.empty
             | otherwise = pending
    interruption event = readTVar (preview runtime) >>= record
      where record active = when (trackInterruption active event) (writeTVar (interrupted runtime) True)

dispatchEvent :: Runtime -> Resampler -> BS.ByteString -> Int -> Value -> Effects.Run ()
dispatchEvent runtime converter pending epoch event = case textField "type" event of
  Just "session.closed" -> lift (atomically (writeTVar (finalStatus runtime) (closedStatus event)))
  Just "error" -> lift reportError *> ExceptT (recoverHandoff runtime event) *> listen
  Just "session.output_audio.delta" -> queueOutput runtime converter pending epoch event
  Just "response.event" -> ExceptT (atomically (updateTools runtime event)) *> listen
  _ -> listen
  where
    listen = receiveOutput runtime converter pending epoch
    reportError = observeEvent (media runtime) (object ["type" .= ("phone.provider_error" :: Text), "code" .= ("provider_error" :: Text)])

queueOutput :: Runtime -> Resampler -> BS.ByteString -> Int -> Value -> Effects.Run ()
queueOutput runtime converter pending epoch event = lift muted >>= convert >>= enqueue
  where
    muted = (||) <$> readTVarIO (preview runtime) <*> mediaPaused (media runtime)
    convert True = pure BS.empty
    convert False = except (decodeAudio event) >>= \audio -> ExceptT (resample converter audio False)
    enqueue bytes = checkQueue "live_output_overflow" playback *> receiveOutput runtime converter rest epoch
      where
        (frames, rest) = splitFrames (liveFrameBytes (config runtime)) (pending <> bytes)
        playback = enqueuePlayback runtime (map (PlaybackFrame epoch) frames)

updateTools :: Runtime -> Value -> STM (Result ())
updateTools runtime event = readTVar state >>= either (pure . Left) apply . stepTools limits event
  where
    state = toolState runtime
    limits = liveToolLimits (config runtime)
    apply (updated, work) = queueResult "live_tool_queue_overflow" <$> enqueue work <* writeTVar state updated
    enqueue = enqueueFrames (toolQueue runtime) (pure ())

playOutput :: Runtime -> Word64 -> IO (Result ())
playOutput runtime deadline = atomically takeFrame >>= play
  where
    takeFrame = readTBQueue (outputQueue runtime) <* writeTVar (playing runtime) True
    clear = atomically (writeTVar (playing runtime) False)
    failed problem = Left problem <$ clear
    play (PlaybackFrame epoch frame) = playbackCurrent runtime epoch >>= deliver
      where
        deliver active = (send active `onException` clear) >>= either failed (uncurry (finishPlayback runtime frame))
        send True = sendPlayback runtime deadline epoch frame
        send False = pure (Right (deadline, Suppressed))

playbackCurrent :: Runtime -> Int -> IO Bool
playbackCurrent runtime epoch = available <$> currentGeneration runtime <*> mediaPaused (media runtime)
  where available current paused = current == epoch && not paused

sendPlayback :: Runtime -> Word64 -> Int -> BS.ByteString -> IO (Result (Word64, AudioDelivery))
sendPlayback runtime deadline epoch frame = tag <$> next <*> delivery
  where
    next = paceStream (liveFrameMicros (config runtime)) deadline
    delivery = playbackCurrent runtime epoch >>= send
    send True = sendAudio (media runtime) frame
    send False = pure (Right Suppressed)
    tag = fmap . (,)

finishPlayback :: Runtime -> BS.ByteString -> Word64 -> AudioDelivery -> IO (Result ())
finishPlayback runtime frame deadline delivery = getMonotonicTimeNSec >>= record
  where
    record now = atomically (recordPlayed runtime now (audiblePCM frame) delivery) >>= resume
      where
        resume notices = mapM_ publish notices *> playOutput runtime (next notices)
        next (AudioStarted _ : _) = now + framePeriod runtime
        next _ = deadline
    publish = observeEvent (media runtime) . noticeValue

framePeriod :: Runtime -> Word64
framePeriod = microsToNanos . liveFrameMicros . config

recordPlayed :: Runtime -> Word64 -> Bool -> AudioDelivery -> STM [AudioNotice]
recordPlayed runtime now audible delivery = stop *> update <* when spoken recordSpeech
  where
    stop = writeTVar (playing runtime) False
    update = stateTVar (audioMetrics runtime) (swap . recordDelivery now delivery audible)
    spoken = delivery == Delivered && audible
    recordSpeech = writeTVar (playedSpeech runtime) (Just (now + framePeriod runtime))

enqueuePlayback :: Runtime -> [PlaybackFrame] -> STM Bool
enqueuePlayback runtime frames = enqueueFrames queue (pure ()) frames <* (lengthTBQueue queue >>= record)
  where
    queue = outputQueue runtime
    record = modifyTVar' (audioMetrics runtime) . recordQueueDepth . fromIntegral

reportAudioSummary :: Runtime -> IO ()
reportAudioSummary runtime = readTVarIO (audioMetrics runtime) >>= observeEvent (media runtime) . summaryValue frameMicros
  where frameMicros = liveFrameMicros (config runtime)

runTools :: Runtime -> Execute -> Effects.Run ()
runTools runtime execute = lift (atomically (readTBQueue (toolQueue runtime))) >>= run
  where
    run batch = mapM_ (executeCall runtime execute) (batchCalls batch) *> continue batch *> runTools runtime execute
    continue batch = whileRunning runtime (ExceptT (sendToolEvent runtime continueCommand <* forget batch))
    forget batch = atomically (modifyTVar' (toolState runtime) remove)
      where
        key = (delegationId batch, responseId batch)
        remove state = state {committed = Map.delete key (committed state)}

-- Once stopping, leave the worker blocked until waitStopped cancels it.
whileRunning :: Runtime -> Effects.Run () -> Effects.Run ()
whileRunning runtime action = lift (readTVarIO (stopping runtime)) >>= resume
  where
    resume True = lift (atomically retry)
    resume False = action

executeCall :: Runtime -> Execute -> ToolCall -> Effects.Run ()
executeCall runtime execute call = lift result >>= submit
  where
    ident = toolCallId call
    name = toolName call
    state = toolState runtime
    result = readTVarIO state >>= maybe invoke pure . cachedOutput ident
    invoke = either (failureOutput (config runtime) name) id <$> invokeTool runtime execute call
    remember = atomically . modifyTVar' state . rememberOutput ident
    submit output = lift (remember output) *> whileRunning runtime (send output)
    send output = ExceptT (sendToolEvent runtime (toolOutputCommand ident output)) *> lift (afterTool (media runtime) name output)

invokeTool :: Runtime -> Execute -> ToolCall -> IO (Result Value)
invokeTool runtime execute call = case decodeStrict' (TE.encodeUtf8 (toolArguments call)) of
  Just arguments@(Object _) | advertised -> runExceptT (ExceptT before *> ExceptT (boundedTool runtime execute call arguments))
  Just (Object _) -> pure (Left (failure "unknown_tool"))
  _ -> pure (Left (failure "invalid_arguments"))
  where
    advertised = toolName call `elem` advertisedNames (liveSession (config runtime))
    before = beforeTool (media runtime) (sendEvent runtime) (toolName call)

boundedTool :: Runtime -> Execute -> ToolCall -> Value -> IO (Result Value)
boundedTool runtime execute call arguments = timed >>= report
  where
    timed = (,,) <$> getMonotonicTimeNSec <*> operation <*> getMonotonicTimeNSec
    operation = Effects.within timedOut duration (execute name arguments (toolCallId call))
    report (started, result, ended) = checked <$ observeEvent (media runtime) event
      where
        checked = result >>= validateOutput
        output = either (failureOutput cfg name) id checked
        elapsed = fromIntegral (ended - started) / (1000000 :: Double)
        event = object ["type" .= ("phone.tool" :: Text), "tool" .= name,
          "tool_call_id" .= toolCallId call, "status" .= textField "status" output,
          "error" .= textField "error" output, "elapsed_ms" .= elapsed]
    cfg = config runtime
    name = toolName call
    mutation = Map.lookup name (liveMutationErrors cfg)
    duration | name == "direct_call" = liveDirectMicros cfg
             | otherwise = liveToolMicros cfg
    timedOut = maybe (failure "tool_failed") (`Failure` True) mutation
    validateOutput value
      | validOutput (maxToolText (liveToolLimits cfg)) value = Right value
      | otherwise = Left (Failure "invalid_tool_result" (isJust mutation))

sendEvent :: Runtime -> Value -> IO (Result ())
sendEvent runtime event = withMVar (writeLock runtime) (const send)
  where
    encoded = encode event
    operation = WS.sendTextData (connection runtime) encoded
    send = Effects.within (failure "live_write_timeout") (liveWriteMicros (config runtime)) (Right <$> operation)

controls :: Runtime -> LiveControls
controls runtime = LiveControls (runPreview runtime) pending stop
  where
    pending ownId = pendingTools ownId <$> readTVarIO (toolState runtime)
    stop = atomically (writeTVar (stopping runtime) True)

waitStopped :: Runtime -> IO (Result ())
waitStopped runtime = Right () <$ atomically (readTVar (stopping runtime) >>= check)

runPreview :: Runtime -> LiveConfig -> Text -> Int -> Bool -> IO (Result Bool)
runPreview runtime cfg completion quietMicros interruptible = newTVarIO "" >>= play
  where
    lastAudio = playedSpeech runtime
    play transcript = atomically begin *> (playUntilComplete cfg (previewMedia runtime transcript) (monitor transcript) `finally` cleanup)
    monitor transcript = previewComplete runtime transcript lastAudio completion quietMicros interruptible
    begin = writeTVar lastAudio Nothing *> setPreview runtime True *> writeTVar (previewMuted runtime) (not interruptible)
    cleanup = atomically (setPreview runtime False)

playUntilComplete :: LiveConfig -> Media -> IO (Result a) -> IO (Result a)
playUntilComplete cfg transport = raceSame playback
  where
    playback = (>>= const (Left (failure "announcement_incomplete"))) <$> runLiveSession cfg unavailable transport
    unavailable _ _ _ = pure (Left (failure "announcement_has_no_tools"))

setPreview :: Runtime -> Bool -> STM ()
setPreview runtime active = writeTVar (preview runtime) active *> clear *> advance *> discard
  where
    flag | active = interrupted runtime
         | otherwise = previewMuted runtime
    clear = writeTVar flag False
    advance = modifyTVar' (generation runtime) (+ 1)
    discard = void (flushTBQueue (outputQueue runtime))

previewMedia :: Runtime -> TVar Text -> Media
previewMedia runtime transcript = Media
  { receiveAudio = atomically retry
  , sendAudio = previewAudio runtime
  , finishCall = pure (Right ())
  , observeEvent = mapM_ (atomically . modifyTVar' transcript) . appendTranscript
  , muteInput = pure True
  , beforeTool = \_ _ -> pure (Left (failure "announcement_has_no_tools"))
  , installControls = const (pure ())
  , afterTool = \_ _ -> pure ()
  , mediaPaused = pure False
  , mediaEpoch = pure 0, progressSuppressed = pure True
  }

previewAudio :: Runtime -> BS.ByteString -> IO (Result AudioDelivery)
previewAudio runtime bytes = currentGeneration runtime >>= enqueue
  where
    enqueue epoch = accepted <$> atomically (enqueuePlayback runtime [PlaybackFrame epoch bytes])
    accepted = fmap (const Deferred) . queueResult "live_output_overflow"

previewComplete :: Runtime -> TVar Text -> TVar (Maybe Word64) -> Text -> Int -> Bool -> IO (Result Bool)
previewComplete runtime transcript lastAudio ending quietMicros interruptible = status >>= finish
  where
    status = (,) <$> readTVarIO (interrupted runtime) <*> ((&&) <$> complete <*> drained)
    complete = announcementReady interruptible ending quietMicros
      <$> getMonotonicTimeNSec <*> readTVarIO transcript <*> readTVarIO lastAudio
    drained = (&&) <$> atomically (isEmptyTBQueue (outputQueue runtime)) <*> (not <$> readTVarIO (playing runtime))
    finish (cancelled, readyToEnd)
      | cancelled && interruptible = pure (Right False)
      | readyToEnd = pure (Right True)
      | otherwise = threadDelay (liveFrameMicros (config runtime)) *>
          previewComplete runtime transcript lastAudio ending quietMicros interruptible

sendToolEvent :: Runtime -> Value -> IO (Result ())
sendToolEvent runtime event = nextToolCommand runtime event >>= sendEvent runtime

nextToolCommand :: Runtime -> Value -> IO Value
nextToolCommand runtime event = (`numberedCommand` event) <$> atomically advance
  where
    counter = commandSequence runtime
    advance = modifyTVar' counter (+ 1) *> readTVar counter

setupWatchdog :: LiveConfig -> TVar Bool -> IO (Result ())
setupWatchdog cfg = awaitReady "live_setup_timeout" (liveSetupMicros cfg)

inputEpochs :: Runtime -> IO (Int, Int)
inputEpochs runtime = (,) <$> mediaEpoch (media runtime) <*> readTVarIO (generation runtime)

currentGeneration :: Runtime -> IO Int
currentGeneration = fmap (uncurry (+)) . inputEpochs

resetInputEpoch :: Runtime -> Resampler -> (Int, Int) -> IO (Result (Int, Int))
resetInputEpoch runtime converter previous = inputEpochs runtime >>= reset
  where
    reset current
      | current == previous = pure (Right current)
      | otherwise = (current <$) <$> resetResampler converter <* when changed discard
      where changed = fst current /= fst previous
    discard = atomically (void (flushTBQueue (inputQueue runtime)))

trackBackground :: Runtime -> Value -> IO ()
trackBackground runtime event = getMonotonicTimeNSec >>= record
  where
    kind = textField "type" event
    ident = textField "client_event_id" event
    greeted = kind == Just "session.instructions.appended" && ident == Just "phone_greeting"
    spoken = maybe False (not . T.null . T.strip . snd) (speechDelta event)
    publish = observeEvent (media runtime) (object ["type" .= ("phone.greeting_accepted" :: Text)])
    record now = when greeted publish *> atomically (markSpeech now *> (readTVar pending >>= acknowledge))
    markSpeech now = when spoken (writeTVar (lastTranscript runtime) now)
    pending = noticePending runtime
    acknowledge expected = when (kind == Just "session.commentary.appended" && ident == expected) (writeTVar pending Nothing)

reportProgress :: Runtime -> Progress -> IO (Result ())
reportProgress runtime previous = runExceptT (loop previous)
  where
    rules = liveBackground (config runtime)
    delay = threadDelay (backgroundPollMicros rules)
    observe = (,,,) <$> getMonotonicTimeNSec <*> readTVarIO (lastTranscript runtime)
      <*> readTVarIO (toolState runtime) <*> ((||) <$> progressSuppressed (media runtime) <*> mediaPaused (media runtime))
    loop prior = lift (delay *> observe) >>= report prior
    report prior (now, lastSpeech, state, hidden) = send *> lift (when spoken publish) *> loop next
      where
        pending = pendingDelegations state
        suppressed = hidden || any (pendingControl state) (Map.elems (knownCalls state))
        (next, messages) = progressStep rules now lastSpeech (not (Set.null pending)) suppressed prior
        send = mapM_ (ExceptT . sendToolEvent runtime) messages
        spoken = any ((== Just "session.commentary.append") . textField "type") messages
        publish = observeEvent (media runtime) (object ["type" .= ("phone.background_progress" :: Text),
          "pending_requests" .= Set.size pending])
    pendingControl state call = toolName call `elem` ["direct_call", "end_call"] && Map.notMember (toolCallId call) (outputs state)

recoverHandoff :: Runtime -> Value -> IO (Result ())
recoverHandoff runtime event = readTVarIO (noticeIds runtime) >>= recover
  where
    recover notices
      | recoverable notices event = recoverPending runtime
      | otherwise = pure (Left (failure "live_provider_error"))

recoverPending :: Runtime -> IO (Result ())
recoverPending runtime = atomically abandon >>= maybe (notifyRecovery runtime) (const (pure (Right ())))
  where
    limit = maxToolCalls (liveToolLimits (config runtime))
    abandon = modifyTVar' (toolState runtime) (abandonUncommitted limit) *> readTVar (noticePending runtime)

notifyRecovery :: Runtime -> IO (Result ())
notifyRecovery runtime = ((,) <$> instructions <*> commentary) >>= send
  where
    rules = liveBackground (config runtime)
    instructions = nextToolCommand runtime (appendCommand "session.instructions.append" (backgroundRecoveryInstructions rules))
    commentary = nextToolCommand runtime (appendCommand "session.commentary.append" (backgroundRecoveryCommentary rules))
    send (first, notice) = atomically register *> Effects.runAll (sendEvent runtime) commands
      where
        commands = [first, notice]
        ident = textField "event_id"
        ids = Set.fromList (mapMaybe ident commands)
        register = modifyTVar' (noticeIds runtime) (Set.union ids) *> writeTVar (noticePending runtime) (ident notice)
