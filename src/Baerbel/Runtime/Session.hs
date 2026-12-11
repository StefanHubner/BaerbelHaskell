{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Session
  ( ownerSession, playHandoff, runAnnouncement
  , CallExtras(..), summariseMeeting
  ) where

import Baerbel.Core.Concurrent (microsToNanos)
import Baerbel.Core.AudioMetrics ( AudioDelivery(..) )
import Baerbel.Core.Accounts ( AccountConfig(..) )
import Baerbel.Core.Call ( Call(..), CallRules(..), CallTools(..), callTelephony )
import Baerbel.Core.Error (failure, orFailure, Result)
import Baerbel.Core.Protocol ( announcementReady )
import Baerbel.Core.Routing ( RoutePhrases(..), announcement )
import Baerbel.Core.Session
import Baerbel.Core.Wording ( Wording(..) )
import Baerbel.Runtime.EndCall
    ( EndContext(..),
      EndEffects(..),
      executeEndCall,
      parseEndReason )
import Baerbel.Runtime.Live
    ( LiveConfig(liveFrameMicros),
      appendTranscript,
      LiveControls(playAnnouncement, hasPendingTools, stopSession),
      Media(observeEvent, finishCall, beforeTool, observeInputAudio,
            afterTool, progressSuppressed, sendAudio, muteInput, mediaPaused),
      runLiveSession )
import Baerbel.Runtime.Logging ( Report, reportOwnerEvent )
import Baerbel.Runtime.ManagedMedia
    ( Registry, ManagedCall(..), withManaged )
import Baerbel.Runtime.NoteRuntime
    ( NoteRuntime(notePending, noteExecute, noteEvent, noteAudio),
      withNoteRuntime )
import Baerbel.Runtime.Recording ( Archive, closeRecording )
import Baerbel.Runtime.Ringback ( withRingback )
import Baerbel.Runtime.Server ( socketMedia )
import Baerbel.Runtime.Services
    ( Service(..),
      Services,
      withCallServices,
      deliverOwnerNote,
      ownerProfileContext,
      ownerMail,
      dispatch )
import Baerbel.Runtime.Speech ( audiblePCM )
import Baerbel.Core.Telephony (TelephonyConfig(..))
import Baerbel.Runtime.Telephony.Handoff (Handoffs, claimHandoff)
import Baerbel.Runtime.Telephony.Owner (TelephonyMedia(..), OwnerControl(..), openOwner)
import Control.Concurrent ( threadDelay )
import Control.Concurrent.Async ( race )
import Control.Concurrent.STM
    ( atomically, TVar, newTVarIO, readTVar, readTVarIO, writeTVar, modifyTVar' )
import Control.Exception ( finally )
import Control.Monad ( when, void )
import Data.Aeson ( Value, object, (.=) )
import Baerbel.Core.Usage ( destinationClass )
import Baerbel.Core.PutThrough ( foundNumbers, putThroughAllowed )
import Baerbel.Core.CallTranscript ( Turns, addHeard, hasTurns, noTurns, renderTurns )
import qualified Data.Set as Set
import Data.List ( sortOn, elemIndex )
import Data.Maybe ( fromMaybe, isJust, listToMaybe )
import Data.Text ( Text )
import Data.Time ( UTCTime, getCurrentTime )
import Data.Word ( Word64 )
import GHC.Clock ( getMonotonicTimeNSec )
import Network.Socket ( Socket )
import qualified Data.ByteString as BS
import qualified Baerbel.Runtime.Effects as Effects
import qualified Baerbel.Runtime.Pin as Pin
import qualified Data.Text as T
import qualified Baerbel.Core.Tools as Tools
import Baerbel.Runtime.Random (randomUUID)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)

runAnnouncement :: LiveConfig -> Media -> Text -> Int -> IO (Result ())
runAnnouncement cfg transport completion quiet = do
  transcript <- newTVarIO ""
  lastAudio <- newTVarIO Nothing
  let observed = transport
        { observeEvent = mapM_ (atomically . modifyTVar' transcript) . appendTranscript
        , sendAudio = observeAudio (liveFrameMicros cfg) transport lastAudio
        , muteInput = pure True
        }
      session = runLiveSession cfg unavailable observed
      completed = awaitAnnouncement transcript lastAudio completion quiet
      unavailable _ _ _ = pure (Left (failure "announcement_has_no_tools"))
  result <- race session completed
  pure $ case result of
    Left (Right ()) -> Left (failure "announcement_incomplete")
    Left (Left err) -> Left err
    Right completionResult -> completionResult

observeAudio :: Int -> Media -> TVar (Maybe Word64) -> BS.ByteString -> IO (Result AudioDelivery)
observeAudio frameMicros transport lastAudio bytes = do
  sent <- sendAudio transport bytes
  now <- getMonotonicTimeNSec
  let speechEnd = now + microsToNanos frameMicros
  when (sent == Right Delivered && audiblePCM bytes) (atomically (writeTVar lastAudio (Just speechEnd)))
  pure sent

awaitAnnouncement :: TVar Text -> TVar (Maybe Word64) -> Text -> Int -> IO (Result ())
awaitAnnouncement transcript lastAudio completion quiet = do
  now <- getMonotonicTimeNSec
  heard <- readTVarIO transcript
  lastSpeech <- readTVarIO lastAudio
  let complete = announcementReady False completion quiet now heard lastSpeech
  continue complete
  where
    continue True = pure (Right ())
    continue False = threadDelay 20000 >> awaitAnnouncement transcript lastAudio completion quiet

ownerSession :: Call -> Services -> Report -> Registry -> Handoffs -> Text -> Socket -> IO (Result ())
ownerSession call factories report registry handoffs identifier connection = runExceptT $ do
  claimed <- ExceptT (claimHandoff native handoffs identifier)
  ExceptT (maybe answer (playHandoff call connection) claimed)
  where
    answer = withManaged registry identifier connection startObserved
    native = callTelephony call
    startObserved managed =
      let transport = (managedMedia managed) {observeEvent = reportOwnerEvent report identifier}
      in startOwner call factories native identifier managed {managedMedia = transport}

playHandoff :: Call -> Socket -> Text -> IO (Result ())
playHandoff call connection line = finally (boundedAnnouncement duration cfg transport completion quiet) (void (finishCall transport))
  where
    transport = socketMedia (socketRules (callRules call)) connection (const (pure ())) (const (pure ()))
    (cfg, completion, quiet, duration) = handoffAnnouncement call line

boundedAnnouncement :: Int -> LiveConfig -> Media -> Text -> Int -> IO (Result ())
boundedAnnouncement duration cfg transport completion quiet =
  Effects.within (failure "announcement_timeout") duration (runAnnouncement cfg transport completion quiet)

startOwner :: Call -> Services -> TelephonyConfig -> Text -> ManagedCall -> IO (Result ())
startOwner call factories native identifier managed = withRingback (ringRules (callRules call)) (managedMedia managed) $ \transport ->
  openOwnerSession call factories native identifier managed {managedMedia = transport}

openOwnerSession :: Call -> Services -> TelephonyConfig -> Text -> ManagedCall -> IO (Result ())
openOwnerSession call factories native identifier managed = runExceptT $ do
  pin <- ExceptT (Pin.newPinGate (pinConfiguration call))
  ExceptT (finally (bindOwner call factories native identifier managed pin) (Pin.closePin pin))

bindOwner :: Call -> Services -> TelephonyConfig -> Text -> ManagedCall -> Pin.PinGate -> IO (Result ())
bindOwner call factories native identifier managed pin = do
  setKeypad managed (Pin.feedDigit pin)
  bind nativeRequired
  where
    nativeRequired = directEnabled native || not (T.null (pinHash (callAccount call)))
    bind False = runOwner call factories managed pin Nothing
    bind True = runExceptT $ do
      let hooks = nativeMedia call managed pin
      owner <- ExceptT (openOwner native (validator (callRules call)) hooks identifier)
      ExceptT (finally (runBoundSession owner) (closeOwner owner))
    runBoundSession owner
      | directEnabled native = do
          setReattachAllowed managed (ownerCanResume owner)
          runOwner call factories managed pin (Just owner)
      | otherwise = runOwner call factories managed pin Nothing

ownerCanResume :: OwnerControl -> IO Bool
ownerCanResume owner = do
  answered <- ownerAnswered owner
  ended <- ownerIsEnded owner
  pure (not (answered || ended))

nativeMedia :: Call -> ManagedCall -> Pin.PinGate -> TelephonyMedia
nativeMedia call managed pin = TelephonyMedia
  { announceRoute = \route label -> announceManaged call managed (announcement phrases route label) (phraseCompletion phrases) True
  , pauseMedia = pauseManaged managed, resumeExisting = resumeManaged managed
  , waitResumed = waitManaged managed, keypadDigit = Pin.feedDigit pin
  }
  where phrases = speech (callWording call)

announceManaged :: Call -> ManagedCall -> Text -> Text -> Bool -> IO (Result Bool)
announceManaged call managed line completion interruptible = do
  controls <- managedControls managed
  maybe (pure (Left (failure "announcement_unavailable"))) play controls
  where
    rules = callRules call
    play current = Effects.within (failure "announcement_timeout") (ownerAnnounceMicros rules)
      (playAnnouncement current (announcementConfig call line) completion (ownerQuietMicros rules) interruptible)

runOwner :: Call -> Services -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> IO (Result ())
runOwner call factories managed pin owner = withCallServices factories $ \services -> do
  mail <- sequenceA (ownerMail factories)
  let mailServices = [Service "mail" (mailTools (callTools (callRules call))) execute | Just (execute, _, _) <- [mail]]
      queued = [queue | Just (_, _, queue) <- [mail]]
      current = managedMedia managed
      observe event = observeEvent current event >> mapM_ (\(_, record, _) -> record event) mail
      monitored = managed {managedMedia = current {observeEvent = observe}}
  context <- fromMaybe (pure (Right "")) (ownerProfileContext factories)
  archive <- openArchive call owner
  let run text = withNotes call factories archive (observeEvent (managedMedia managed)) (continueOwner call (services ++ mailServices) monitored pin owner (listToMaybe queued) text)
  finally (runExceptT (except context >>= ExceptT . run)) (maybe (pure ()) closeRecording archive)

openArchive :: Call -> Maybe OwnerControl -> IO (Maybe Archive)
openArchive call owner
  | not (ownerNotes (callAccount call)) = pure Nothing
  | otherwise = case owner of
      Nothing -> pure Nothing
      Just controller -> either (const Nothing) Just <$> ownerRecording controller

withNotes :: Call -> Services -> Maybe Archive -> (Value -> IO ()) -> (Maybe NoteRuntime -> IO (Result ())) -> IO (Result ())
withNotes call factories archive report action
  | not (ownerNotes (callAccount call)) = action Nothing
  | otherwise = case deliverOwnerNote factories of
      Nothing -> pure (Left (failure "owner_note_mail_unavailable"))
      Just prepare -> do
        deliver <- prepare
        withNoteRuntime (observer (callRules call)) (selection (callWording call)) archive deliver report (action . Just)

-- State of one owner call beyond the live session.
data CallExtras = CallExtras
  { foundSet :: TVar (Set.Set Text)  -- numbers Maps returned, for put-through rules
  , noting :: TVar Bool  -- note-taker mode: silent, listening, no tools
  , meeting :: TVar Turns  -- what she heard while taking notes
  , emailTask :: Maybe (Text -> Text -> IO ())  -- queue a task whose result is emailed
  }

continueOwner :: Call -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Maybe (Text -> Text -> IO ()) -> Text -> Maybe NoteRuntime -> IO (Result ())
continueOwner call services managed pin owner queue profile notesRuntime = runExceptT $ do
  now <- lift getCurrentTime
  extras <- lift (CallExtras <$> newTVarIO Set.empty <*> newTVarIO False <*> newTVarIO noTurns <*> pure queue)
  (cfg, handlers) <- except (ownerConfiguration call services managed pin owner profile notesRuntime now extras)
  ExceptT (runOwnerMedia call cfg handlers managed pin owner notesRuntime extras)

ownerConfiguration :: Call -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Text -> Maybe NoteRuntime -> UTCTime -> CallExtras -> Result (LiveConfig, [Service])
ownerConfiguration call services managed pin owner profile notesRuntime now extras = do
  handlers <- ownerServices call services managed pin owner notesRuntime extras
  let schemas = hostedTools call ++ concatMap serviceTools handlers
      session = buildSessionWithProfile call now profile schemas
      opening = T.replace "{{salutation}}" (salutation call now) (ownText call greetingText greetingDefault)
  pure (liveConfiguration call session opening, handlers)

ownerServices :: Call -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Maybe NoteRuntime -> CallExtras -> Result [Service]
ownerServices call services managed pin owner notesRuntime extras = do
  value <- Tools.help (helpTexts rules) schemas
  let helpService = Service "assistant" (helpTools tools) (\_ _ _ -> pure (Right value))
  Right (map silenced (available ++ [helpService]))
  where
    rules = callRules call
    tools = callTools rules
    account = callAccount call
    found = foundSet extras
    -- While taking notes she uses no tools at all, whatever she hears.
    silenced service = service {serviceExecute = \name args request -> do
      quiet <- readTVarIO (noting extras)
      if quiet then pure (Left (failure "note_taking_active")) else serviceExecute service name args request}
    noteTaking = [Service "note_taker" (noteTakerTools tools) startNotes | noteTaker account, isJust (emailTask extras)]
    startNotes _ _ _ = do
      -- Everyone hears that notes are being taken; then she goes silent.
      _ <- announceManaged call managed (noteAnnouncement (callWording call)) (noteCompletion (callWording call)) False
      atomically (writeTVar (noting extras) True)
      pure (Right (object ["status" .= ("ok" :: Text), "result" .= ("taking_notes" :: Text)
        , "instruction" .= ("Stay silent until the call ends. Do not answer anyone." :: Text)]))
    calling = maybe [] (\control -> [Service "direct" (directTools tools) (guarded (executeDirect control))]) owner
    -- On plans with PHONE_ASSISTANT_PUT_THROUGH=found, only numbers Maps returned in this call.
    guarded execute name args request = do
      known <- readTVarIO found
      if putThroughAllowed (putThrough account) known args
        then execute name args request
        else pure (Left (failure "put_through_needs_found_number"))
    notesService = maybe [] (\notes -> [Service "owner_note" (ownerNoteTools tools) (noteExecute notes)]) notesRuntime
    end = Service "end" (endTools tools) (executeOwnerEnd managed pin notesRuntime call)
    order = integrationOrder rules
    rank service = fromMaybe (length order) (elemIndex (servicePrefix service) order)
    integrated = sortOn rank (services ++ notesService)
    available = integrated ++ calling ++ noteTaking ++ [end]
    schemas = hostedTools call ++ concatMap serviceTools available ++ helpTools tools

executeOwnerEnd :: ManagedCall -> Pin.PinGate -> Maybe NoteRuntime -> Call -> Text -> Value -> Text -> IO (Result Value)
executeOwnerEnd managed pin notesRuntime call _ args requestId = runExceptT $ do
  controls <- lift (managedControls managed)
  current <- except (orFailure "end_call_unavailable" controls)
  reason <- except (parseEndReason args)
  ExceptT (run current reason)
  where
    run current = executeEndCall (endConfiguration call) (endSnapshot managed pin notesRuntime current requestId) (endEffects managed current call)

endSnapshot :: ManagedCall -> Pin.PinGate -> Maybe NoteRuntime -> LiveControls -> Text -> IO EndContext
endSnapshot managed pin notesRuntime controls requestId = EndContext True
  <$> managedPaused managed <*> Pin.collecting pin <*> maybe (pure False) notePending notesRuntime
  <*> hasPendingTools controls requestId

endEffects :: ManagedCall -> LiveControls -> Call -> EndEffects
endEffects managed controls call = EndEffects
  { announceFarewell = \line completion -> announceManaged call managed line completion True
  , terminateCall = finishCall (managedMedia managed)
  , markEnded = stopSession controls
  }

runOwnerMedia :: Call -> LiveConfig -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Maybe NoteRuntime -> CallExtras -> IO (Result ())
runOwnerMedia call cfg services managed pin owner notesRuntime extras = do
  let transport = (managedMedia managed)
        { muteInput = Pin.collecting pin, beforeTool = Pin.prepareTool pin
        , observeEvent = \event -> do
            observeEvent (managedMedia managed) event
            maybe (pure ()) (`noteEvent` event) notesRuntime
            atomically (readTVar (noting extras) >>= \quiet -> when quiet (modifyTVar' (meeting extras) (addHeard event)))
        -- Silent while taking notes: her voice is not played.
        , mediaPaused = (||) <$> readTVarIO (noting extras) <*> mediaPaused (managedMedia managed)
        , observeInputAudio = maybe (const (pure ())) noteAudio notesRuntime
        , afterTool = \name output -> do
            atomically (modifyTVar' (foundSet extras) (Set.union (Set.fromList (foundNumbers name output))))
            afterOwnerTool managed owner name output
        , progressSuppressed = (||) <$> Pin.collecting pin <*> maybe (pure False) notePending notesRuntime
        }
  result <- runLiveSession cfg (dispatch services) transport
  summariseMeeting call extras
  answered <- maybe (pure False) ownerAnswered owner
  finish answered result
  where
    finish True result = maybe (pure result) connected owner
    finish False result = pure result
    -- Bärbel has put the owner through; the call is metered until it ends.
    connected control = do
      started <- Effects.monotonicSeconds
      finished <- waitOwnerFinished control
      ended <- Effects.monotonicSeconds
      destination <- ownerDestination control
      observeEvent (managedMedia managed) (object ["type" .= ("phone.connected_finished" :: Text)
        , "destination" .= maybe "abroad" destinationClass destination, "seconds" .= (round (ended - started) :: Int)])
      pure finished

-- After a call she took notes in, the transcript becomes a task for the task
-- worker: summarise, and email the result in the owner's language.
summariseMeeting :: Call -> CallExtras -> IO ()
summariseMeeting call extras = do
  quiet <- readTVarIO (noting extras)
  heard <- readTVarIO (meeting extras)
  case (quiet && hasTurns heard, emailTask extras) of
    (True, Just queue) -> do
      ident <- randomUUID
      queue ("meeting-" <> ident) (summaryRequest (callWording call) <> renderTurns 60000 heard)
    _ -> pure ()

afterOwnerTool :: ManagedCall -> Maybe OwnerControl -> Text -> Value -> IO ()
afterOwnerTool managed owner name _
  | name /= "direct_call" = pure ()
  | otherwise = do
      answered <- maybe (pure False) ownerAnswered owner
      controls <- managedControls managed
      when answered (maybe (pure ()) stopSession controls)
