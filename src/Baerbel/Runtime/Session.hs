{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Session
  ( ownerSession, playHandoff, runAnnouncement, withHandoff
  , CallExtras(..), startTakingNotes, meetingMedia, summariseMeeting
  ) where

import Baerbel.Core.Concurrent (microsToNanos)
import Baerbel.Core.AudioMetrics ( AudioDelivery(..) )
import Baerbel.Core.Accounts ( AccountConfig(..) )
import Baerbel.Core.Call ( Call(..), CallRules(..), CallTools(..), callTelephony )
import Baerbel.Core.Error (failure, Result)
import Baerbel.Core.Protocol ( announcementReady )
import Baerbel.Core.Routing ( RoutePhrases(..), announcement )
import Baerbel.Core.Session
import Baerbel.Core.Wording ( Wording(..) )
import Baerbel.Runtime.EndCall
    ( EndContext(..),
      EndEffects(..),
      executeEndCall,
      requestEndCall )
import Baerbel.Runtime.Live (LiveConfig(liveFrameMicros), appendTranscript, playUntilComplete, runLiveSession)
import Baerbel.Runtime.Port.Media (LiveControls(playAnnouncement, hasPendingTools, stopSession), Media(observeEvent, finishCall, beforeTool, afterTool, progressSuppressed, sendAudio, muteInput))
import Baerbel.Runtime.ManagedMedia
    ( Registry, ManagedCall(..), withManaged )
import Baerbel.Runtime.Mail (OwnerMail(..))
import Baerbel.Runtime.NoteRuntime
    ( NoteRuntime(notePending, noteExecute, noteEvent),
      withNoteRuntime )
import Baerbel.Runtime.Ringback ( withRingback )
import Baerbel.Runtime.Server ( socketMedia )
import Baerbel.Runtime.Services
    ( Service(..),
      Services,
      withCallServices,
      ownerProfileContext,
      ownerMail,
      dispatch )
import Baerbel.Runtime.Speech ( audiblePCM )
import Baerbel.Core.Telephony (TelephonyConfig(..))
import Baerbel.Runtime.Telephony.Handoff (Handoffs, claimHandoff)
import Baerbel.Runtime.Telephony.Owner (TelephonyMedia(..), OwnerControl(..), openOwner)
import Control.Concurrent ( threadDelay )
import Control.Concurrent.STM
    ( atomically, TVar, newTVarIO, readTVar, readTVarIO, writeTVar, modifyTVar' )
import Control.Exception ( bracket, finally )
import Control.Monad ( when, void )
import Data.Aeson ( Value, object, (.=) )
import Baerbel.Core.Usage ( destinationClass )
import Baerbel.Core.PutThrough ( foundNumbers, putThroughAllowed )
import Baerbel.Core.CallTranscript ( Turns, addHeard, hasTurns, noTurns, fullTranscript )
import qualified Data.Set as Set
import Data.Maybe ( fromMaybe, isJust )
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
runAnnouncement cfg transport completion quiet = ((,) <$> newTVarIO "" <*> newTVarIO Nothing) >>= play
  where
    play (transcript, lastAudio) = playUntilComplete cfg observed completed
      where
        observed = transport { observeEvent = \event -> mapM_ (record event) (appendTranscript event)
          , sendAudio = observeAudio (liveFrameMicros cfg) transport lastAudio, muteInput = pure True }
        record event append = atomically (modifyTVar' transcript append) *> observeEvent transport event
        completed = awaitAnnouncement transcript lastAudio completion quiet

observeAudio :: Int -> Media -> TVar (Maybe Word64) -> BS.ByteString -> IO (Result AudioDelivery)
observeAudio frameMicros transport lastAudio bytes =
  ((,) <$> sendAudio transport bytes <*> getMonotonicTimeNSec) >>= remember
  where
    remember (sent, now) = sent <$ when (sent == Right Delivered && audiblePCM bytes) record
      where
        speechEnd = now + microsToNanos frameMicros
        record = atomically (writeTVar lastAudio (Just speechEnd))

awaitAnnouncement :: TVar Text -> TVar (Maybe Word64) -> Text -> Int -> IO (Result ())
awaitAnnouncement transcript lastAudio completion quiet = completed >>= continue
  where
    completed = announcementReady False completion quiet <$> getMonotonicTimeNSec
      <*> readTVarIO transcript <*> readTVarIO lastAudio

    continue True = pure (Right ())
    continue False = threadDelay 20000 >> awaitAnnouncement transcript lastAudio completion quiet

ownerSession :: Call -> Services -> (Text -> Value -> IO ()) -> Registry -> Handoffs -> Text -> Socket -> IO (Result ())
ownerSession call factories observe registry handoffs identifier connection =
  withHandoff call handoffs identifier connection (observe identifier) answer
  where
    answer = withManaged registry identifier connection startObserved
    native = callTelephony call
    startObserved managed =
      let transport = (managedMedia managed) {observeEvent = observe identifier}
      in startOwner call factories native identifier managed {managedMedia = transport}

withHandoff :: Call -> Handoffs -> Text -> Socket -> (Value -> IO ()) -> IO (Result ()) -> IO (Result ())
withHandoff call handoffs identifier connection observe answer = claim >>= either (pure . Left) (maybe answer speak)
  where
    claim = claimHandoff (callTelephony call) handoffs identifier
    speak = playHandoff call connection observe

playHandoff :: Call -> Socket -> (Value -> IO ()) -> Text -> IO (Result ())
playHandoff call connection observe line = finally (boundedAnnouncement duration cfg transport completion quiet) (void (finishCall transport))
  where
    transport = socketMedia (socketRules (callRules call)) connection observe
    (cfg, completion, quiet, duration) = handoffAnnouncement call line

boundedAnnouncement :: Int -> LiveConfig -> Media -> Text -> Int -> IO (Result ())
boundedAnnouncement duration cfg transport completion quiet =
  Effects.within (failure "announcement_timeout") duration (runAnnouncement cfg transport completion quiet)

startOwner :: Call -> Services -> TelephonyConfig -> Text -> ManagedCall -> IO (Result ())
startOwner call factories native identifier managed = withRingback (ringRules (callRules call)) (managedMedia managed) $ \transport ->
  openOwnerSession call factories native identifier managed {managedMedia = transport}

openOwnerSession :: Call -> Services -> TelephonyConfig -> Text -> ManagedCall -> IO (Result ())
openOwnerSession call factories native identifier managed = bracket open Pin.closePin bind
  where
    open = Pin.newPinGate (pinConfiguration call)
    bind = bindOwner call factories native identifier managed

bindOwner :: Call -> Services -> TelephonyConfig -> Text -> ManagedCall -> Pin.PinGate -> IO (Result ())
bindOwner call factories native identifier managed pin = setKeypad managed (Pin.feedDigit pin) *> bind
  where
    run = runOwner call factories managed pin
    bind
      | directEnabled native || isJust (pinHash (callAccount call)) = Effects.withResult open closeOwner runBound
      | otherwise = run Nothing
    open = openOwner native (validator (callRules call)) (nativeMedia call managed pin) identifier
    runBound owner
      | directEnabled native = setReattachAllowed managed (ownerCanResume owner) *> run (Just owner)
      | otherwise = run Nothing

ownerCanResume :: OwnerControl -> IO Bool
ownerCanResume owner = available <$> ownerAnswered owner <*> ownerIsEnded owner
  where available answered ended = not (answered || ended)

nativeMedia :: Call -> ManagedCall -> Pin.PinGate -> TelephonyMedia
nativeMedia call managed pin = TelephonyMedia
  { announceRoute = \route label -> announceManaged call managed (announcement phrases route label) (phraseCompletion phrases) True
  , pauseMedia = pauseManaged managed, resumeExisting = resumeManaged managed
  , waitResumed = waitManaged managed, keypadDigit = Pin.feedDigit pin
  }
  where phrases = speech (callWording call)

announceManaged :: Call -> ManagedCall -> Text -> Text -> Bool -> IO (Result Bool)
announceManaged call managed line completion interruptible =
  managedControls managed >>= maybe (pure (Left (failure "announcement_unavailable"))) play
  where
    rules = callRules call
    play current = Effects.within (failure "announcement_timeout") (ownerAnnounceMicros rules)
      (playAnnouncement current (announcementConfig call line) completion (ownerQuietMicros rules) interruptible)

runOwner :: Call -> Services -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> IO (Result ())
runOwner call factories managed pin owner = withCallServices factories open
  where
    open services = sequenceA (ownerMail factories) >>= run services
    profile = fromMaybe (pure (Right "")) (ownerProfileContext factories)
    tools = mailTools (callTools (callRules call))
    current = managedMedia managed
    run services mail = profile >>= either (pure . Left) start
      where
        mailServices = [Service "mail" tools (executeMail session) | Just session <- [mail]]
        observe event = observeEvent current event *> mapM_ (`observeMail` event) mail
        monitored = managed {managedMedia = current {observeEvent = observe}}
        continue = continueOwner call (services ++ mailServices) monitored pin owner (queueMeeting <$> mail)
        start text = withNotes call mail (observeEvent current) (continue text)

withNotes :: Call -> Maybe OwnerMail -> (Value -> IO ()) -> (Maybe NoteRuntime -> IO (Result ())) -> IO (Result ())
withNotes call (Just mail) report action
  | ownerNotes (callAccount call) = withNoteRuntime (observer (callRules call)) (selection (callWording call)) (deliverNote mail) report (action . Just)
withNotes _ _ _ action = action Nothing

-- State of one owner call beyond the live session.
data CallExtras = CallExtras
  { foundSet :: TVar (Set.Set Text)  -- numbers Maps returned, for put-through rules
  , noting :: TVar Bool  -- note-taker mode: silent, listening, no tools
  , meeting :: TVar Turns  -- what she heard while taking notes
  , emailTask :: Maybe (Text -> Text -> IO ())  -- queue a task whose result is emailed
  }

continueOwner :: Call -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Maybe (Text -> Text -> IO ()) -> Text -> Maybe NoteRuntime -> IO (Result ())
continueOwner call services managed pin owner queue profile notesRuntime =
  ((,) <$> getCurrentTime <*> newExtras) >>= open
  where
    newExtras = attach <$> newTVarIO Set.empty <*> newTVarIO False <*> newTVarIO noTurns
    attach found active heard = CallExtras found active heard queue
    open (now, extras) = either (pure . Left) run configured
      where
        configured = ownerConfiguration call services managed pin owner profile notesRuntime now extras
        run (cfg, handlers) = runOwnerMedia cfg handlers managed pin owner notesRuntime extras

ownerConfiguration :: Call -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Text -> Maybe NoteRuntime -> UTCTime -> CallExtras -> Result (LiveConfig, [Service])
ownerConfiguration call services managed pin owner profile notesRuntime now extras =
  configure <$> ownerServices call services managed pin owner notesRuntime extras
  where
    opening = T.replace "{{salutation}}" (salutation call now) (ownText call greetingText greetingDefault)
    configure handlers = (liveConfiguration call session opening, handlers)
      where
        schemas = hostedTools call ++ concatMap serviceTools handlers
        session = buildSessionWithProfile call now profile schemas

-- Everyone must hear the complete notice before the session collects meeting turns.
startTakingNotes :: TVar Bool -> IO (Result Bool) -> IO (Result ())
startTakingNotes active notice = runExceptT (ExceptT notice >>= begin)
  where
    begin True = lift (atomically (writeTVar active True))
    begin False = except (Left (failure "announcement_incomplete"))

ownerServices :: Call -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Maybe NoteRuntime -> CallExtras -> Result [Service]
ownerServices call services managed pin owner notesRuntime extras = withHelp <$> Tools.help (helpTexts rules) schemas
  where
    withHelp value = map silenced (available ++ [helpService])
      where helpService = Service "assistant" (helpTools tools) (\_ _ _ -> pure (Right value))

    rules = callRules call
    tools = callTools rules
    account = callAccount call
    found = foundSet extras
    -- While taking notes she uses no tools at all, whatever she hears.
    silenced service = service {serviceExecute = quietGuard (serviceExecute service)}
    quietGuard execute name args request = readTVarIO (noting extras) >>= run
      where
        run True = pure (Left (failure "note_taking_active"))
        run False = execute name args request

    noteTaking = [Service "note_taker" (noteTakerTools tools) startNotes | noteTaker account, isJust (emailTask extras)]
    startNotes _ _ _ = fmap (const takingNotes) <$> startTakingNotes (noting extras) notice
    notice = announceManaged call managed (noteAnnouncement wording) (noteCompletion wording) False
    wording = callWording call
    takingNotes = object ["status" .= ("ok" :: Text), "result" .= ("taking_notes" :: Text), "instruction" .= noteSilence wording]
    calling = maybe [] (\control -> [Service "direct" (directTools tools) (guarded (executeDirect control))]) owner
    -- On plans with PHONE_ASSISTANT_PUT_THROUGH=found, only numbers Maps returned in this call.
    guarded execute name args request = readTVarIO found >>= run
      where
        run known
          | putThroughAllowed (putThrough account) known args = execute name args request
          | otherwise = pure (Left (failure "put_through_needs_found_number"))

    notesService = maybe [] (\notes -> [Service "owner_note" (ownerNoteTools tools) (noteExecute notes)]) notesRuntime
    end = Service "end" (endTools tools) (executeOwnerEnd managed pin notesRuntime call)
    integrated = inOrder (integrationOrder rules) serviceName (services ++ notesService)
    available = integrated ++ calling ++ noteTaking ++ [end]
    schemas = hostedTools call ++ concatMap serviceTools available ++ helpTools tools

executeOwnerEnd :: ManagedCall -> Pin.PinGate -> Maybe NoteRuntime -> Call -> Text -> Value -> Text -> IO (Result Value)
executeOwnerEnd managed pin notesRuntime call _ args requestId = requestEndCall (managedControls managed) args run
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

runOwnerMedia :: LiveConfig -> [Service] -> ManagedCall -> Pin.PinGate -> Maybe OwnerControl -> Maybe NoteRuntime -> CallExtras -> IO (Result ())
runOwnerMedia cfg services managed pin owner notesRuntime extras = (live <* summariseMeeting extras) >>= finish
  where
    base = managedMedia managed
    live = runLiveSession cfg (dispatch services) (meetingMedia extras ownerMedia)
    ownerMedia = base
      { muteInput = Pin.collecting pin, beforeTool = Pin.prepareTool pin
      , observeEvent = \event -> observeEvent base event *> mapM_ (`noteEvent` event) notesRuntime
      , afterTool = rememberNumbers
      , progressSuppressed = or <$> sequence [readTVarIO (noting extras), Pin.collecting pin, maybe (pure False) notePending notesRuntime]
      }
    rememberNumbers name output = atomically (modifyTVar' (foundSet extras) (Set.union found)) *> afterOwnerTool managed owner name output
      where found = Set.fromList (foundNumbers name output)
    finish result = maybe (pure result) (checkAnswer result) owner
    checkAnswer result control = ownerAnswered control >>= choose
      where
        choose False = pure result
        choose True = connected control
    -- Bärbel has put the owner through; the call is metered until it ends.
    connected control = observation >>= publish
      where
        observation = (,,,) <$> Effects.monotonicSeconds <*> waitOwnerFinished control
          <*> Effects.monotonicSeconds <*> ownerDestination control
        publish (started, result, ended, destination) = result <$ observeEvent base (connectedEvent started ended destination)
    connectedEvent started ended destination = object ["type" .= ("phone.connected_finished" :: Text)
      , "destination" .= maybe "abroad" destinationClass destination, "seconds" .= (round (ended - started) :: Int)]

-- Silence playback while taking notes and keep the caller's live input connected.
meetingMedia :: CallExtras -> Media -> Media
meetingMedia extras transport = transport
  { sendAudio = \frame -> readTVarIO (noting extras) >>= play frame
  , observeEvent = \event -> observeEvent transport event *> atomically (listen event)
  }
  where
    play _ True = pure (Right Suppressed)
    play frame False = sendAudio transport frame
    listen event = readTVar (noting extras) >>= \quiet -> when quiet (modifyTVar' (meeting extras) (addHeard event))

-- After a call she took notes in, the transcript becomes a task for the task
-- worker: summarise, and email the result in the owner's language.
summariseMeeting :: CallExtras -> IO ()
summariseMeeting extras = atomically snapshot >>= enqueue
  where
    snapshot = (,) <$> readTVar (noting extras) <*> readTVar (meeting extras)
    enqueue (True, heard) | hasTurns heard, Just queue <- emailTask extras =
      randomUUID >>= \ident -> queue ("meeting-" <> ident) (fullTranscript heard)
    enqueue _ = pure ()

afterOwnerTool :: ManagedCall -> Maybe OwnerControl -> Text -> Value -> IO ()
afterOwnerTool managed owner name _
  | name /= "direct_call" = pure ()
  | otherwise = answered >>= flip when stop
  where
    answered = maybe (pure False) ownerAnswered owner
    stop = managedControls managed >>= mapM_ stopSession
