{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
module Baerbel.Runtime.Telephony.Owner
  ( TelephonyMedia(..), OwnerControl(..), openOwner, routeHome ) where

import Baerbel.Core.AMI (callEvent)
import Baerbel.Core.Asterisk (directCallContext, resumeContext)
import Baerbel.Runtime.Port.AGI (agiCommand)
import Baerbel.Runtime.Port.AMI (AMI(..), AMIRules, Channel(channelMessageOnly, channelUniqueId, channelName), checkVariable, connectAMI, getVariable, hangup, Message, ownerChannel, redirect, setVariables)
import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.CallState (CallState(callChannel, callResults, callId, callControlLost, callPhase, callRequest), DialRequest(dialRequestId, DialRequest, dialRoute, dialLabel), Phase(Conversing, Announcing, Connected, RedirectPending, Forwarded, Ended), initialCall, proposeRoute, requestDial, nativeEvent)
import Baerbel.Core.Error ( Failure(..), Result, failure )
import Baerbel.Core.JSON ( resultValue )
import Baerbel.Core.Routing (NumberValidator, Route, Permission(Owner, Screening), selectRoute)
import Baerbel.Core.Telephony
import Baerbel.Runtime.Concurrent ( stateMVar, updateMVar )
import Baerbel.Runtime.Effects (Run)
import Baerbel.Runtime.Recording ( Archive, openRecording )
import Control.Concurrent (MVar, newMVar, readMVar, withMVar)
import Control.Concurrent.STM
    ( TChan,
      atomically,
      newBroadcastTChanIO,
      dupTChan,
      readTChan,
      writeTChan )
import Control.Exception (onException)
import Control.Monad ( when, unless, void )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson ( object, Value(String, Object), KeyValue((.=)) )
import Data.ByteString ( ByteString )
import Data.Maybe ( fromMaybe, isNothing )
import Data.Text ( Text )
import Network.Socket ( Socket )
import System.Timeout ( timeout )
import qualified Baerbel.Runtime.Effects as Effects
import Baerbel.Runtime.Random (randomHex, randomUUID)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M

data TelephonyMedia = TelephonyMedia
  { announceRoute :: Route -> Maybe Text -> IO (Result Bool)
  , pauseMedia :: IO (), resumeExisting :: IO ()
  , waitResumed :: Int -> IO (Result ()), keypadDigit :: ByteString -> IO () }

data OwnerControl = OwnerControl
  { executeDirect :: Text -> Value -> Text -> IO (Result Value), closeOwner :: IO (), ownerRecording :: IO (Result Archive)
  , waitOwnerFinished :: IO (Result ()), ownerIsEnded :: IO Bool, ownerAnswered :: IO Bool
  -- The route of the call Bärbel last dialled for the owner, once there is one.
  , ownerDestination :: IO (Maybe Route) }

data OwnerRuntime = OwnerRuntime
  { ownerAMI :: AMI, ownerState :: MVar CallState, ownerEvents :: TChan ()
  , ownerLock :: MVar (), ownerConfig :: TelephonyConfig, ownerMedia :: TelephonyMedia
  , ownerReconnect :: IO (Result ()) }

bindOwner :: AMIRules -> AMI -> Text -> IO (Result Channel)
bindOwner rules ami identifier = (>>= ownerChannel rules identifier) <$> statuses
  where
    statuses :: IO (Result [Message])
    statuses = amiAction ami "Status" [("Variables", "PA_CALL_ID,PA_OWNER_AUTHORIZED,PA_PERMISSION")] (Just "StatusComplete")

openOwner :: TelephonyConfig -> NumberValidator -> TelephonyMedia -> Text -> IO (Result OwnerControl)
openOwner cfg validate media identifier = runExceptT $ do
  state <- lift (newMVar Nothing)
  events <- lift newBroadcastTChanIO
  ami <- ExceptT (connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (observeOwner state events media))
  ExceptT (finishOwner cfg validate media identifier state events ami)

finishOwner :: TelephonyConfig -> NumberValidator -> TelephonyMedia -> Text -> MVar (Maybe CallState) -> TChan () -> AMI -> IO (Result OwnerControl)
finishOwner cfg validate media identifier pending events ami = do
  bound <- bindOwner (amiRules cfg) ami identifier
  case bound of
    Left problem -> amiClose ami >> pure (Left problem)
    Right channel -> createOwner cfg validate media identifier pending events ami channel

createOwner :: TelephonyConfig -> NumberValidator -> TelephonyMedia -> Text -> MVar (Maybe CallState) -> TChan () -> AMI -> Channel -> IO (Result OwnerControl)
createOwner cfg validate media identifier pending events ami channel = do
  let initial = initialCall identifier Owner channel
  state <- newMVar initial
  lock <- newMVar ()
  updateMVar pending (const (Just initial))
  active <- newMVar ami
  let proxy = proxyAMI active
  let reconnect = reconnectOwner cfg pending events media active
  let runtime = OwnerRuntime proxy state events lock cfg media reconnect
  pure (Right (OwnerControl (executeOwner runtime pending validate) (shutdownOwner runtime pending) (recordOwner runtime) (waitFinished runtime pending) (ended pending) (maybe False ((== Connected) . callPhase) <$> readMVar pending) (destination <$> readMVar pending)))
  where destination current = dialRoute <$> (current >>= callRequest)

-- Callback state is independent of the command lock, so Hangup and DTMF can
-- arrive while an announcement or native dial is awaiting completion.
observeOwner :: MVar (Maybe CallState) -> TChan () -> TelephonyMedia -> Message -> IO ()
observeOwner state events media message = do
  snapshot <- stateMVar state update
  let digit = snapshot >>= sendDigit message
  maybe (pure ()) (keypadDigit media) digit
  atomically (writeTChan events ())
  where
    update :: Maybe CallState -> (Maybe CallState, Maybe CallState)
    update Nothing = (Nothing, Nothing)
    update (Just previous) = let (next, _) = nativeEvent (callEvent message) previous in (Just next, Just next)

ended :: MVar (Maybe CallState) -> IO Bool
ended state = maybe True ((== Ended) . callPhase) <$> readMVar state

currentState :: OwnerRuntime -> MVar (Maybe CallState) -> IO CallState
currentState runtime pending = do
  previous <- readMVar (ownerState runtime)
  fromMaybe previous <$> readMVar pending

saveState :: OwnerRuntime -> MVar (Maybe CallState) -> CallState -> IO ()
saveState runtime pending state = do
  updateMVar (ownerState runtime) (const state)
  updateMVar pending preserve
  where
    preserve :: Maybe CallState -> Maybe CallState
    preserve (Just previous) | callPhase previous `elem` [Connected, Ended] = Just previous {callResults = M.union (callResults state) (callResults previous)}
    preserve _ = Just state

executeOwner :: OwnerRuntime -> MVar (Maybe CallState) -> NumberValidator -> Text -> Value -> Text -> IO (Result Value)
executeOwner runtime pending validate name args requestId = withMVar (ownerLock runtime) operation
  where
    operation :: () -> IO (Result Value)
    operation () = runExceptT $ do
      (mode, parsed) <- except (parseDirect (telephonyRules (ownerConfig runtime)) name args)
      let routes = routeSettings (ownerConfig runtime)
      route <- except (selectRoute validate routes Owner (argumentNumber parsed))
      state <- lift (currentState runtime pending)
      maybe (executeBound runtime pending mode requestId parsed route state) except (cachedCommand (directEnabled (ownerConfig runtime)) requestId state)

runDirect :: OwnerRuntime -> MVar (Maybe CallState) -> DirectMode -> Text -> DirectArgs -> Route -> IO (Result Value)
runDirect runtime pending mode requestId args route = do
  token <- randomHex 16
  attempt <- randomUUID
  now <- Effects.monotonicSeconds
  state <- currentState runtime pending
  let request = DialRequest requestId attempt (argumentToken args) route (argumentLabel args) (argumentConfirmed args) token now
  case mode of
    InspectRoute -> do
      let (updated, result) = proposeRoute (routePhrases (ownerConfig runtime)) now token route (argumentLabel args) state
      saveState runtime pending updated
      pure (Right result)
    DialNumber -> executeDial runtime pending request state

executeDial :: OwnerRuntime -> MVar (Maybe CallState) -> DialRequest -> CallState -> IO (Result Value)
executeDial runtime pending request state = case requestDial (routePhrases config) (directEnabled config) request state of
  Left problem -> pure (Left problem)
  Right (updated, _, Just result) -> saveState runtime pending updated >> pure (Right result)
  Right (updated, _, Nothing) -> saveState runtime pending updated >> announceDial runtime pending request
  where config = ownerConfig runtime

announceDial :: OwnerRuntime -> MVar (Maybe CallState) -> DialRequest -> IO (Result Value)
announceDial runtime pending request = do
  spoken <- announceRoute (ownerMedia runtime) (dialRoute request) (dialLabel request)
  case spoken of
    Left _ -> storeOutcome runtime pending request (object ["status" .= ("error" :: Text), "result" .= ("rejected" :: Text), "error" .= ("route_announcement_failed_no_call" :: Text)])
    Right False -> storeOutcome runtime pending request (object ["status" .= ("ok" :: Text), "result" .= ("cancelled" :: Text), "reason" .= ("owner_interrupted_before_dial" :: Text)])
    Right True -> dialOrRecover runtime pending request `onException` recoverOwner runtime pending

owned :: OwnerRuntime -> MVar (Maybe CallState) -> IO (Result Channel)
owned runtime pending = runExceptT $ do
  state <- lift (currentState runtime pending)
  when (callControlLost state) (ExceptT (ownerReconnect runtime))
  let channel = callChannel state
  mapM_ (checkVariable (ownerAMI runtime) channel) [("PA_CALL_ID", callId state), ("PA_OWNER_AUTHORIZED", "1"), ("PA_PERMISSION", "owner")]
  pure channel

nativeDial :: OwnerRuntime -> MVar (Maybe CallState) -> DialRequest -> Run Value
nativeDial runtime pending request = do
  channel <- ExceptT (owned runtime pending)
  let variables = dialVariables (dialTimeoutSeconds (ownerConfig runtime)) request
  ExceptT (setVariables (ownerAMI runtime) channel variables)
  ExceptT (stateMVar pending markDialing)
  lift (pauseMedia (ownerMedia runtime))
  ExceptT (redirectOwner runtime pending channel)
  ExceptT (awaitDial runtime pending request)

awaitDial :: OwnerRuntime -> MVar (Maybe CallState) -> DialRequest -> IO (Result Value)
awaitDial runtime pending request = do
  events <- atomically (dupTChan (ownerEvents runtime))
  let micros = secondsToMicros (dialTimeoutSeconds (ownerConfig runtime) + nativeDialGraceSeconds (telephonyRules (ownerConfig runtime)))
  result <- timeout micros (waitResult runtime pending events (dialRequestId request))
  case result of
    Nothing -> recoverOwner runtime pending >> pure (Right (resultValue "failed"))
    Just value -> completeDial runtime pending value

waitResult :: OwnerRuntime -> MVar (Maybe CallState) -> TChan () -> Text -> IO Value
waitResult runtime pending events identifier = do
  state <- currentState runtime pending
  case M.lookup identifier (callResults state) of
    Just value -> pure value
    Nothing | callPhase state == Ended -> pure (resultValue "cancelled")
    Nothing -> atomically (readTChan events) >> waitResult runtime pending events identifier

completeDial :: OwnerRuntime -> MVar (Maybe CallState) -> Value -> IO (Result Value)
completeDial runtime pending result = do
  state <- currentState runtime pending
  let complete | callPhase state `elem` [Connected, Ended] = pure (Right result)
               | otherwise = resumeAfterResult runtime pending result
  complete

recoverOwner :: OwnerRuntime -> MVar (Maybe CallState) -> IO ()
recoverOwner runtime pending = do
  state <- currentState runtime pending
  let ready = callPhase state `elem` [Connected, Ended, Announcing] || isNothing (callRequest state)
  unless ready (recoverPaused runtime pending)

recoverPaused :: OwnerRuntime -> MVar (Maybe CallState) -> IO ()
recoverPaused runtime pending = do
  result <- timeout (nativeRecoveryMicros (telephonyRules (ownerConfig runtime))) recovery
  unless (result == Just (Right ())) (abandonOwner runtime pending)
  where
    recovery :: IO (Result ())
    recovery = runExceptT $ do
      channel <- ExceptT (owned runtime pending)
      state <- lift (currentState runtime pending)
      unless (callPhase state `elem` [Connected, Ended]) (resume channel)
    resume :: Channel -> Run ()
    resume channel = do
      ExceptT (redirect (ownerAMI runtime) channel resumeContext)
      ExceptT (waitResumed (ownerMedia runtime) (nativeRecoveryResumeSeconds (telephonyRules (ownerConfig runtime))))

abandonOwner :: OwnerRuntime -> MVar (Maybe CallState) -> IO ()
abandonOwner runtime pending = do
  ownership <- owned runtime pending
  either (const (pure ())) (\channel -> void (hangup (ownerAMI runtime) channel "16")) ownership
  updateMVar pending (fmap (\state -> state {callPhase = Ended}))
  atomically (writeTChan (ownerEvents runtime) ())

recordOwner :: OwnerRuntime -> IO (Result Archive)
recordOwner runtime = runExceptT $ do
  state <- lift (readMVar (ownerState runtime))
  result <- ExceptT (getVariable (ownerAMI runtime) (callChannel state) "PA_RECORDING_ACTIVE")
  unless (result == "1") (except (Left (failure "call_recording_unavailable")))
  ExceptT (openRecording directory (channelUniqueId (callChannel state)))
  where
    directory :: FilePath
    directory = recordingDirectory (ownerConfig runtime)

waitFinished :: OwnerRuntime -> MVar (Maybe CallState) -> IO (Result ())
waitFinished runtime pending = atomically (dupTChan (ownerEvents runtime)) >>= loop
  where
    loop :: TChan () -> IO (Result ())
    loop events = do
      state <- currentState runtime pending
      let proceed | callControlLost state = verify events
                  | otherwise = await events state
      proceed
    verify :: TChan () -> IO (Result ())
    verify events = do
      result <- owned runtime pending
      either finished (const (loop events)) result
    finished :: Failure -> IO (Result ())
    finished problem
      | failureCode problem == "owner_call_required" = pure (Right ())
      | otherwise = pure (Left problem)
    await :: TChan () -> CallState -> IO (Result ())
    await events state
      | callPhase state == Ended = pure (Right ())
      | otherwise = atomically (readTChan events) >> loop events

shutdownOwner :: OwnerRuntime -> MVar (Maybe CallState) -> IO ()
shutdownOwner runtime pending = do
  current <- owned runtime pending
  case current of
    Right channel -> void (hangup (ownerAMI runtime) channel "16")
    Left _ -> pure ()
  amiClose (ownerAMI runtime)

routeHome :: TelephonyConfig -> NumberValidator -> Socket -> M.Map Text Text -> Run ()
routeHome cfg validate connection headers = do
  number <- except (homeIdentity cfg headers)
  mapM_ (ExceptT . uncurry (agiCommand (telephonyRules cfg) connection)) homeChecks
  canonical <- except (validate number)
  route <- except (selectRoute Right (routeSettings cfg) Owner canonical)
  mapM_ (ExceptT . uncurry (agiCommand (telephonyRules cfg) connection)) (homeCommands route)

storeOutcome :: OwnerRuntime -> MVar (Maybe CallState) -> DialRequest -> Value -> IO (Result Value)
storeOutcome runtime pending request result = do
  state <- currentState runtime pending
  let updated = completedOutcome (dialRequestId request) result state
  saveState runtime pending updated
  pure (Right result)

redirectOwner :: OwnerRuntime -> MVar (Maybe CallState) -> Channel -> IO (Result ())
redirectOwner runtime pending channel = do
  result <- redirect (ownerAMI runtime) channel directCallContext
  when (either ((== "ami_action_rejected") . failureCode) (const False) result) restore
  pure result
  where
    restore :: IO ()
    restore = do
      resumeExisting (ownerMedia runtime)
      state <- currentState runtime pending
      saveState runtime pending state {callPhase = Conversing, callRequest = Nothing}

dialOrRecover :: OwnerRuntime -> MVar (Maybe CallState) -> DialRequest -> IO (Result Value)
dialOrRecover runtime pending request = do
  result <- runExceptT (nativeDial runtime pending request)
  case result of
    Right value -> storeFinal runtime pending request (addDestination request value)
    Left _ -> do
      recoverOwner runtime pending
      state <- currentState runtime pending
      let output = failedDial request state
      storeOutcome runtime pending request output

executeBound :: OwnerRuntime -> MVar (Maybe CallState) -> DirectMode -> Text -> DirectArgs -> Route -> CallState -> Run Value
executeBound runtime pending mode identifier args route state = do
  channel <- ExceptT (bindOwner (amiRules (ownerConfig runtime)) (ownerAMI runtime) (callId state))
  except (verifyHome route channel)
  ExceptT (runDirect runtime pending mode identifier args route)

storeFinal :: OwnerRuntime -> MVar (Maybe CallState) -> DialRequest -> Value -> IO (Result Value)
storeFinal runtime pending request output = do
  state <- currentState runtime pending
  let results = M.insert (dialRequestId request) output (callResults state)
  saveState runtime pending state {callResults = results}
  pure (Right output)

proxyAMI :: MVar AMI -> AMI
proxyAMI active = AMI request close
  where
    request :: Text -> [(Text, Text)] -> Maybe Text -> IO (Result [Message])
    request name fields complete = withMVar active (\ami -> amiAction ami name fields complete)
    close :: IO ()
    close = readMVar active >>= amiClose

reconnectOwner :: TelephonyConfig -> MVar (Maybe CallState) -> TChan () -> TelephonyMedia -> MVar AMI -> IO (Result ())
reconnectOwner cfg state events media active = runExceptT $ do
  next <- ExceptT (connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (observeOwner state events media))
  ExceptT (replaceAMI state active next)

replaceAMI :: MVar (Maybe CallState) -> MVar AMI -> AMI -> IO (Result ())
replaceAMI state active next = do
  previous <- stateMVar active (next,)
  amiClose previous
  updateMVar state (fmap (\current -> current {callControlLost = False}))
  pure (Right ())

resumeAfterResult :: OwnerRuntime -> MVar (Maybe CallState) -> Value -> IO (Result Value)
resumeAfterResult runtime pending result
  | disconnected result = recoverOwner runtime pending >> pure (Right result)
  | otherwise = fmap (fmap (const result)) (waitResumed (ownerMedia runtime) (nativeResultResumeSeconds (telephonyRules (ownerConfig runtime))))
  where
    disconnected :: Value -> Bool
    disconnected (Object fields) = KM.lookup "reason" fields == Just (String "call_control_disconnected")
    disconnected _ = False
