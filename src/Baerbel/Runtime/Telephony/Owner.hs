{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
module Baerbel.Runtime.Telephony.Owner
  ( TelephonyMedia(..), OwnerControl(..), openOwner, routeHome ) where

import Baerbel.Core.AMI (callEvent)
import Baerbel.Core.Asterisk (directCallContext, resumeContext)
import Baerbel.Runtime.Port.AGI (agiCommand)
import Baerbel.Runtime.Port.AMI (AMI(..), AMIRules, Channel, checkVariable, connectAMI, hangup, Message, ownerChannel, redirect, setVariables)
import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.CallState (CallState(callChannel, callResults, callId, callControlLost, callPhase, callRequest), DialRequest(dialRequestId, DialRequest, dialRoute, dialLabel), Phase(Conversing, Announcing, Connected, Ended), initialCall, proposeRoute, requestDial, nativeEvent)
import Baerbel.Core.Error ( Failure(..), Result )
import Baerbel.Core.JSON ( resultValue )
import Baerbel.Core.Routing (NumberValidator, Route, Permission(Owner), selectRoute)
import Baerbel.Core.Telephony
import Baerbel.Runtime.Concurrent ( stateMVar, updateMVar )
import Baerbel.Runtime.Effects (Run)
import Control.Concurrent (MVar, newEmptyMVar, newMVar, putMVar, tryReadMVar, readMVar, withMVar)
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
import Data.Maybe ( isNothing )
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
  { executeDirect :: Text -> Value -> Text -> IO (Result Value), closeOwner :: IO ()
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
openOwner cfg validate media identifier = newEmptyMVar >>= connect
  where
    connect callback = runExceptT $ ExceptT (connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (dispatch callback))
      >>= ExceptT . bind callback
    dispatch callback message = tryReadMVar callback >>= mapM_ ($ message)
    bind callback ami = bindOwner (amiRules cfg) ami identifier >>= either (failed ami) (createOwner cfg validate media identifier callback ami)
    failed ami problem = Left problem <$ amiClose ami

createOwner :: TelephonyConfig -> NumberValidator -> TelephonyMedia -> Text -> MVar (Message -> IO ()) -> AMI -> Channel -> IO (Result OwnerControl)
createOwner cfg validate media identifier callback ami channel = resources >>= assemble
  where
    resources = (,,,) <$> newMVar (initialCall identifier Owner channel) <*> newBroadcastTChanIO <*> newMVar () <*> newMVar ami
    assemble (state, events, lock, active) = Right control <$ putMVar callback observe
      where
        observe = observeOwner state events media
        runtime = OwnerRuntime (proxyAMI active) state events lock cfg media (reconnectOwner cfg state observe active)
        phase value = (== value) . callPhase <$> readMVar state
        destination = fmap dialRoute . callRequest <$> readMVar state
        control = OwnerControl (executeOwner runtime validate) (shutdownOwner runtime) (waitFinished runtime) (phase Ended) (phase Connected) destination

-- The AMI listener takes the state lock only for the transition. It can publish
-- hangup and keypad events while the serialized command waits for a reply.
observeOwner :: MVar CallState -> TChan () -> TelephonyMedia -> Message -> IO ()
observeOwner state events media message = stateMVar state apply >>= mapM_ (keypadDigit media)
  >> atomically (writeTChan events ())
  where
    apply previous = (next, sendDigit message next)
      where (next, _) = nativeEvent (callEvent message) previous

executeOwner :: OwnerRuntime -> NumberValidator -> Text -> Value -> Text -> IO (Result Value)
executeOwner runtime validate name args requestId = withMVar (ownerLock runtime) (const execute)
  where
    cfg = ownerConfig runtime
    execute = runExceptT (except (parseDirect (telephonyRules cfg) name args) >>= choose)
    choose (mode, parsed) = except (selectRoute validate (routeSettings cfg) Owner (argumentNumber parsed)) >>= check mode parsed
    check mode parsed route = lift (readMVar (ownerState runtime)) >>= dispatch mode parsed route
    dispatch mode parsed route state = maybe run except (cachedCommand (directEnabled cfg) requestId state)
      where
        run = ExceptT (bindOwner (amiRules cfg) (ownerAMI runtime) (callId state)) >>= except . verifyHome route
          >> ExceptT (runDirect runtime mode requestId parsed route)

runDirect :: OwnerRuntime -> DirectMode -> Text -> DirectArgs -> Route -> IO (Result Value)
runDirect runtime InspectRoute _ args route = ((,) <$> randomHex 16 <*> Effects.monotonicSeconds) >>= inspect
  where
    inspect (token, now) = Right <$> stateMVar (ownerState runtime) (proposeRoute phrases now token route (argumentLabel args))
    phrases = routePhrases (ownerConfig runtime)
runDirect runtime DialNumber requestId args route = request >>= executeDial runtime
  where
    request = build <$> randomHex 16 <*> randomUUID <*> Effects.monotonicSeconds
    build token attempt = DialRequest requestId attempt (argumentToken args) route (argumentLabel args) (argumentConfirmed args) token

executeDial :: OwnerRuntime -> DialRequest -> IO (Result Value)
executeDial runtime request = stateMVar (ownerState runtime) decide >>= either (pure . Left) finish
  where
    cfg = ownerConfig runtime
    decide state = case requestDial (routePhrases cfg) (directEnabled cfg) request state of
      Left problem -> (state, Left problem)
      Right (updated, _, cached) -> (updated, Right cached)
    finish = maybe (announceDial runtime request) (pure . Right)

announceDial :: OwnerRuntime -> DialRequest -> IO (Result Value)
announceDial runtime request = announceRoute (ownerMedia runtime) (dialRoute request) (dialLabel request) >>= proceed
  where
    proceed (Left _) = storeOutcome runtime request (object ["status" .= ("error" :: Text), "result" .= ("rejected" :: Text), "error" .= ("route_announcement_failed_no_call" :: Text)])
    proceed (Right False) = storeOutcome runtime request (object ["status" .= ("ok" :: Text), "result" .= ("cancelled" :: Text), "reason" .= ("owner_interrupted_before_dial" :: Text)])
    proceed (Right True) = dialOrRecover runtime request `onException` recoverOwner runtime

owned :: OwnerRuntime -> IO (Result Channel)
owned runtime = readMVar (ownerState runtime) >>= runExceptT . verify
  where
    verify state = when (callControlLost state) (ExceptT (ownerReconnect runtime))
      *> (channel <$ mapM_ (checkVariable (ownerAMI runtime) channel) variables)
      where
        channel = callChannel state
        variables = [("PA_CALL_ID", callId state), ("PA_OWNER_AUTHORIZED", "1"), ("PA_PERMISSION", "owner")]

nativeDial :: OwnerRuntime -> DialRequest -> Run Value
nativeDial runtime request = ExceptT (owned runtime) >>= submit
  where
    variables = dialVariables (dialTimeoutSeconds (ownerConfig runtime)) request
    submit channel = ExceptT (setVariables (ownerAMI runtime) channel variables)
      *> ExceptT (stateMVar (ownerState runtime) markDialing) *> lift (pauseMedia (ownerMedia runtime))
      *> ExceptT (redirectOwner runtime channel) *> ExceptT (awaitDial runtime request)

awaitDial :: OwnerRuntime -> DialRequest -> IO (Result Value)
awaitDial runtime request = atomically (dupTChan (ownerEvents runtime)) >>= await
  where
    cfg = ownerConfig runtime
    micros = secondsToMicros (dialTimeoutSeconds cfg + nativeDialGraceSeconds (telephonyRules cfg))
    await events = timeout micros (waitResult runtime events (dialRequestId request)) >>= maybe expired (completeDial runtime)
    expired = Right (resultValue "failed") <$ recoverOwner runtime

waitResult :: OwnerRuntime -> TChan () -> Text -> IO Value
waitResult runtime events identifier = readMVar (ownerState runtime) >>= check
  where
    check state
      | Just result <- M.lookup identifier (callResults state) = pure result
      | callPhase state == Ended = pure (resultValue "cancelled")
      | otherwise = atomically (readTChan events) *> waitResult runtime events identifier

completeDial :: OwnerRuntime -> Value -> IO (Result Value)
completeDial runtime result = readMVar (ownerState runtime) >>= complete
  where
    complete state
      | callPhase state `elem` [Connected, Ended] = pure (Right result)
      | otherwise = resumeAfterResult runtime result

recoverOwner :: OwnerRuntime -> IO ()
recoverOwner runtime = readMVar (ownerState runtime) >>= recover
  where
    recover state = unless ready (recoverPaused runtime)
      where ready = callPhase state `elem` [Connected, Ended, Announcing] || isNothing (callRequest state)

recoverPaused :: OwnerRuntime -> IO ()
recoverPaused runtime = timeout (nativeRecoveryMicros rules) recovery >>= abandon
  where
    rules = telephonyRules (ownerConfig runtime)
    abandon result = unless (result == Just (Right ())) (abandonOwner runtime)
    recovery = runExceptT (ExceptT (owned runtime) >>= resumeIfNeeded)
    resumeIfNeeded channel = lift (readMVar (ownerState runtime)) >>= \state ->
      unless (callPhase state `elem` [Connected, Ended]) (resume channel)
    resume channel = ExceptT (redirect (ownerAMI runtime) channel resumeContext)
      *> ExceptT (waitResumed (ownerMedia runtime) (nativeRecoveryResumeSeconds rules))

abandonOwner :: OwnerRuntime -> IO ()
abandonOwner runtime = hangupOwner runtime *> updateMVar (ownerState runtime) (\state -> state {callPhase = Ended})
  *> atomically (writeTChan (ownerEvents runtime) ())

waitFinished :: OwnerRuntime -> IO (Result ())
waitFinished runtime = atomically (dupTChan (ownerEvents runtime)) >>= loop
  where
    loop events = readMVar (ownerState runtime) >>= await events
    await events state
      | callControlLost state = owned runtime >>= either finished (const (loop events))
      | callPhase state == Ended = pure (Right ())
      | otherwise = atomically (readTChan events) *> loop events
    finished problem
      | failureCode problem == "owner_call_required" = pure (Right ())
      | otherwise = pure (Left problem)

hangupOwner :: OwnerRuntime -> IO ()
hangupOwner runtime = owned runtime >>= mapM_ (\channel -> void (hangup (ownerAMI runtime) channel "16"))

shutdownOwner :: OwnerRuntime -> IO ()
shutdownOwner runtime = hangupOwner runtime *> amiClose (ownerAMI runtime)

routeHome :: TelephonyConfig -> NumberValidator -> Socket -> M.Map Text Text -> Run ()
routeHome cfg validate connection headers = except (homeIdentity cfg headers) >>= route
  where
    send = mapM_ (ExceptT . uncurry (agiCommand (telephonyRules cfg) connection))
    route number = send homeChecks *> except (validate number >>= selectRoute Right (routeSettings cfg) Owner)
      >>= send . homeCommands

storeOutcome :: OwnerRuntime -> DialRequest -> Value -> IO (Result Value)
storeOutcome runtime request result = Right result <$ updateMVar (ownerState runtime) (completedOutcome (dialRequestId request) result)

redirectOwner :: OwnerRuntime -> Channel -> IO (Result ())
redirectOwner runtime channel = redirect (ownerAMI runtime) channel directCallContext >>= handle
  where
    handle result@(Left problem) | failureCode problem == "ami_action_rejected" =
      result <$ (resumeExisting (ownerMedia runtime) *> updateMVar (ownerState runtime) restore)
    handle result = pure result
    restore state
      | callPhase state `elem` [Ended, Connected] = state
      | otherwise = state {callPhase = Conversing, callRequest = Nothing}

dialOrRecover :: OwnerRuntime -> DialRequest -> IO (Result Value)
dialOrRecover runtime request = runExceptT (nativeDial runtime request) >>= either (const recover) store
  where
    recover = recoverOwner runtime *> stateMVar (ownerState runtime) finish
    finish state = (completedOutcome ident result state, Right result)
      where result = failedDial request state
    store value = Right output <$ updateMVar (ownerState runtime) remember
      where
        output = addDestination request value
        remember state = state {callResults = M.insert ident output (callResults state)}
    ident = dialRequestId request

proxyAMI :: MVar AMI -> AMI
proxyAMI active = AMI request close
  where
    request :: Text -> [(Text, Text)] -> Maybe Text -> IO (Result [Message])
    request name fields complete = withMVar active (\ami -> amiAction ami name fields complete)
    close :: IO ()
    close = readMVar active >>= amiClose

reconnectOwner :: TelephonyConfig -> MVar CallState -> (Message -> IO ()) -> MVar AMI -> IO (Result ())
reconnectOwner cfg state observe active = runExceptT (ExceptT connect >>= lift . replaceAMI state active)
  where connect = connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) observe

replaceAMI :: MVar CallState -> MVar AMI -> AMI -> IO ()
replaceAMI state active next = (stateMVar active (next,) >>= amiClose)
  *> updateMVar state (\current -> current {callControlLost = False})

resumeAfterResult :: OwnerRuntime -> Value -> IO (Result Value)
resumeAfterResult runtime result
  | disconnected result = Right result <$ recoverOwner runtime
  | otherwise = fmap (fmap (const result)) (waitResumed (ownerMedia runtime) (nativeResultResumeSeconds (telephonyRules (ownerConfig runtime))))
  where
    disconnected :: Value -> Bool
    disconnected (Object fields) = KM.lookup "reason" fields == Just (String "call_control_disconnected")
    disconnected _ = False
