{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.IncomingSession
  ( IncomingServices(..), incomingSession
  ) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Accounts ( AccountConfig(..) )
import Baerbel.Core.Call ( Call(..), CallRules(..), IncomingRules(..), callTelephony, forParty )
import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.Incoming
    ( Decision(LeaveMessage, Forward, Decline),
      evaluateDecision,
      handoffLine,
      callerDisplayName )
import Baerbel.Core.IncomingSession
import Baerbel.Core.CallTranscript (Speaker(Caller), speechFrom)
import Baerbel.Core.JSON ( resultValue )
import Baerbel.Runtime.Port.AMI ( Channel(..) )
import Baerbel.Runtime.Live (LiveConfig, runLiveSession)
import Baerbel.Runtime.Port.Media (Media(..))
import Baerbel.Runtime.Logging ( Report )
import Baerbel.Runtime.ManagedMedia
    ( Registry, ManagedCall(..), withManaged )
import Baerbel.Runtime.Messages ( Messages(..), Context )
import Baerbel.Runtime.Provider ( Execute )
import Baerbel.Runtime.SMS ( Receipt(..), Delivery(..) )
import Baerbel.Core.Wording ( Wording(..) )
import Baerbel.Runtime.Session ( runAnnouncement, playHandoff )
import Baerbel.Core.Telephony (TelephonyConfig, IncomingEnd(..))
import Baerbel.Runtime.Telephony.Handoff (Handoffs, claimHandoff)
import Baerbel.Runtime.Telephony.Incoming (IncomingControl(..), openIncoming)
import Control.Concurrent.Async ( Async, async, race, wait )
import Control.Concurrent.MVar ( newMVar, withMVar )
import Control.Concurrent.STM
    ( atomically,
      newEmptyTMVarIO,
      putTMVar,
      readTMVar,
      tryReadTMVar,
      TMVar )
import Control.Exception ( finally )
import Control.Monad ( void )
import Data.Aeson ( Value, (.=) )
import Data.Maybe ( fromMaybe, isJust, maybeToList )
import Data.Text ( Text )
import Data.Word ( Word64 )
import GHC.Clock ( getMonotonicTimeNSec )
import Network.Socket ( Socket )
import System.Timeout ( timeout )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)

data IncomingServices = IncomingServices
  { lookupIncomingCaller :: Text -> IO (Maybe Text)
  , incomingMessages :: Maybe Messages, observeScreening :: Text -> Value -> IO () }

data IncomingScope = IncomingScope
  { scopeCall :: Call, scopeServices :: IncomingServices
  , scopeIdentifier :: Text, scopeNative :: IncomingControl
  , scopeMedia :: Media, scopeContext :: Maybe Context, scopeAllowsMessages :: Bool, scopeReport :: Report
  -- The owner's own call: the handoff summary is spoken to the owner.
  , scopeOwnerCall :: Call }

data Selected = Selected Decision (Maybe (Async Receipt))

incomingSession :: Call -> IncomingServices -> Report -> Registry -> Handoffs -> Text -> Socket -> IO (Result ())
incomingSession call services output registry handoffs identifier connection = runExceptT $ do
  claimed <- ExceptT (claimHandoff native handoffs identifier)
  let screen = withManaged registry identifier connection (bindSession call services output native handoffs identifier)
  ExceptT (maybe screen (playHandoff call connection (observeScreening services identifier)) claimed)
  where native = callTelephony call

bindSession :: Call -> IncomingServices -> Report -> TelephonyConfig -> Handoffs -> Text -> ManagedCall -> IO (Result ())
bindSession call services output native handoffs identifier managed = runExceptT $ do
  control <- ExceptT (openIncoming native handoffs identifier (pauseManaged managed))
  ExceptT (run control)
  where
    run :: IncomingControl -> IO (Result ())
    run control = boundSession call services output identifier control (managedMedia managed) `finally` closeIncoming control

boundSession :: Call -> IncomingServices -> Report -> Text -> IncomingControl -> Media -> IO (Result ())
boundSession call services output identifier native transport = do
  context <- maybe (pure Nothing) (\service -> beginContext service (eventIdentifier native)) (incomingMessages services)
  let allows = isJust (incomingMessages services) && incomingMessagesEnabled native && messages (callAccount call)
      caller = forParty (maybeToList (incomingCallback native)) call
      scope = IncomingScope caller services identifier native transport context allows output call
  boundedWorkflow scope `finally` finishScope scope

finishScope :: IncomingScope -> IO ()
finishScope scope = withContext scope finishContext

eventIdentifier :: IncomingControl -> Text
eventIdentifier = channelUniqueId . incomingNativeChannel

boundedWorkflow :: IncomingScope -> IO (Result ())
boundedWorkflow scope = do
  let longest = fromIntegral (workflowSeconds (incomingRules (callRules (scopeCall scope))))
      micros = secondsToMicros (min longest (incomingSeconds (scopeNative scope)))
  result <- timeout micros (workflow scope)
  maybe (terminateIncoming (scopeNative scope) ScreeningTimeout) pure result

workflow :: IncomingScope -> IO (Result ())
workflow scope = do
  started <- getMonotonicTimeNSec
  name <- lookupKnown scope
  let messageOnly = channelMessageOnly (incomingNativeChannel (scopeNative scope))
  case (messageOnly && not (scopeAllowsMessages scope), name) of
    (True, _) -> speak scope unavailableMessage [] >> terminateIncoming (scopeNative scope) MessageFailed
    (False, Just known) -> forwardKnown scope known
    (False, Nothing) -> screenUnknown scope started

lookupKnown :: IncomingScope -> IO (Maybe Text)
lookupKnown scope
  | channelMessageOnly (incomingNativeChannel native) = pure Nothing
  | otherwise = maybe (pure Nothing) lookupNumber (incomingCallback native)
  where
    native :: IncomingControl
    native = scopeNative scope
    lookupNumber :: Text -> IO (Maybe Text)
    lookupNumber number = fmap (joinName . fromMaybe Nothing) (timeout micros (lookupIncomingCaller (scopeServices scope) number))
    micros = lookupMicros (incomingRules (callRules (scopeCall scope)))
    joinName :: Maybe Text -> Maybe Text
    joinName candidate = candidate >>= callerDisplayName False

forwardKnown :: IncomingScope -> Text -> IO (Result ())
forwardKnown scope name = do
  let short = fromMaybe name (callerDisplayName True name)
  observeKnown scope short
  scopeReport scope "incoming_classified" ["call_id" .= scopeIdentifier scope, "caller_class" .= ("known" :: Text)]
  speak scope knownGreeting [("{name}", short)]
  forwardWithFacts scope name "" True

observeKnown :: IncomingScope -> Text -> IO ()
observeKnown scope name = withContext scope (\service context -> knownContext service context name)

screenUnknown :: IncomingScope -> Word64 -> IO (Result ())
screenUnknown scope started = do
  now <- getMonotonicTimeNSec
  let callerClass | channelMessageOnly (incomingNativeChannel (scopeNative scope)) = "message"
                  | otherwise = "unknown"
  scopeReport scope "incoming_classified" ["call_id" .= scopeIdentifier scope, "caller_class" .= (callerClass :: Text)]
  let elapsed = fromIntegral (now - started) / 1000
  case screenBudget (scopeCall scope) (scopeAllowsMessages scope) (incomingSeconds (scopeNative scope)) elapsed of
    micros | micros <= 0 -> terminateIncoming (scopeNative scope) ScreeningTimeout
    micros -> decideUnknown scope micros

decideUnknown :: IncomingScope -> Int -> IO (Result ())
decideUnknown scope micros = runExceptT $ do
  selected <- ExceptT (selectDecision scope micros (restrictedSettings (scopeCall scope) (scopeAllowsMessages scope) messageOnly))
  ExceptT (completeDecision scope selected)
  where
    messageOnly :: Bool
    messageOnly = channelMessageOnly (incomingNativeChannel (scopeNative scope))

selectDecision :: IncomingScope -> Int -> LiveConfig -> IO (Result Selected)
selectDecision scope micros cfg = do
  selected <- newEmptyTMVarIO
  lock <- newMVar ()
  let execute :: Execute
      execute name arguments _ = withMVar lock (const (submitDecision scope selected name arguments))
      transport = (scopeMedia scope) {observeEvent = observeIncoming scope}
      live = runLiveSession cfg execute transport
      decision = atomically (readTMVar selected)
  result <- timeout micros (race live decision)
  pure (selectedResult result)

selectedResult :: Maybe (Either (Result ()) Selected) -> Result Selected
selectedResult Nothing = Right (Selected (Decline "timeout" "" "") Nothing)
selectedResult (Just (Right decision)) = Right decision
selectedResult (Just (Left (Left problem))) = Left problem
selectedResult (Just (Left (Right ()))) = Left (failure "incoming_screening_ended_without_decision")

submitDecision :: IncomingScope -> TMVar Selected -> Text -> Value -> IO (Result Value)
submitDecision scope selected name arguments = runExceptT $ do
  previous <- lift (atomically (tryReadTMVar selected))
  let prior = fmap (\(Selected decision _) -> decision) previous
      messageOnly = channelMessageOnly (incomingNativeChannel (scopeNative scope))
  decision <- except (evaluateDecision (scopeAllowsMessages scope) messageOnly prior name arguments)
  delivery <- lift (startDelivery scope decision)
  lift (observeDecision scope decision)
  lift (atomically (putTMVar selected (Selected decision delivery)))
  pure (resultValue "decision_received")

startDelivery :: IncomingScope -> Decision -> IO (Maybe (Async Receipt))
startDelivery scope (LeaveMessage name body) = case incomingMessages (scopeServices scope) of
  Nothing -> pure Nothing
  Just service -> Just <$> async (deliverMessage service identifier (scopeIdentifier scope) name body callback)
  where
    identifier :: Text
    identifier = eventIdentifier (scopeNative scope)
    callback :: Maybe Text
    callback = incomingCallback (scopeNative scope)
startDelivery _ _ = pure Nothing

observeDecision :: IncomingScope -> Decision -> IO ()
observeDecision scope decision = withContext scope (\service context -> decideContext service context decision)

observeIncoming :: IncomingScope -> Value -> IO ()
observeIncoming scope event = do
  observeScreening (scopeServices scope) (scopeIdentifier scope) event
  let append delta = withContext scope (\service context -> observeContext service context delta)
  maybe (pure ()) append (speechFrom Caller event)

withContext :: IncomingScope -> (Messages -> Context -> IO ()) -> IO ()
withContext scope action = case (incomingMessages (scopeServices scope), scopeContext scope) of
  (Just service, Just context) -> action service context
  _ -> pure ()

completeDecision :: IncomingScope -> Selected -> IO (Result ())
completeDecision scope (Selected decision delivery) = do
  observeDecision scope decision
  let (selected, reason) = decisionLabels decision
  scopeReport scope "incoming_decision" ["call_id" .= scopeIdentifier scope, "decision" .= selected, "reason" .= reason]
  complete decision
  where
    complete :: Decision -> IO (Result ())
    complete (Forward _ name summary) = speak scope forwardAnnouncement [] >> forwardWithFacts scope name summary False
    complete (Decline reason _ _) = do
      speak scope declineAnnouncement []
      let outcome | reason == "timeout" = ScreeningTimeout
                  | otherwise = Declined
      terminateIncoming (scopeNative scope) outcome
    complete (LeaveMessage _ _) = finishMessage scope delivery

finishMessage :: IncomingScope -> Maybe (Async Receipt) -> IO (Result ())
finishMessage scope delivery = do
  result <- awaitMessage (scopeCall scope) delivery
  let status = maybe Uncertain receiptStatus result
      (closing, reason) = messageCompletion status
  scopeReport scope "incoming_message_result" ["call_id" .= scopeIdentifier scope, "status" .= status]
  speak scope closing []
  terminateIncoming (scopeNative scope) reason

awaitMessage :: Call -> Maybe (Async Receipt) -> IO (Maybe Receipt)
awaitMessage _ Nothing = pure (Just (Receipt Failed Nothing Nothing))
awaitMessage call (Just task) = timeout (messageWaitMicros (incomingRules (callRules call))) (wait task)

forwardWithFacts :: IncomingScope -> Text -> Text -> Bool -> IO (Result ())
forwardWithFacts scope name summary known =
  forwardIncoming (scopeNative scope) (handoffLine (handoff (callWording (scopeOwnerCall scope))) name summary known)

speak :: IncomingScope -> (Wording Text -> Text) -> [(Text, Text)] -> IO ()
speak scope line replacements = void (timeout duration (runAnnouncement cfg transport completion quiet))
  where
    transport = (scopeMedia scope) {observeEvent = observeScreening (scopeServices scope) (scopeIdentifier scope)}
    (cfg, completion, quiet, duration) = announcement (scopeCall scope) line replacements
