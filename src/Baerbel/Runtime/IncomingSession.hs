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
import Baerbel.Runtime.Session ( runAnnouncement, withHandoff )
import Baerbel.Core.Telephony (TelephonyConfig, IncomingEnd(..))
import Baerbel.Runtime.Telephony.Handoff (Handoffs)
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
import Baerbel.Runtime.Effects (withResult)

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
incomingSession call services output registry handoffs identifier connection =
  withHandoff call handoffs identifier connection (observeScreening services identifier) screen
  where
    screen = withManaged registry identifier connection (bindSession call services output (callTelephony call) handoffs identifier)

bindSession :: Call -> IncomingServices -> Report -> TelephonyConfig -> Handoffs -> Text -> ManagedCall -> IO (Result ())
bindSession call services output native handoffs identifier managed = withResult open closeIncoming run
  where
    open = openIncoming native handoffs identifier (pauseManaged managed)
    run control = boundSession call services output identifier control (managedMedia managed)

boundSession :: Call -> IncomingServices -> Report -> Text -> IncomingControl -> Media -> IO (Result ())
boundSession call services output identifier native transport = context >>= run . scope
  where
    context = maybe (pure Nothing) (`beginContext` eventIdentifier native) (incomingMessages services)
    allows = isJust (incomingMessages services) && incomingMessagesEnabled native && messages (callAccount call)
    caller = forParty Nothing (maybeToList (incomingCallback native)) call
    scope active = IncomingScope caller services identifier native transport active allows output call
    run current = boundedWorkflow current `finally` finishScope current

finishScope :: IncomingScope -> IO ()
finishScope scope = withContext scope finishContext

eventIdentifier :: IncomingControl -> Text
eventIdentifier = channelUniqueId . incomingNativeChannel

boundedWorkflow :: IncomingScope -> IO (Result ())
boundedWorkflow scope = timeout micros (workflow scope) >>= maybe expire pure
  where
    longest = fromIntegral (workflowSeconds (incomingRules (callRules (scopeCall scope))))
    micros = secondsToMicros (min longest (incomingSeconds (scopeNative scope)))
    expire = terminateIncoming (scopeNative scope) ScreeningTimeout

workflow :: IncomingScope -> IO (Result ())
workflow scope
  | messageOnly scope && not (scopeAllowsMessages scope) =
      speak scope unavailableMessage [] *> terminateIncoming (scopeNative scope) MessageFailed
  | otherwise = ((,) <$> getMonotonicTimeNSec <*> lookupKnown scope) >>= route
  where
    route (_, Just name) = forwardKnown scope name
    route (started, Nothing) = screenUnknown scope started

messageOnly :: IncomingScope -> Bool
messageOnly = channelMessageOnly . incomingNativeChannel . scopeNative

lookupKnown :: IncomingScope -> IO (Maybe Text)
lookupKnown scope
  | messageOnly scope = pure Nothing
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
forwardKnown scope name = observeKnown scope short *> classify scope "known"
  *> speak scope knownGreeting [("{name}", short)] *> forwardWithFacts scope name "" True
  where short = fromMaybe name (callerDisplayName True name)

classify :: IncomingScope -> Text -> IO ()
classify scope category = scopeReport scope "incoming_classified" fields
  where fields = ["call_id" .= scopeIdentifier scope, "caller_class" .= category]

observeKnown :: IncomingScope -> Text -> IO ()
observeKnown scope name = withContext scope (\service context -> knownContext service context name)

screenUnknown :: IncomingScope -> Word64 -> IO (Result ())
screenUnknown scope started = (getMonotonicTimeNSec <* classify scope category) >>= screen . budget
  where
    category | messageOnly scope = "message"
             | otherwise = "unknown"
    budget now = screenBudget (scopeCall scope) (scopeAllowsMessages scope) (incomingSeconds (scopeNative scope)) elapsed
      where elapsed = fromIntegral (now - started) / 1000
    screen micros
      | micros <= 0 = terminateIncoming (scopeNative scope) ScreeningTimeout
      | otherwise = selectDecision scope micros cfg >>= either (pure . Left) (completeDecision scope)
    cfg = restrictedSettings (scopeCall scope) (scopeAllowsMessages scope) (messageOnly scope)

selectDecision :: IncomingScope -> Int -> LiveConfig -> IO (Result Selected)
selectDecision scope micros cfg = ((,) <$> newEmptyTMVarIO <*> newMVar ()) >>= run
  where
    transport = (scopeMedia scope) {observeEvent = observeIncoming scope}
    run (selected, lock) = selectedResult <$> timeout micros (race live decision)
      where
        execute :: Execute
        execute name arguments _ = withMVar lock (const (submitDecision scope selected name arguments))
        live = runLiveSession cfg execute transport
        decision = atomically (readTMVar selected)

selectedResult :: Maybe (Either (Result ()) Selected) -> Result Selected
selectedResult Nothing = Right (Selected (Decline "timeout" "" "") Nothing)
selectedResult (Just (Right decision)) = Right decision
selectedResult (Just (Left (Left problem))) = Left problem
selectedResult (Just (Left (Right ()))) = Left (failure "incoming_screening_ended_without_decision")

submitDecision :: IncomingScope -> TMVar Selected -> Text -> Value -> IO (Result Value)
submitDecision scope selected name arguments = atomically (tryReadTMVar selected) >>= either (pure . Left) start . decide
  where
    decide previous = evaluateDecision (scopeAllowsMessages scope) (messageOnly scope) (choice <$> previous) name arguments
    choice (Selected decision _) = decision
    start decision = (startDelivery scope decision <* observeDecision scope decision) >>= commit . Selected decision
    commit result = Right (resultValue "decision_received") <$ atomically (putTMVar selected result)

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
observeIncoming scope event = observeScreening (scopeServices scope) (scopeIdentifier scope) event *> mapM_ append (speechFrom Caller event)
  where append delta = withContext scope (\service context -> observeContext service context delta)

withContext :: IncomingScope -> (Messages -> Context -> IO ()) -> IO ()
withContext scope action = case (incomingMessages (scopeServices scope), scopeContext scope) of
  (Just service, Just context) -> action service context
  _ -> pure ()

completeDecision :: IncomingScope -> Selected -> IO (Result ())
completeDecision scope (Selected decision delivery) = observeDecision scope decision *> report *> complete decision
  where
    (selected, label) = decisionLabels decision
    fields = ["call_id" .= scopeIdentifier scope, "decision" .= selected, "reason" .= label]
    report = scopeReport scope "incoming_decision" fields
    complete (Forward _ name summary) = speak scope forwardAnnouncement [] *> forwardWithFacts scope name summary False
    complete (Decline reason _ _) = speak scope declineAnnouncement [] *> terminateIncoming (scopeNative scope) outcome
      where outcome | reason == "timeout" = ScreeningTimeout
                    | otherwise = Declined
    complete (LeaveMessage _ _) = finishMessage scope delivery

finishMessage :: IncomingScope -> Maybe (Async Receipt) -> IO (Result ())
finishMessage scope delivery = awaitMessage (scopeCall scope) delivery >>= complete . maybe Uncertain receiptStatus
  where
    complete status = report *> speak scope closing [] *> terminateIncoming (scopeNative scope) reason
      where
        (closing, reason) = messageCompletion status
        report = scopeReport scope "incoming_message_result" ["call_id" .= scopeIdentifier scope, "status" .= status]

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
