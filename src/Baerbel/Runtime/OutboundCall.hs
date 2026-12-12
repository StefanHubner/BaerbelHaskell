module Baerbel.Runtime.OutboundCall
  ( OutboundCalls, PlaceCall, newOutboundCalls, claimOutbound, placeOutboundCall
  , originateFields, callOutcome ) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Call (Call(..), CallRules(..), OutboundRules(..), audioSeconds, callTelephony)
import Baerbel.Core.Error (failure, Failure(..), Result)
import Baerbel.Core.CallTranscript (addDelta, answeredStatus, noTurns, renderTurns)
import Baerbel.Core.Session (CallPurpose, announcementConfig, outboundConversation)
import Baerbel.Core.Telephony (CallReport(..), TelephonyConfig(..))
import Baerbel.Runtime.Port.AMI (AMI(..), AMIRules(..), Message, connectAMI, field)
import Baerbel.Runtime.Concurrent (stateMVar, updateMVar)
import Baerbel.Runtime.Effects (withResult, within)
import Baerbel.Runtime.EndCall
import Baerbel.Runtime.Live (LiveConfig, runLiveSession)
import Baerbel.Runtime.Port.Media (LiveControls(..), Media(..))
import Baerbel.Runtime.Random (randomUUID)
import Baerbel.Runtime.Trace (Reports(reportEvent), CallRole(TaskCall), callKind, observeCall)
import Baerbel.Runtime.Usage (meterReport, meteredCall)
import Baerbel.Runtime.Server (CallHandler, socketMedia)
import Baerbel.Runtime.Store.Accounts (outboundOwnerName)
import Baerbel.Runtime.Store.Database (AccountStore(..))
import Control.Concurrent (MVar, newMVar)
import Control.Concurrent.STM (atomically, modifyTVar', newEmptyTMVarIO, newTVarIO, putTMVar, readTVarIO, takeTMVar, writeTVar)
import Control.Exception (bracket_)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import Data.Aeson (Value, (.=))
import Data.Maybe (fromMaybe)
import System.Timeout (timeout)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Network.Socket (Socket)

-- The caller supplies the account's call (voice, language, name) and whether
-- this is an errand for the owner or a report call to the owner.
type PlaceCall = Call -> CallPurpose -> AccountStore -> Text -> Text -> IO (Result CallReport)

newtype OutboundCalls = OutboundCalls (MVar (Map.Map Text (Socket -> IO (Result ()))))

newOutboundCalls :: IO OutboundCalls
newOutboundCalls = OutboundCalls <$> newMVar Map.empty

claimOutbound :: OutboundCalls -> Text -> IO (Maybe CallHandler)
claimOutbound (OutboundCalls pending) ident = stateMVar pending remove
  where
    remove calls = (Map.delete ident calls, fmap const (Map.lookup ident calls))

-- Answered calls come back to the owner socket (host:port).
placeOutboundCall :: Reports -> OutboundCalls -> Text -> PlaceCall
placeOutboundCall reports (OutboundCalls pending) socket call purpose store number brief =
  runExceptT (ExceptT (outboundOwnerName store) >>= ExceptT . prepare)
  where
    report = reportEvent reports
    prepare name = ((,) <$> randomUUID <*> newEmptyTMVarIO) >>= run name
    says = logWording (callRules call)
    kind = callKind TaskCall
    metered = meterReport says store kind report
    run name (ident, ended) = bracket_ start forget (started *> launch >>= finished ident)
      where
        (cfg, ending) = outboundConversation call purpose name brief
        observe = observeCall TaskCall reports metered (accountStoreId store) ident
        accept _ client = conversation call cfg ending observe client >>= deliver
        deliver outcome = Right () <$ atomically (putTMVar ended outcome)
        serve = meteredCall says store kind report accept ident
        start = updateMVar pending (Map.insert ident serve)
        forget = updateMVar pending (Map.delete ident)
        started = report "outbound_call_started" ["call_id" .= ident]
        launch = originate timing (callTelephony call) (accountStoreId store) socket ident number >>= traverse (completed ended)
    finished ident result = result <$ report "outbound_call_finished" fields
      where
        fields = ["call_id" .= ident, "status" .= status, "has_transcript" .= hasTranscript]
        status = either failureCode callStatus result
        hasTranscript = either (const False) (not . T.null . callTranscript) result
    completed ended "answered" = fromMaybe missing <$> timeout micros (atomically (takeTMVar ended))
      where
        missing = CallReport "audio_unavailable" ""
        micros = secondsToMicros (audioSeconds timing)
    completed _ status = pure (CallReport status "")

    timing = outboundRules (callRules call)

originate :: OutboundRules -> TelephonyConfig -> Text -> Text -> Text -> Text -> IO (Result Text)
originate timing cfg account socket ident number = withResult connect amiClose initiate
  where
    rules = (amiRules cfg) {amiActionMicros = secondsToMicros (originateSeconds timing)}
    connect = connectAMI rules (amiUsername cfg) (amiPassword cfg) (const (pure ()))
    fields = originateFields (ringSeconds timing) account socket ident number
    initiate client = outcome <$> amiAction client "Originate" fields (Just "OriginateResponse")
    outcome (Left err) | failureCode err /= "ami_action_rejected" = Left err {failureUncertain = True}
    outcome result = result >>= callOutcome

-- Asterisk takes the ring time in milliseconds.
originateFields :: Int -> Text -> Text -> Text -> Text -> [(Text, Text)]
originateFields ring account socket ident number =
  [("Channel", "Local/s@phone-assistant-mail-dial/n"), ("Application", "AudioSocket"), ("Data", address)
  , ("Timeout", T.pack (show (ring * 1000))), ("Async", "true"), ("Variable", destination), ("Variable", attempt)
  , ("Variable", "__PA_ACCOUNT=" <> account)]
  where
    address = ident <> "," <> socket
    destination = "__PA_DIRECT_NUMBER=" <> number
    attempt = "__PA_DIRECT_ATTEMPT=" <> ident

callOutcome :: [Message] -> Result Text
callOutcome [event]
  | field "Response" event == "Success" = Right "answered"
  | field "Reason" event == "5" = Right "busy"
  | field "Reason" event == "3" = Right "no_answer"
  | field "Response" event == "Failure" = Right "not_connected"
callOutcome _ = Left (Failure "outbound_result_unknown" True)

conversation :: Call -> LiveConfig -> EndConfig -> (Value -> IO ()) -> Socket -> IO CallReport
conversation call cfg ending report client = ((,) <$> newTVarIO noTurns <*> newTVarIO Nothing) >>= run
  where
    rules = callRules call
    duration = secondsToMicros (conversationSeconds (outboundRules rules))
    run (transcript, controls) = summarize <$> bounded <*> readTVarIO transcript
      where
        observe event = atomically (modifyTVar' transcript (addDelta event)) *> report event
        media = (socketMedia (socketRules rules) client observe) {installControls = atomically . writeTVar controls . Just}
        execute "end_call" args request = requestEndCall (readTVarIO controls) args (end media request)
        execute _ _ _ = pure (Left (failure "tool_unavailable"))
        bounded = within (failure "outbound_conversation_timeout") duration (runLiveSession cfg execute media)
    end media request current = executeEndCall ending snapshot effects
      where
        snapshot = EndContext True False False False <$> hasPendingTools current request
        effects = EndEffects farewell (finishCall media) (stopSession current)
        farewell line completion = playAnnouncement current (announcementConfig call line) completion (ownerQuietMicros rules) False
    summarize result spoken = CallReport (answeredStatus status spoken) (renderTurns 12000 spoken)
      where status = either (Left . failureCode) Right result
