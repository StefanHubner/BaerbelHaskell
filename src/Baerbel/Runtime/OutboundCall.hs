module Baerbel.Runtime.OutboundCall
  ( OutboundCalls, PlaceCall, newOutboundCalls, claimOutbound, placeOutboundCall
  , originateFields, callOutcome ) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Call (Call(..), CallRules(..), OutboundRules(..), callTelephony)
import Baerbel.Core.Error (failure, Failure(..), orFailure, Result)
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
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson (Value, (.=))
import Data.Either (fromRight)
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
    prepare name = do
      let (cfg, ending) = outboundConversation call purpose name brief
      ident <- randomUUID
      ended <- newEmptyTMVarIO
      let says = logWording (callRules call)
          kind = callKind TaskCall
          metered = meterReport says store kind report
          observe = observeCall TaskCall reports metered (accountStoreId store) ident
          serve = meteredCall says store kind report (\_ client -> do
            outcome <- conversation call cfg ending observe client
            atomically (putTMVar ended outcome)
            pure (Right ())) ident
          start = updateMVar pending (Map.insert ident serve)
          forget = updateMVar pending (Map.delete ident)
          launch = originate timing (callTelephony call) (accountStoreId store) socket ident number
      bracket_ start forget $ do
        report "outbound_call_started" ["call_id" .= ident]
        result <- runExceptT (ExceptT launch >>= lift . completed ended)
        let status = either failureCode callStatus result
            hasTranscript = either (const False) (not . T.null . callTranscript) result
        report "outbound_call_finished" ["call_id" .= ident, "status" .= status, "has_transcript" .= hasTranscript]
        pure result
    completed ended "answered" = do
      let missing = CallReport "audio_unavailable" ""
      outcome <- within (failure "outbound_audio_unavailable") (secondsToMicros (audioSeconds timing)) (Right <$> atomically (takeTMVar ended))
      pure (fromRight missing outcome)
    completed _ status = pure (CallReport status "")
    timing = outboundRules (callRules call)

originate :: OutboundRules -> TelephonyConfig -> Text -> Text -> Text -> Text -> IO (Result Text)
originate timing cfg account socket ident number = withResult connect amiClose initiate
  where
    rules = (amiRules cfg) {amiActionMicros = secondsToMicros (originateSeconds timing)}
    connect = connectAMI rules (amiUsername cfg) (amiPassword cfg) (const (pure ()))
    fields = originateFields (ringSeconds timing) account socket ident number
    initiate client = do
      result <- amiAction client "Originate" fields (Just "OriginateResponse")
      pure $ case result of
        Left err | failureCode err /= "ami_action_rejected" -> Left err {failureUncertain = True}
        _ -> result >>= callOutcome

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
conversation call cfg ending report client = do
  transcript <- newTVarIO noTurns
  controls <- newTVarIO Nothing
  let observe event = atomically (modifyTVar' transcript (addDelta event)) >> report event
      media = (socketMedia (socketRules (callRules call)) client (const (pure ())) observe)
        {installControls = atomically . writeTVar controls . Just}
      execute "end_call" args request = runExceptT $ do
        installed <- lift (readTVarIO controls)
        current <- except (orFailure "end_call_unavailable" installed)
        reason <- except (parseEndReason args)
        let snapshot = EndContext True False False False <$> hasPendingTools current request
            effects = EndEffects farewell (finishCall media) (stopSession current)
            farewell line completion =
              playAnnouncement current (announcementConfig call line) completion (ownerQuietMicros (callRules call)) False
        ExceptT (executeEndCall ending snapshot effects reason)
      execute _ _ _ = pure (Left (failure "tool_unavailable"))
      live = runLiveSession cfg execute media
  result <- within (failure "outbound_conversation_timeout") (secondsToMicros (conversationSeconds (outboundRules (callRules call)))) live
  spoken <- readTVarIO transcript
  pure (CallReport (answeredStatus (either (Left . failureCode) Right result) spoken) (renderTurns 12000 spoken))
