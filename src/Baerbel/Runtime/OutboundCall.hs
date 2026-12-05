module Baerbel.Runtime.OutboundCall
  ( OutboundCalls, PlaceCall, newOutboundCalls, claimOutbound, placeOutboundCall
  , outboundOwnerName, originateFields, callOutcome ) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Call (Call(..), CallRules(..), OutboundRules(..), callTelephony)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.JSON (textField)
import Baerbel.Core.CallTranscript (addDelta, answeredStatus, noTurns, renderTurns)
import Baerbel.Core.Session (CallPurpose, announcementConfig, outboundConversation)
import Baerbel.Core.Telephony (CallReport(..), TelephonyConfig(..))
import Baerbel.Runtime.AMI (AMI(..), AMIRules(..), Message, connectAMI, field)
import Baerbel.Runtime.Concurrent (stateMVar, updateMVar)
import Baerbel.Runtime.Effects (continue, withResult, within)
import Baerbel.Runtime.EndCall
import Baerbel.Runtime.Live (LiveConfig, LiveControls(..), Media(..), runLiveSession)
import Baerbel.Runtime.Logging (Report, reportOwnerEvent)
import Baerbel.Runtime.Usage (meterReport, meteredCall)
import Baerbel.Runtime.Server (CallHandler, socketMedia)
import Baerbel.Runtime.Storage (AccountStore(..), withAccountDatabase)
import Baerbel.Runtime.Telephony (freshUUID)
import Control.Concurrent (MVar, newMVar)
import Control.Concurrent.STM (atomically, modifyTVar', newEmptyTMVarIO, newTVarIO, putTMVar, readTVarIO, takeTMVar, writeTVar)
import Control.Exception (bracket_)
import Control.Monad (when)
import Data.Aeson (Value, (.=))
import Data.Either (fromRight)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple (Only(..), query)
import Network.Socket (Socket)

-- The caller supplies the account's call (voice, language, name) and whether
-- this is an errand for the owner or a report call to the owner.
type PlaceCall = Call -> CallPurpose -> AccountStore -> Text -> Text -> IO (Result CallReport)

-- The owner's name for the call greeting. Asterisk's [baerbel-account-line]
-- chooses the trunk and caller ID from the account alone.
outboundOwnerName :: AccountStore -> IO (Result Text)
outboundOwnerName store = withAccountDatabase code store $ \db -> do
  rows <- query db "SELECT u.name FROM user_sip_accounts a JOIN users u ON u.id=a.user_id WHERE a.user_id=?" (Only (accountStoreId store))
  pure $ case rows of
    [Only name] -> Right name
    _ -> Left (failure code)
  where code = "outbound_identity_unavailable"

newtype OutboundCalls = OutboundCalls (MVar (Map.Map Text (Socket -> IO (Result ()))))

newOutboundCalls :: IO OutboundCalls
newOutboundCalls = OutboundCalls <$> newMVar Map.empty

claimOutbound :: OutboundCalls -> Text -> IO (Maybe CallHandler)
claimOutbound (OutboundCalls pending) ident = stateMVar pending remove
  where
    remove calls = (Map.delete ident calls, fmap const (Map.lookup ident calls))

-- Answered calls come back to the owner socket (host:port).
placeOutboundCall :: Report -> OutboundCalls -> Text -> PlaceCall
placeOutboundCall report (OutboundCalls pending) socket call purpose store number brief = do
  owner <- outboundOwnerName store
  continue prepare owner
  where
    prepare name = do
      let (cfg, ending) = outboundConversation call purpose name brief
      ident <- freshUUID
      ended <- newEmptyTMVarIO
      let metered = meterReport store "task" report
          closed event = when (textField "type" event == Just "phone.session_closed") (reportOwnerEvent metered ident event)
          serve = meteredCall store "task" report (\_ client -> do
            outcome <- conversation call cfg ending closed client
            atomically (putTMVar ended outcome)
            pure (Right ())) ident
          start = updateMVar pending (Map.insert ident serve)
          forget = updateMVar pending (Map.delete ident)
          launch = originate timing (callTelephony call) (accountStoreId store) socket ident number
      bracket_ start forget $ do
        report "outbound_call_started" ["call_id" .= ident]
        dialled <- launch
        result <- continue (completed ended) dialled
        let status = either failureCode callStatus result
            hasTranscript = either (const False) (not . T.null . callTranscript) result
        report "outbound_call_finished" ["call_id" .= ident, "status" .= status, "has_transcript" .= hasTranscript]
        pure result
    completed ended "answered" = do
      let missing = CallReport "audio_unavailable" ""
      outcome <- within (failure "outbound_audio_unavailable") (secondsToMicros (audioSeconds timing)) (Right <$> atomically (takeTMVar ended))
      pure (Right (fromRight missing outcome))
    completed _ status = pure (Right (CallReport status ""))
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
conversation call cfg ending closed client = do
  transcript <- newTVarIO noTurns
  controls <- newTVarIO Nothing
  let observe event = atomically (modifyTVar' transcript (addDelta event)) >> closed event
      media = (socketMedia (socketRules (callRules call)) client (const (pure ())) observe)
        {installControls = atomically . writeTVar controls . Just}
      execute "end_call" args request = do
        installed <- readTVarIO controls
        let ready = maybe (Left (failure "end_call_unavailable")) Right installed
            end current = continue (finish current request) (parseEndReason args)
            finish current key = executeEndCall ending (snapshot current key) (effects current)
            snapshot current key = EndContext True False False False <$> hasPendingTools current key
            effects current = EndEffects (farewell current) (finishCall media) (stopSession current)
            farewell current line completion =
              playAnnouncement current (announcementConfig call line) completion (ownerQuietMicros (callRules call)) False
        continue end ready
      execute _ _ _ = pure (Left (failure "tool_unavailable"))
      live = runLiveSession cfg execute media
  result <- within (failure "outbound_conversation_timeout") (secondsToMicros (conversationSeconds (outboundRules (callRules call)))) live
  spoken <- readTVarIO transcript
  pure (CallReport (answeredStatus (either (Left . failureCode) Right result) spoken) (renderTurns 12000 spoken))
