module Baerbel.Core.Call
  ( CallRules(..), Models(..), IncomingRules(..), OutboundRules(..), CallTools(..), Call(..)
  , parseCallRules, accountCall, forParty, forErrand, audioSeconds, callTelephony, partyLanguage ) where

import Baerbel.Core.AccountLog (LogWording)
import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Accounts (AccountConfig(..), TaskCalls(..))
import Baerbel.Core.AudioSocket (SocketRules)
import Baerbel.Core.Config (booleanSetting, integerSetting, numericSetting, rule, ruleSection, setting, Settings(..), toolDefinitions)
import Baerbel.Core.Error (failure, orFailure, Result)
import Baerbel.Core.HTTP (HttpPolicy)
import Baerbel.Core.Live (LiveConfig(..), ToolLimits(..))
import Baerbel.Core.NoteRuntime (NoteObserverConfig)
import Baerbel.Core.PhoneNumber (numberValidator)
import Baerbel.Core.Pin (PinRules(..))
import Baerbel.Core.Portal (Country(countryCallingCode))
import Baerbel.Core.Ringback (RingRules)
import Baerbel.Core.Routing (NumberValidator, domestic)
import Baerbel.Core.Telephony (TelephonyConfig(..), telephonyConfiguration)
import Baerbel.Core.Wording (Wording(..), Wordings, wordingFor, wordings)
import Control.Applicative ((<|>))
import Data.Aeson (FromJSON, Value(Null))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Zones (TZ)
import Data.Time.Zones.All (tzByName)

-- The installation's call rules from the YAML configuration, read once at startup.
-- The live, PIN and telephony templates are complete but for what each call fills
-- in from its account and language.
data CallRules = CallRules
  { liveTemplate :: LiveConfig, privatePinRules :: PinRules, telephonyTemplate :: TelephonyConfig
  , socketRules :: SocketRules, ringRules :: RingRules, observer :: NoteObserverConfig
  , quietMicros :: Int, announceMicros :: Int, ownerQuietMicros :: Int, ownerAnnounceMicros :: Int, farewellMicros :: Int
  , integrationOrder :: [Text], callZone :: TZ, helpTexts :: Map Text Text, pauseSeconds :: Int
  , models :: Models, webSearch :: Bool, incomingRules :: IncomingRules, outboundRules :: OutboundRules, callTools :: CallTools
  , validator :: NumberValidator, signupCodes :: [Text]
  , numberLanguages :: Map Text Text, callWordings :: Wordings, logWording :: LogWording }

data Models = Models
  { apiKey :: Text, liveModel :: Text, chatModel :: Text, chatEffort :: Text, chatTier :: Text
  , liveTokens :: Int, chatTokens :: Int, responsesUrl :: Text, responsesHttp :: HttpPolicy, followHttp :: HttpPolicy }

-- Screening timings and token limits.
data IncomingRules = IncomingRules
  { announcementSeconds :: Int, lookupMicros :: Int, messageWaitMicros :: Int, reserveMicros :: Int
  , screeningMicros :: Int, messageTokens :: Int, screenTokens :: Int, workflowSeconds :: Int }

-- An errand or report call: how long it rings, how long Asterisk may take to place
-- it, the wait for its audio once answered, and how long the conversation may run.
data OutboundRules = OutboundRules
  { ringSeconds :: Int, originateSeconds :: Int, audioGraceSeconds :: Int
  , conversationSeconds :: Int, signupErrandSeconds :: Int }

-- The originator waits for the conversation to finish and return its transcript.
audioSeconds :: OutboundRules -> Int
audioSeconds timing = conversationSeconds timing + audioGraceSeconds timing

-- The tool schemas each kind of call offers.
data CallTools = CallTools
  { mailTools :: [Value], noteTakerTools :: [Value], directTools :: [Value], ownerNoteTools :: [Value]
  , endTools :: [Value], helpTools :: [Value], webTools :: [Value], outboundEndTools :: [Value]
  , screeningTools :: [Value], taskTools :: [Value] }

-- What one call reads from configuration: the rules, the account, and the wording
-- in the call's language with the account's assistant named.
data Call = Call { callRules :: CallRules, callAccount :: AccountConfig, callWording :: Wording Text }

parseCallRules :: Settings -> Result CallRules
parseCallRules settings = CallRules <$> live settings <*> pin <*> telephonyConfiguration settings
  <*> rule settings "runtime" "socket" <*> rule settings "startup_ringback" "playback" <*> rule settings "notes" "observer"
  <*> protocol "announcementQuietMicros" <*> protocol "announcementMicros" <*> protocol "ownerAnnouncementQuietMicros"
  <*> protocol "ownerAnnouncementMicros" <*> protocol "farewellMicros" <*> protocol "integrationOrder" <*> zone
  <*> rule settings "providers" "help" <*> rule settings "runtime" "native_pause_extra_seconds" <*> chosen
  <*> booleanSetting settings "PHONE_ASSISTANT_WEB_SEARCH" <*> incoming <*> outbound <*> pure tools <*> numberValidator settings
  <*> (map countryCallingCode <$> rule settings "portal" "countries")
  <*> rule settings "live" "number_languages" <*> wordings (settingsGlobal settings) <*> ruleSection settings "account_log"
  where
    protocol, screen, out :: FromJSON a => Text -> Result a
    protocol = rule settings "protocol"
    screen = rule settings "incoming"
    out = rule settings "outbound"
    pin = PinRules <$> rule settings "pin" "PROTECTED_PREFIXES" <*> rule settings "pin" "windowMicros"
      <*> rule settings "pin" "minimumDigits" <*> rule settings "pin" "maximumDigits"
    zone = protocol "timeZone" >>= orFailure "invalid_time_zone" . tzByName . Text.encodeUtf8
    chosen = Models (setting settings "OPENAI_API_KEY") (setting settings "OPENAI_LIVE_MODEL") (setting settings "OPENAI_CHAT_MODEL")
      (setting settings "OPENAI_CHAT_REASONING_EFFORT") (setting settings "OPENAI_CHAT_SERVICE_TIER")
      <$> integerSetting settings "OPENAI_LIVE_MAX_OUTPUT_TOKENS" <*> integerSetting settings "OPENAI_CHAT_MAX_OUTPUT_TOKENS"
      <*> rule settings "runtime" "responses_url" <*> rule settings "runtime" "responses_http" <*> rule settings "runtime" "follow_http"
    incoming = IncomingRules <$> screen "ANNOUNCEMENT_TIMEOUT" <*> screen "lookupMicros" <*> screen "messageWaitMicros"
      <*> screen "reserveMicros" <*> screen "screeningMicros" <*> screen "messageTokenLimit" <*> screen "screenTokenLimit"
      <*> screen "workflowSeconds"
    outbound = OutboundRules <$> out "ringSeconds" <*> out "originateSeconds" <*> out "audioGraceSeconds"
      <*> out "conversationSeconds" <*> out "signupErrandSeconds"
    tools = CallTools (group "MAIL_TOOLS") (group "NOTE_TAKER_TOOLS") (group "DIRECT_CALL_TOOLS") (group "OWNER_NOTE_TOOLS")
      (group "END_CALL_TOOLS") (group "HELP_TOOLS") (group "WEB_SEARCH_TOOLS") (group "OUTBOUND_END_CALL_TOOLS")
      (group "SCREENING_TOOLS" ++ group "MESSAGE_TOOL") (group "MAIL_TASK_TOOLS")
    group = toolDefinitions settings

-- Every live session's runtime: a call adds its session, greeting and background.
live :: Settings -> Result LiveConfig
live settings = timeouts >>= build
  where
    timeouts = (,,,) <$> numericSetting settings "OPENAI_TIMEOUT_SECONDS"
                     <*> integerSetting settings "PHONE_ASSISTANT_DIRECT_CALL_TIMEOUT"
                     <*> runtime "tool_micros" <*> runtime "direct_extra_micros"
    build (seconds, directSeconds, toolMicros, extra) =
      connection <$> runtime "live_host" <*> runtime "live_port" <*> runtime "live_path"
        <*> runtime "setup_micros" <*> runtime "write_micros"
        <*> bounded "close_micros" <*> bounded "startup_close_micros" <*> runtime "frame_bytes" <*> runtime "frame_micros"
        <*> runtime "input_rate" <*> runtime "provider_rate" <*> runtime "queue_frames" <*> runtime "startup_frames"
        <*> limits <*> pure (min toolMicros timeoutMicros) <*> pure (secondsToMicros directSeconds + extra)
        <*> rule settings "live" "mutation_errors" <*> rule settings "live" "background"
        <*> runtime "websocket_message_bytes" <*> rule settings "live" "error_fields"
      where
        timeoutMicros = secondsToMicros seconds
        bounded key = min timeoutMicros <$> runtime key
    connection host port path = LiveConfig (setting settings "OPENAI_API_KEY") host port path Null Nothing
    runtime :: FromJSON a => Text -> Result a
    runtime = rule settings "runtime"
    limits = ToolLimits <$> limit "MAX_PENDING_RESPONSES" <*> limit "MAX_RESPONSE_CALLS"
      <*> limit "MAX_TOOL_CALLS" <*> limit "MAX_TOOL_TEXT"
    limit = rule settings "live"

-- A call in the account's own language.
accountCall :: CallRules -> AccountConfig -> Call
accountCall rules account = Call rules account (wordingFor (callWordings rules) (language account) (assistant account))

-- Errands use the account's own A&A line. The destination has already passed
-- number and contact validation. Direct calls choose their own provider.
forErrand :: Maybe Text -> Text -> Call -> Result Call
forErrand requested number call
  | scope == NoTaskCalls = Left (failure "task_calls_not_in_plan")
  | scope == WorldwideCalls || domestic (routes account) number = Right speaking
  | any (`Text.isPrefixOf` number) (signupCodes rules) = Right speaking {callRules = extended}
  | otherwise = Left (failure "calls_abroad_not_in_plan")
  where
    account = callAccount call
    scope = taskCalls account
    speaking = forParty requested [number] call
    rules = callRules call
    timing = outboundRules rules
    extended = rules {outboundRules = timing {conversationSeconds = signupErrandSeconds timing}}

-- An explicit request takes precedence over the number, then the owner's default.
forParty :: Maybe Text -> [Text] -> Call -> Call
forParty requested numbers call = maybe call speaking (requested <|> byNumber)
  where
    rules = callRules call
    byNumber = partyLanguage (numberLanguages rules) numbers
    speaking lang = call {callWording = wordingFor (callWordings rules) lang (assistant (callAccount call))}

-- The language configured for the first of the numbers that matches the table
-- (longest prefix wins).
partyLanguage :: Map Text Text -> [Text] -> Maybe Text
partyLanguage table numbers = listToMaybe (mapMaybe languageOf numbers)
  where
    languageOf number = fmap snd (listToMaybe (sortOn (negate . Text.length . fst)
      (filter ((`Text.isPrefixOf` number) . fst) (Map.toList table))))

-- The account's telephony: its direct calls and routes, and route phrases in the call's language.
callTelephony :: Call -> TelephonyConfig
callTelephony (Call rules account wording) = (telephonyTemplate rules)
  { directEnabled = directCalls account, routeSettings = routes account, routePhrases = speech wording }
