{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.Protocol
  ( SessionRole(..), SessionSettings(..), sessionConfig, greetingCommand
  , allowedTools, chatOptions, applyInstructions, audioCommand, functionOutput, toolOutputCommand, decodeAudio
  , startCommand, closeCommand, continueCommand, appendCommand, buildSession, buildSessionWithProfile, appendSessionContext
  , voiceIdentity, configuredInstruction, salutation, timeContext, spokenWords, announcementComplete, announcementReady
  ) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Concurrent (hasElapsed)
import Baerbel.Core.Config (Settings, renderOwnerName, rule, setting, integerSetting, booleanSetting)
import Baerbel.Core.JSON (textField)
import Data.Char (isAlphaNum, generalCategory, GeneralCategory(..))
import Data.List (isInfixOf, isSuffixOf)
import Data.Maybe (mapMaybe)
import Data.Text.Normalize (NormalizationMode(NFKD), normalize)
import Data.Aeson (Value(..), object, (.=), encode)
import Data.Aeson.Types (Pair)
import Data.Time (UTCTime, ZonedTime, LocalTime(..), TimeOfDay(..), utcToZonedTime, timeZoneName, formatTime, defaultTimeLocale)
import Data.Time.Zones (TZ, utcToLocalTimeTZ, timeZoneForUTCTime)
import Data.Time.Zones.All (tzByName)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as TE
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Word (Word64)
import qualified Data.Text as T

data SessionRole = Owner | Restricted | Announcement deriving (Eq, Show)

data SessionSettings = SessionSettings
  { sessionRole :: SessionRole, voiceModel :: Text, voiceName :: Text
  , voiceInstructions :: Text, backendModel :: Text, backendInstructions :: Text
  , backendReasoning :: Text, backendServiceTier :: Text, backendTokenLimit :: Int, sessionTools :: [Value]
  , providerSampleRate :: Int
  } deriving (Eq, Show)

sessionConfig :: SessionSettings -> Value
sessionConfig settings = object
  [ "model" .= voiceModel settings, "instructions" .= voiceInstructions settings
  , "audio" .= audio, "delegation" .= delegation, "store" .= False
  ]
  where
    format = object ["type" .= ("audio/pcm" :: Text), "rate" .= providerSampleRate settings]
    audio = object ["format" .= format, "output" .= object ["voice" .= voiceName settings]]
    delegation = case sessionRole settings of
      Announcement -> object ["type" .= ("client" :: Text)]
      _ -> object ["type" .= ("responses" :: Text), "responses" .= backendConfig settings]

backendConfig :: SessionSettings -> Value
backendConfig settings = object (base ++ chatOptions model effort serviceTier)
  where
    tools = allowedTools (sessionRole settings) (sessionTools settings)
    choice = case tools of
      [] -> "none" :: Text
      _ -> "auto"
    model = backendModel settings
    effort = backendReasoning settings
    serviceTier = backendServiceTier settings
    base = ["instructions" .= backendInstructions settings, "tools" .= tools,
            "tool_choice" .= choice, "max_output_tokens" .= backendTokenLimit settings, "parallel_tool_calls" .= False]

chatOptions :: Text -> Text -> Text -> [Pair]
chatOptions model effort serviceTier = ("model" .= model) : reasoning ++ tier
  where
    supportsReasoning = any (`T.isPrefixOf` model) ["gpt-5", "gpt-6"]
    reasoning = ["reasoning" .= object ["effort" .= effort] | supportsReasoning && not (T.null effort)]
    tier = ["service_tier" .= serviceTier | not (T.null serviceTier)]

allowedTools :: SessionRole -> [Value] -> [Value]
allowedTools Owner tools = tools
allowedTools Announcement _ = []
allowedTools Restricted tools = filter restricted tools
  where
    restricted (Object fields) = KM.lookup "name" fields `elem` [Just (String "screen_call"), Just (String "take_message")]
    restricted _ = False

-- Templates and policy prose come from the global configuration, never user data.
greetingCommand :: Text -> Text -> Maybe Value
greetingCommand template greeting
  | T.null greeting = Nothing
  | otherwise = Just (object ["type" .= ("session.instructions.append" :: Text),
                              "event_id" .= ("phone_greeting" :: Text), "delegation_id" .= Null,
                              "content" .= T.replace "{greeting}" greeting template])

applyInstructions :: Text -> [(Text, Text)] -> Text
applyInstructions = foldl replace
  where
    replace instructions (key, value) = T.replace key value instructions

startCommand :: Value -> Value
startCommand session = object ["type" .= ("session.start" :: Text), "event_id" .= ("phone_start" :: Text), "session" .= session]

closeCommand :: Value
closeCommand = object ["type" .= ("session.close" :: Text)]

appendCommand :: Text -> Text -> Value
appendCommand kind content = object ["type" .= kind, "delegation_id" .= Null, "content" .= content]

continueCommand :: Value
continueCommand = object ["type" .= ("response.create" :: Text)]

audioCommand :: BS.ByteString -> Value
audioCommand pcm = object ["type" .= ("session.input_audio.append" :: Text), "audio" .= encoded]
  where
    encoded = TE.decodeUtf8 (Base64.encode pcm)

toolOutputCommand :: Text -> Value -> Value
toolOutputCommand ident result = object ["type" .= ("response.item.create" :: Text), "item" .= functionOutput ident result]

functionOutput :: Text -> Value -> Value
functionOutput ident result = object ["type" .= ("function_call_output" :: Text), "call_id" .= ident, "output" .= output]
  where
    output = TE.decodeUtf8 (BL.toStrict (encode result))

decodeAudio :: Value -> Result BS.ByteString
decodeAudio (Object fields) = case KM.lookup "delta" fields of
  Just (String text) | T.length text <= 64000 -> validateDecoded (Base64.decode (TE.encodeUtf8 text))
  _ -> Left (failure "invalid_live_audio")
decodeAudio _ = Left (failure "invalid_live_audio")

validateDecoded :: Either String BS.ByteString -> Result BS.ByteString
validateDecoded (Right bytes) | even (BS.length bytes) = Right bytes
validateDecoded _ = Left (failure "invalid_live_audio")

type Instructions = (Text, Text)

buildSession :: Settings -> UTCTime -> [Value] -> Result SessionSettings
buildSession settings now = buildSessionWithProfile settings now ""

-- The voice model reads the identity, the conversation policy and the voice part
-- of each prompt block that applies; the backend reads the backend parts. Facts
-- about this call (saved profile, time) come last.
buildSessionWithProfile :: Settings -> UTCTime -> Text -> [Value] -> Result SessionSettings
buildSessionWithProfile settings now profile tools = do
  identity <- voiceIdentity settings
  conversation <- configuredInstruction settings "PHONE_ASSISTANT_LIVE_INSTRUCTIONS" "live_instructions"
  web <- booleanSetting settings "PHONE_ASSISTANT_WEB_SEARCH"
  protected <- rule settings "pin" "PROTECTED_PREFIXES" :: Result [Text]
  blocks <- traverse (promptBlock settings) [key | (True, key) <- promptKeys (pin && offers protected) web offers]
  time <- timeContext settings now
  let saved = [profile | offers ["profile_"]]
      voice = identity : conversation : map fst blocks ++ saved ++ [time]
      backend = map snd blocks ++ saved ++ [time]
  makeOwnerSession settings tools (paragraphs voice, paragraphs backend)
  where
    names = toolNames tools
    offers prefixes = any (\name -> any (`T.isPrefixOf` name) prefixes) names
    pin = not (T.null (setting settings "PHONE_ASSISTANT_PRIVATE_PIN_HASH"))

makeOwnerSession :: Settings -> [Value] -> Instructions -> Result SessionSettings
makeOwnerSession settings tools (voice, backend) = do
  tokens <- integerSetting settings "OPENAI_LIVE_MAX_OUTPUT_TOKENS"
  pure SessionSettings
    { sessionRole = Owner, voiceModel = setting settings "OPENAI_LIVE_MODEL"
    , voiceName = setting settings "OPENAI_LIVE_VOICE", voiceInstructions = voice
    , backendModel = setting settings "OPENAI_CHAT_MODEL", backendInstructions = backend
    , backendReasoning = setting settings "OPENAI_CHAT_REASONING_EFFORT"
    , backendServiceTier = setting settings "OPENAI_CHAT_SERVICE_TIER"
    , backendTokenLimit = tokens, sessionTools = tools, providerSampleRate = 24000
    }

-- The prompt blocks (rules.prompts) of an owner call in order, each with whether
-- it applies: most apply when the call offers their tools.
promptKeys :: Bool -> Bool -> ([Text] -> Bool) -> [(Bool, Text)]
promptKeys pin web offers =
  [ (True, "delegation"), (offers ["assistant_help"], "help"), (pin, "pin")
  , (offers ["gmail_send", "gmail_reply", "calendar_create"], "approval")
  , (offers ["profile_"], "profile"), (offers ["windguru_"], "windguru"), (offers ["gmail_"], "gmail")
  , (offers ["mail_"], "mail"), (offers ["owner_note_"], "owner_notes"), (offers ["calendar_"], "calendar")
  , (offers ["maps_"], "maps"), (offers ["contacts_"], "contacts"), (offers ["direct_call"], "direct_call")
  , (offers ["end_call"], "end_call"), (not (offers mutations), "read_only"), (not web, "web_disabled")
  ]
  where
    mutations = ["mail_send", "gmail_send", "gmail_reply", "calendar_create", "profile_set", "profile_forget",
                 "owner_note_send", "direct_call", "end_call"]

-- A block's voice and backend parts; either may be absent.
promptBlock :: Settings -> Text -> Result Instructions
promptBlock settings key = do
  parts <- rule settings "prompts" key :: Result (Map.Map Text Text)
  let part name = renderOwnerName settings (Map.findWithDefault "" name parts)
  pure (part "voice", part "backend")

paragraphs :: [Text] -> Text
paragraphs = T.intercalate "\n\n" . filter (not . T.null) . map T.strip

voiceIdentity :: Settings -> Result Text
voiceIdentity settings = rule settings "config" "ASSISTANT_IDENTITY_INSTRUCTIONS"

configuredInstruction :: Settings -> Text -> Text -> Result Text
configuredInstruction settings key fallback
  | T.null custom = renderOwnerName settings <$> rule settings "settings" fallback
  | otherwise = Right custom
  where
    custom = setting settings key

toolNames :: [Value] -> [Text]
toolNames = mapMaybe (textField "name")

configuredZone :: Settings -> Result TZ
configuredZone settings = do
  name <- rule settings "protocol" "timeZone"
  let encoded = TE.encodeUtf8 name
  maybe (Left (failure "invalid_time_zone")) Right (tzByName encoded)

-- The time-of-day salutation for {{salutation}} in the greeting, in the configured zone.
salutation :: Settings -> UTCTime -> Result Text
salutation settings now = do
  zone <- configuredZone settings
  phrases <- rule settings "settings" "salutations"
  let hour = todHour (localTimeOfDay (utcToLocalTimeTZ zone now))
      started = Map.lookupLE hour (phrases :: Map.Map Int Text)
  maybe (Left (failure "missing_salutation")) (Right . snd) started

timeContext :: Settings -> UTCTime -> Result Text
timeContext settings now = do
  zone <- configuredZone settings
  template <- rule settings "protocol" "timeContext"
  let offset = timeZoneForUTCTime zone now
      local = utcToZonedTime offset now
      values = [("{local_time}", isoTime local), ("{zone}", T.pack (timeZoneName offset))]
  pure (applyInstructions template values)

isoTime :: ZonedTime -> Text
isoTime stamp = date <> prefix <> ":" <> suffix
  where
    date = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" stamp)
    offset = T.pack (formatTime defaultTimeLocale "%z" stamp)
    (prefix, suffix) = T.splitAt 3 offset

appendSessionContext :: Text -> SessionSettings -> SessionSettings
appendSessionContext context settings = settings
  { voiceInstructions = voiceInstructions settings <> context
  , backendInstructions = backendInstructions settings <> context }


spokenWords :: Text -> [Text]
spokenWords = normalizeLabel . T.words . T.map punctuation . contractions . T.filter visible . normalize NFKD . T.toCaseFold
  where
    visible char = generalCategory char `notElem` [NonSpacingMark, SpacingCombiningMark, EnclosingMark]
    contractions = T.replace "can't" "cannot" . T.replace "i'm" "i am" . T.replace "i'll" "i will" . T.replace "’" "'"
    punctuation char
      | isAlphaNum char = char
      | otherwise = ' '

normalizeLabel :: [Text] -> [Text]
normalizeLabel ("g" : "p" : "t" : "live" : number : rest)
  | number `elem` ["one", "1"] = "gpt" : "live" : "1" : normalizeLabel rest
normalizeLabel ("gpt" : "live" : number : rest)
  | number `elem` ["one", "1"] = "gpt" : "live" : "1" : normalizeLabel rest
normalizeLabel (word : rest) = word : normalizeLabel rest
normalizeLabel [] = []

announcementReady :: Bool -> Text -> Int -> Word64 -> Text -> Maybe Word64 -> Bool
announcementReady marker ending quietMicros now transcript lastSpeech = complete && quiet
  where
    complete = announcementComplete marker ending transcript
    quiet = maybe False (hasElapsed quietMicros now) lastSpeech

announcementComplete :: Bool -> Text -> Text -> Bool
announcementComplete marker ending transcript = not (null suffix) && matching suffix wordsOf
  where
    suffix = spokenWords ending
    wordsOf = spokenWords transcript
    matching | marker = isInfixOf
             | otherwise = isSuffixOf
