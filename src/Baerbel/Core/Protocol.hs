{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.Protocol
  ( SessionRole(..), SessionSettings(..), sessionConfig, greetingCommand
  , allowedTools, chatOptions, applyInstructions, audioCommand, functionOutput, toolOutputCommand, decodeAudio
  , startCommand, closeCommand, continueCommand, appendCommand, spokenWords, announcementComplete, announcementReady
  ) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Concurrent (hasElapsed)
import Data.Char (isAlphaNum, generalCategory, GeneralCategory(..))
import Data.List (isInfixOf, isSuffixOf)
import Data.Text.Normalize (NormalizationMode(NFKD), normalize)
import Data.Aeson (Value(..), object, (.=), encode)
import Data.Aeson.Types (Pair)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as TE
import qualified Data.Aeson.KeyMap as KM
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
