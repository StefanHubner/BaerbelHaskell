{-# LANGUAGE OverloadedStrings #-}
-- Both sides of a call Bärbel makes, in order and labelled, so a summary can
-- say what she asked as well as what the other person answered.
module Baerbel.Core.CallTranscript (Speaker(..), speechFrom, speechDelta, Turns, noTurns, addDelta, addHeard, addTurn, spokenTurns, hasTurns, fullTranscript, excerpt, renderTurns, answeredStatus) where

import Baerbel.Core.JSON (eventDelta)
import Control.Applicative ((<|>))
import Data.Aeson (Value)
import Data.Text (Text)
import qualified Data.Text as T

-- Newest turn first, with its chunks also newest first.
newtype Turns = Turns [(Text, [Text])] deriving (Eq, Show)

noTurns :: Turns
noTurns = Turns []

data Speaker = Caller | Assistant deriving (Eq, Show)

speechFrom :: Speaker -> Value -> Maybe Text
speechFrom Caller = eventDelta "session.input_transcript.delta"
speechFrom Assistant = eventDelta "session.output_transcript.delta"

-- The Live session carries one textual delta from the microphone or the assistant.
speechDelta :: Value -> Maybe (Speaker, Text)
speechDelta event = from Caller <|> from Assistant
  where from speaker = (,) speaker <$> speechFrom speaker event

-- Adds a live transcript delta: the person called is "Them", Bärbel is "Bärbel".
addDelta :: Value -> Turns -> Turns
addDelta event turns = case speechDelta event of
  Just (Caller, chunk) -> addTurn "Them" chunk turns
  Just (Assistant, chunk) -> addTurn "Bärbel" chunk turns
  Nothing -> turns

-- Only what Bärbel hears, for a meeting she takes notes in silently.
addHeard :: Value -> Turns -> Turns
addHeard event turns = maybe turns (\chunk -> addTurn "Heard" chunk turns) (speechFrom Caller event)

hasTurns :: Turns -> Bool
hasTurns (Turns turns) = not (all (all (T.null . T.strip) . snd) turns)

addTurn :: Text -> Text -> Turns -> Turns
addTurn speaker chunk (Turns ((current, chunks) : older))
  | current == speaker = Turns ((speaker, chunk : chunks) : older)
addTurn speaker chunk (Turns older) = Turns ((speaker, [chunk]) : older)

spokenTurns :: Turns -> [(Text, Text)]
spokenTurns (Turns newest) = [(speaker, words') | (speaker, chunks) <- reverse newest,
  let words' = T.strip (T.concat (reverse chunks)), not (T.null words')]

fullTranscript :: Turns -> Text
fullTranscript turns = T.intercalate "\n" [speaker <> ": " <> words' | (speaker, words') <- spokenTurns turns]

-- Keep the start and end when a transcript exceeds the model's input budget.
excerpt :: Int -> Text -> Text
excerpt limit whole
  | T.length whole <= limit = whole
  | otherwise = T.take half whole <> "\n[…]\n" <> T.takeEnd half whole
  where
    half = limit `div` 2

renderTurns :: Int -> Turns -> Text
renderTurns limit = excerpt limit . fullTranscript

-- An answered call stays answered when the other side simply hangs up.
answeredStatus :: Either Text () -> Turns -> Text
answeredStatus (Right ()) _ = "answered"
answeredStatus (Left code) (Turns turns)
  | code `elem` hangups && any ((== "Them") . fst) turns = "answered"
  | otherwise = code
  where hangups = ["audiosocket_incomplete_read", "audiosocket_closed", "outbound_conversation_timeout"]
