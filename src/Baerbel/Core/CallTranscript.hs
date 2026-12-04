{-# LANGUAGE OverloadedStrings #-}
-- Both sides of a call Bärbel makes, in order and labelled, so a summary can
-- say what she asked as well as what the other person answered.
module Baerbel.Core.CallTranscript (Turns, noTurns, addDelta, addHeard, hasTurns, renderTurns, answeredStatus) where

import Baerbel.Core.JSON (eventDelta)
import Data.Aeson (Value)
import Data.Text (Text)
import qualified Data.Text as T

-- Newest turn first: (speaker, words).
newtype Turns = Turns [(Text, Text)] deriving (Eq, Show)

noTurns :: Turns
noTurns = Turns []

-- Adds a live transcript delta: the person called is "Them", Bärbel is "Bärbel".
addDelta :: Value -> Turns -> Turns
addDelta event turns = case (eventDelta "session.input_transcript.delta" event, eventDelta "session.output_transcript.delta" event) of
  (Just chunk, _) -> append "Them" chunk turns
  (_, Just chunk) -> append "Bärbel" chunk turns
  _ -> turns

-- Only what Bärbel hears, for a meeting she takes notes in silently.
addHeard :: Value -> Turns -> Turns
addHeard event turns = maybe turns (\chunk -> append "Heard" chunk turns) (eventDelta "session.input_transcript.delta" event)

hasTurns :: Turns -> Bool
hasTurns (Turns turns) = not (all (T.null . T.strip . snd) turns)

append :: Text -> Text -> Turns -> Turns
append speaker chunk (Turns ((current, words') : older))
  | current == speaker = Turns ((speaker, words' <> chunk) : older)
append speaker chunk (Turns older) = Turns ((speaker, chunk) : older)

-- One line per turn. When longer than the limit, the start (why she called)
-- and the end (the answer) are kept and the middle is marked as left out.
renderTurns :: Int -> Turns -> Text
renderTurns limit (Turns newest)
  | T.length whole <= limit = whole
  | otherwise = T.take half whole <> "\n[…]\n" <> T.takeEnd half whole
  where
    whole = T.strip (T.intercalate "\n" [speaker <> ": " <> T.strip words' | (speaker, words') <- reverse newest, not (T.null (T.strip words'))])
    half = limit `div` 2

-- An answered call stays answered when the other side simply hangs up.
answeredStatus :: Either Text () -> Turns -> Text
answeredStatus (Right ()) _ = "answered"
answeredStatus (Left code) (Turns turns)
  | code `elem` hangups && any ((== "Them") . fst) turns = "answered"
  | otherwise = code
  where hangups = ["audiosocket_incomplete_read", "audiosocket_closed", "outbound_conversation_timeout"]
