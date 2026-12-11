module Baerbel.Core.NoteRuntime where

import Baerbel.Core.CallTranscript (Speaker(Caller), speechFrom)
import Baerbel.Core.JSON (jsonOptions)
import GHC.Generics (Generic)
import Baerbel.Core.Notes (Fragment(..), Transcript(..))
import Data.Aeson (Value, FromJSON(..), genericParseJSON)
import Data.Foldable (toList)
import Data.Sequence (Seq, ViewL(..), (|>))
import qualified Data.Sequence as Seq
import Data.Text (Text)
import qualified Data.Text as T

newtype NoteObserverConfig = NoteObserverConfig { observerHistoryChars :: Int } deriving (Eq, Show, Generic)
instance FromJSON NoteObserverConfig where parseJSON = genericParseJSON (jsonOptions 8)

data Observation = Observation
  { observedFragments :: Seq Fragment, observedChars :: Int, observedSequence :: Int
  , observedLastDelta :: Double, observedDroppedThrough :: Int, observedClosed :: Bool }

observedTranscript :: Double -> Observation -> Transcript
observedTranscript now current = Transcript (toList (observedFragments current)) (observedLastDelta current)
  now (observedSequence current) (observedDroppedThrough current)

observeEvent :: Value -> Maybe Text
observeEvent event = case speechFrom Caller event of
  Just text | not (T.null text) -> Just text
  _ -> Nothing

appendFragment :: Int -> Double -> Text -> Observation -> Observation
appendFragment _ _ _ current | observedClosed current = current
appendFragment limit now text current = trimHistory limit updated
  where
    sequenceNumber = observedSequence current + 1
    part = Fragment sequenceNumber text
    updated = current { observedSequence = sequenceNumber, observedLastDelta = now,
                        observedFragments = observedFragments current |> part,
                        observedChars = observedChars current + T.length text }

trimHistory :: Int -> Observation -> Observation
trimHistory limit current
  | observedChars current <= limit = current
  | otherwise = case Seq.viewl (observedFragments current) of
      EmptyL -> current
      part :< rest -> trimHistory limit current
        { observedFragments = rest, observedChars = observedChars current - T.length (fragmentText part),
          observedDroppedThrough = fragmentSequence part }

closeObserver :: Observation -> Observation
closeObserver current = current {observedClosed = True, observedFragments = Seq.empty, observedChars = 0}
