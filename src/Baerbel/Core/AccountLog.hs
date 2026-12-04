{-# LANGUAGE OverloadedStrings #-}
-- A readable per-account activity log for the admin overview: one line per
-- event, with a level and a subject (tool or destination) to count by.
-- Transcripts and cited sources stay out: they are the caller's words.
module Baerbel.Core.AccountLog (LogLine(..), LogEntry(..), ToolCount(..), describe, levelRank) where

import Baerbel.Core.JSON (field, jsonOptions)
import Data.Aeson (ToJSON(..), Value(..), genericToJSON, object)
import Data.Aeson.Types (Pair)
import qualified Data.Aeson.Key as Key
import Data.Maybe (fromMaybe, isJust)
import Data.Scientific (floatingOrInteger)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

data LogLine = LogLine {lineLevel :: Text, lineEvent :: Text, lineSubject :: Maybe Text, lineSummary :: Text}
  deriving (Eq, Show)

data LogEntry = LogEntry
  { entryAccount :: Text, entryAt :: Text, entryLevel :: Text, entryKind :: Text, entryCallId :: Maybe Text
  , entryEvent :: Text, entrySubject :: Maybe Text, entrySummary :: Text } deriving (Eq, Show, Generic)
instance ToJSON LogEntry where toJSON = genericToJSON (jsonOptions 5)

data ToolCount = ToolCount {countAccount :: Text, countEvent :: Text, countSubject :: Text, countUses :: Int, countFailures :: Int}
  deriving (Eq, Show, Generic)
instance ToJSON ToolCount where toJSON = genericToJSON (jsonOptions 5)

-- Filtering by a level shows it and everything more severe.
levelRank :: Text -> Int
levelRank "error" = 2
levelRank "warning" = 1
levelRank _ = 0

describe :: Text -> [Pair] -> Maybe LogLine
describe name fields = case name of
  _ | name `elem` omitted -> Nothing
  "live_tool" -> Just (LogLine toolLevel name tool toolSummary)
  "live_session_started" -> Just (info Nothing ("Bärbel answered" <> maybe "" (" as " <>) (text "voice") <> setup))
  "live_session_closed" -> Just (info Nothing ("Session ended" <> maybe "" (\s -> ", " <> s <> " s billed") (scalar "final_usage.seconds")))
  "connected_call_finished" -> Just (LogLine "info" name (text "destination")
    ("Put the owner through to " <> maybe "a number" destination (text "destination") <> maybe "" (\s -> " for " <> s <> " s") (scalar "seconds")))
  "live_web_search" -> Just (LogLine "info" name (Just "web_search") ("Web search " <> fromMaybe "" (text "status")))
  "live_delegation" -> Just (info Nothing "Handed a question to the backend model")
  "live_provider_error" -> Just (LogLine "error" name Nothing ("Voice provider error " <> rest ["code", "error_type", "param"]))
  "owner_note_rejected" -> Just (LogLine "warning" name Nothing ("Owner note rejected " <> rest ["action", "error"]))
  "usage_record_failed" -> Just (LogLine "warning" name Nothing ("Could not count usage " <> rest ["error", "kind"]))
  "call_failed" -> Just (LogLine "error" name Nothing ("Call failed: " <> fromMaybe "unknown" (text "error")))
  "mail_task_ignored" -> Just (LogLine "warning" name (Just "task") ("Task ignored: " <> fromMaybe "" (text "reason")))
  "mail_task_model_failed" -> Just (LogLine "error" name (Just "task") ("Task failed in the model: " <> fromMaybe "" (text "error")))
  "mail_task_reply" -> Just (LogLine (if text "result" == Just "accepted" then "info" else "warning") name (Just "task")
    ("Task " <> rest ["operation", "report", "result"]))
  "outbound_call_finished" -> Just (LogLine (if text "status" == Just "answered" then "info" else "warning") name (Just "outbound_call")
    ("Bärbel's call ended: " <> fromMaybe "" (text "status")))
  -- Unknown events show only codes and numbers, never free text such as speech.
  _ -> Just (LogLine (generalLevel name) name Nothing (T.replace "_" " " name <> " " <> rest (filter safe (map (Key.toText . fst) fields))))
  where
    -- Speech and cited text (also the old Python "transcript"/"utterance"
    -- events), and service events that do not belong to an account.
    omitted = ["live_transcript", "live_source", "live_backend", "transcript", "utterance", "incoming_contacts_refreshed"
      , "server_started", "server_stopped", "mail_worker_started", "mail_worker_retry", "live_startup_audio_trimmed"]
    safe key = key `elem` ["error", "status", "reason", "code", "result", "operation", "tool", "caller_class", "outcome"]
      || maybe False numeric (lookupPath key)
    numeric (Number _) = True
    numeric (Bool _) = True
    numeric _ = False
    value = object fields
    lookupPath path = foldl (\found key -> found >>= field key) (Just value) (T.splitOn "." path)
    text key = case lookupPath key of
      Just (String found) | not (T.null found) -> Just found
      _ -> Nothing
    scalar key = case lookupPath key of
      Just (String found) -> Just found
      Just (Number amount) -> Just (either (T.pack . show . (round :: Double -> Integer)) (T.pack . show) (floatingOrInteger amount :: Either Double Integer))
      Just (Bool flag) -> Just (if flag then "yes" else "no")
      _ -> Nothing
    rest keys = T.unwords [key <> "=" <> found | key <- keys, key /= "call_id", Just found <- [scalar key]]
    info = LogLine "info" name
    setup = maybe "" (\ms -> " (" <> ms <> " ms setup)") (scalar "setup_ms")
    tool = text "tool"
    failed = maybe False (`notElem` ["ok", "completed", "queued"]) (text "status") || isJust (text "error")
    toolLevel | failed = "warning" | otherwise = "info"
    toolSummary = "Tool " <> fromMaybe "?" tool <> " " <> fromMaybe "" (text "status")
      <> maybe "" (": " <>) (text "error") <> maybe "" (\ms -> " (" <> ms <> " ms)") (scalar "elapsed_ms")
    destination "domestic" = "a domestic number"
    destination _ = "a number abroad"
    generalLevel event
      | any (`T.isSuffixOf` event) ["_failed", "_unavailable", "_rejected", "_invalid"] = "error"
      | any (`T.isSuffixOf` event) ["_retry", "_ignored"] = "warning"
      | otherwise = "info"
