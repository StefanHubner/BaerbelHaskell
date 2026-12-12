{-# LANGUAGE OverloadedStrings #-}
-- A readable per-account activity log for the admin overview: one line per
-- event, with a level and a subject (tool or destination) to count by.
-- Transcripts and cited sources stay out: they are the caller's words.
module Baerbel.Core.AccountLog (LogLine(..), LogEntry(..), ToolCount(..), LogWording(..), describe, levelRank) where

import Baerbel.Core.Config (fillTemplate)
import Baerbel.Core.JSON (field, jsonOptions)
import Data.Aeson (FromJSON(..), Options(..), ToJSON(..), Value(..), genericParseJSON, genericToJSON, object)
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
  { entryId :: Text, entryAccount :: Text, entryAt :: Text, entryLevel :: Text, entryKind :: Text, entryCallId :: Maybe Text
  , entryEvent :: Text, entrySubject :: Maybe Text, entrySummary :: Text } deriving (Eq, Show, Generic)
instance ToJSON LogEntry where toJSON = genericToJSON (jsonOptions 5)

data ToolCount = ToolCount {countAccount :: Text, countEvent :: Text, countSubject :: Text, countUses :: Int, countFailures :: Int}
  deriving (Eq, Show, Generic)
instance ToJSON ToolCount where toJSON = genericToJSON (jsonOptions 5)

-- The admin log's wording (rules.account_log); its {{placeholders}} take the event's values.
data LogWording = LogWording
  { logAnswered :: Text, logAsVoice :: Text, logSetup :: Text, logSessionEnded :: Text, logBilled :: Text
  , logPutThrough :: Text, logForSeconds :: Text, logAnyNumber :: Text, logDomestic :: Text, logAbroad :: Text
  , logWebSearch :: Text, logDelegation :: Text, logProviderError :: Text, logNoteRejected :: Text
  , logUsageFailed :: Text, logCallFailed :: Text, logUnknownError :: Text, logTaskIgnored :: Text
  , logTaskModelFailed :: Text, logTask :: Text, logCallEnded :: Text, logTool :: Text, logUnnamedTool :: Text
  , logToolError :: Text, logElapsed :: Text, logYes :: Text, logNo :: Text }
  deriving (Generic)
instance FromJSON LogWording where parseJSON = genericParseJSON ((jsonOptions 3) {rejectUnknownFields = True})

-- Filtering by a level shows it and everything more severe.
levelRank :: Text -> Int
levelRank "error" = 2
levelRank "warning" = 1
levelRank _ = 0

describe :: LogWording -> Text -> [Pair] -> Maybe LogLine
describe says name fields = case name of
  _ | name `elem` omitted -> Nothing
  "live_tool" -> Just (LogLine toolLevel name tool toolSummary)
  "live_session_started" -> Just (info Nothing (logAnswered says <> optional logAsVoice "voice" (text "voice")
    <> optional logSetup "ms" (scalar "setup_ms")))
  "live_session_closed" -> Just (info Nothing (logSessionEnded says <> optional logBilled "seconds" (scalar "final_usage.seconds")))
  "connected_call_finished" -> Just (LogLine "info" name (text "destination")
    (filled logPutThrough "destination" (maybe (logAnyNumber says) destination (text "destination"))
      <> optional logForSeconds "seconds" (scalar "seconds")))
  "live_web_search" -> Just (LogLine "info" name (Just "web_search") (filled logWebSearch "status" (orEmpty "status")))
  "live_delegation" -> Just (info Nothing (logDelegation says))
  "live_provider_error" -> Just (LogLine "error" name Nothing (details logProviderError ["code", "error_type", "param"]))
  "owner_note_rejected" -> Just (LogLine "warning" name Nothing (details logNoteRejected ["action", "error"]))
  "usage_record_failed" -> Just (LogLine "warning" name Nothing (details logUsageFailed ["error", "kind"]))
  "call_failed" -> Just (LogLine "error" name Nothing (filled logCallFailed "error" (fromMaybe (logUnknownError says) (text "error"))))
  "mail_task_ignored" -> Just (LogLine "warning" name (Just "task") (filled logTaskIgnored "reason" (orEmpty "reason")))
  "mail_task_model_failed" -> Just (LogLine "error" name (Just "task") (filled logTaskModelFailed "error" (orEmpty "error")))
  "mail_task_reply" -> Just (LogLine deliveryLevel name (Just "task")
    (details logTask ["operation", "report", "result"]))
  "outbound_call_finished" -> Just (LogLine (successLevel ["answered"] "status") name (Just "outbound_call")
    (filled logCallEnded "status" (orEmpty "status")))
  -- Unknown events show only codes and numbers, never free text such as speech.
  _ -> Just (LogLine (generalLevel name) name Nothing (T.replace "_" " " name <> " " <> rest (filter safe (map (Key.toText . fst) fields))))
  where
    deliveryLevel = successLevel ["accepted", "answered"] "result"
    successLevel accepted key | maybe False (`elem` accepted) (text key) = "info"
                              | otherwise = "warning"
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
      Just (Bool flag) -> Just (if flag then logYes says else logNo says)
      _ -> Nothing
    rest keys = T.unwords [key <> "=" <> found | key <- keys, key /= "call_id", Just found <- [scalar key]]
    info = LogLine "info" name
    filled template key given = fillTemplate [(key, given)] (template says)
    optional template key = maybe "" (filled template key)
    details template keys = filled template "details" (rest keys)
    orEmpty key = fromMaybe "" (text key)
    tool = text "tool"
    failed = maybe False (`notElem` ["ok", "completed", "queued"]) (text "status") || isJust (text "error")
    toolLevel | failed = "warning" | otherwise = "info"
    toolSummary = fillTemplate [("tool", fromMaybe (logUnnamedTool says) tool), ("status", orEmpty "status")] (logTool says)
      <> optional logToolError "error" (text "error") <> optional logElapsed "ms" (scalar "elapsed_ms")
    destination "domestic" = logDomestic says
    destination _ = logAbroad says
    generalLevel event
      | any (`T.isSuffixOf` event) ["_failed", "_unavailable", "_rejected", "_invalid"] = "error"
      | any (`T.isSuffixOf` event) ["_retry", "_ignored"] = "warning"
      | otherwise = "info"
