{-# LANGUAGE OverloadedStrings #-}
-- One-off import of log lines written before usage was counted per account:
-- turns the old journal events of one account into daily usage and readable
-- log lines with their original times, added as new rows like live ones.
module Baerbel.Core.History (Imported(..), historyImport) where

import Baerbel.Core.AccountLog (LogLine, describe)
import Baerbel.Core.JSON (field, textField)
import Baerbel.Core.Usage (Usage(..), closedSeconds)
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Map.Strict as Map
import Data.Scientific (toRealFloat)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, parseTimeM)

data Imported = Imported
  { importedUsage :: [(Text, Usage)]  -- time and usage event
  , importedLog :: [(Text, Text, Maybe Text, LogLine)]  -- time, kind, call, line
  } deriving (Eq, Show)

data Event = Event {eventName :: Text, eventTime :: Text, eventCall :: Maybe Text, eventValue :: Value}

-- Only lines from before anything was counted live are imported: before the
-- first stored row (given) and before the first line that names its account.
historyImport :: Maybe Text -> [Value] -> Imported
historyImport counted values = Imported (concatMap (usageOf old) old) (mapMaybe (logOf old) old)
  where
    cutoff = minimumMaybe (maybe [] pure counted <> [eventTime event | event <- events, hasAccount (eventValue event)])
    old = maybe events (\limit -> filter ((< limit) . eventTime) events) cutoff
    events = mapMaybe parse values
    hasAccount = isJust . field "account"

parse :: Value -> Maybe Event
parse value = do
  name <- textField "event" value
  stamp <- textField "timestamp" value
  Just (Event name stamp (textField "call_id" value) value)

kindOf :: [Event] -> Maybe Text -> Text
kindOf events call
  | Just ident <- call, ident `Set.member` marked "incoming_classified" = "public"
  | Just ident <- call, ident `Set.member` marked "outbound_call_started" = "task"
  | otherwise = "owner"
  where marked name = Set.fromList (mapMaybe eventCall (filter ((== name) . eventName) events))

logOf :: [Event] -> Event -> Maybe (Text, Text, Maybe Text, LogLine)
logOf events event = do
  line <- describe (eventName event) (pairs (eventValue event))
  Just (stampOf (eventTime event), kindOf events (eventCall event), eventCall event, line)
  where pairs (Object fields) = filter ((`notElem` ["event", "timestamp"]) . fst) (KeyMap.toList fields)
        pairs _ = []

usageOf :: [Event] -> Event -> [(Text, Usage)]
usageOf events event = case eventName event of
  -- Old logs have no separate call timing: the session's length stands in for the call.
  "live_session_closed" ->
    [(at, Usage kind call (maybe billed ((`div` 1000) . round) (number "duration_ms"))), (at, Usage "assistant" call billed)]
  "outbound_call_finished" -> [(at, Usage "task" call (maybe 0 round (since "outbound_call_started")))]
  -- The earlier (Python) service logged call start and end instead of sessions.
  "call_ended" | Just ident <- call, ident `notElem` sessionCalls -> [(at, Usage kind call (maybe 0 round (since "call_started")))]
  "mail_notification_indexed" | maybe False (> 0) (number "matched_accounts") -> [(at, Usage "email_received" Nothing 0)]
  "mail_task_reply" | textField "result" value == Just "accepted", textField "report" value /= Just "phone" -> [(at, Usage "email_sent" Nothing 0)]
  "live_tool" | textField "tool" value == Just "mail_send", textField "status" value == Just "ok" -> [(at, Usage "email_sent" Nothing 0)]
  _ -> []
  where
    value = eventValue event
    at = stampOf (eventTime event)
    call = eventCall event
    -- Without a recorded length, the billed seconds are the best estimate.
    billed = fromMaybe 0 (closedSeconds value)
    kind = kindOf events (eventCall event)
    number key = case field key value of
      Just (Number amount) -> Just (toRealFloat amount :: Double)
      _ -> Nothing
    sessionCalls = mapMaybe eventCall (filter ((== "live_session_closed") . eventName) events)
    -- Seconds since this call's start event of the given name.
    since name = do
      ident <- eventCall event
      let starts = Map.fromList [(other, eventTime earlier) | earlier <- events, eventName earlier == name, Just other <- [eventCall earlier]]
      begin <- Map.lookup ident starts >>= instant
      end <- instant (eventTime event)
      Just (realToFrac (diffUTCTime end begin) :: Double)

-- Log times are UTC; whole seconds are enough here.
instant :: Text -> Maybe UTCTime
instant stamp = parseTimeM False defaultTimeLocale "%Y-%m-%dT%H:%M:%S" (T.unpack (T.take 19 stamp))

-- The account log's format: whole seconds, UTC.
stampOf :: Text -> Text
stampOf stamp = T.take 19 stamp <> "Z"

minimumMaybe :: Ord a => [a] -> Maybe a
minimumMaybe [] = Nothing
minimumMaybe values = Just (minimum values)
