{-# LANGUAGE OverloadedStrings #-}
-- Per-account usage: how many calls, how long, and how many seconds the voice
-- provider billed. Counted per day and kind so plans can be given allowances.
module Baerbel.Core.Usage (Usage(..), UsageTotal(..), UsageRow(..), ApiUsage(..), ApiRow(..), apiUsageOf, isAdmin, closedSeconds, reportedSeconds, destinationClass, connectedKind, callIdentifier, eventUsage) where

import Baerbel.Core.JSON (field, jsonOptions)
import Baerbel.Core.Routing (Route(..))
import Data.Aeson (ToJSON(..), Value(..), genericToJSON, object)
import Data.Aeson.Types (Pair)
import Data.Maybe (fromMaybe)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

-- One usage event, stored as its own row; totals are always computed from the
-- rows, never stored. Kinds:
--   "owner", "public", "task": one call (the owner, a screened caller, Bärbel's
--     own errand or report call) and its length;
--   "assistant": seconds the voice provider billed for one session;
--   "connected_domestic", "connected_abroad": a call Bärbel put through and its length;
--   "email_received", "email_sent": one email of the account's Bärbel address.
data Usage = Usage {usageKind :: Text, usageCall :: Maybe Text, usageSeconds :: Int}
  deriving (Eq, Show)

-- Computed totals of one kind: how many events and their seconds.
data UsageTotal = UsageTotal {totalKind :: Text, totalCount :: Int, totalSeconds :: Int}
  deriving (Eq, Show)

-- One request to an external API, stored as its own row. Services:
-- "openai_backend" (the backend model during calls), "openai_task" (the task
-- model), "openai_web_search", "google_maps", "google_gmail",
-- "google_calendar", "windguru". Tokens are 0 where the API does not count them.
data ApiUsage = ApiUsage {apiService :: Text, apiCall :: Maybe Text, apiInputTokens :: Int, apiOutputTokens :: Int}
  deriving (Eq, Show)

-- Computed per account, month and service, for the admin overview.
data ApiRow = ApiRow
  { apiRowAccount :: Text, apiRowMonth :: Text, apiRowService :: Text
  , apiRowRequests :: Int, apiRowInputTokens :: Int, apiRowOutputTokens :: Int } deriving (Eq, Show, Generic)
instance ToJSON ApiRow where toJSON = genericToJSON (jsonOptions 6)

-- The API request a logged event stands for, if any.
apiUsageOf :: Text -> [Pair] -> Maybe ApiUsage
apiUsageOf name fields = case name of
  "live_backend" | text "backend_event_type" == Just "response.completed" -> Just (request "openai_backend")
  "api_usage" -> request <$> text "service"
  "live_web_search" | text "status" == Just "completed" -> Just (request "openai_web_search")
  "live_tool" | Just tool <- text "tool", Just service <- lookup (T.takeWhile (/= '_') tool) toolServices -> Just (request service)
  _ -> Nothing
  where
    value = object fields
    text key = case field key value of
      Just (String found) -> Just found
      _ -> Nothing
    count key = case field key value of
      Just (Number amount) -> fromMaybe 0 (toBoundedInteger amount)
      _ -> 0
    request service = ApiUsage service (text "call_id") (count "input_tokens") (count "output_tokens")
    toolServices = [("maps", "google_maps"), ("gmail", "google_gmail"), ("calendar", "google_calendar"), ("windguru", "windguru")]

-- One account's computed usage of one kind on one day, for the admin overview.
data UsageRow = UsageRow
  { rowAccount :: Text, rowName :: Text, rowPlan :: Text, rowDay :: Text, rowKind :: Text
  , rowCount :: Int, rowSeconds :: Int } deriving (Eq, Show, Generic)
instance ToJSON UsageRow where toJSON = genericToJSON (jsonOptions 3)

-- The admin overview is for the account IDs listed in PHONE_ASSISTANT_PORTAL_ADMINS (comma-separated).
isAdmin :: Text -> Text -> Bool
isAdmin admins account = not (T.null account) && account `elem` map T.strip (T.splitOn "," admins)

-- The provider's billed seconds from a raw phone.session_closed event.
closedSeconds :: Value -> Maybe Int
closedSeconds event = field "final_usage" event >>= field "seconds" >>= whole
  where
    whole (Number value) = toBoundedInteger value
    whole _ = Nothing

-- The same from the logged live_session_closed fields.
reportedSeconds :: [Pair] -> Maybe Int
reportedSeconds = closedSeconds . object

-- "abroad" when the dialled number's country differs from the outgoing line's
-- (the route then needs extra confirmation), else "domestic": a UK number on
-- the UK line, an Austrian number on the Austrian line.
destinationClass :: Route -> Text
destinationClass route
  | routeConfirmation route = "abroad"
  | otherwise = "domestic"

connectedKind :: Text -> Text
connectedKind destination = "connected_" <> destination

callIdentifier :: [Pair] -> Maybe Text
callIdentifier fields = case lookup "call_id" fields of
  Just (String ident) -> Just ident
  _ -> Nothing

-- What an event bills: the assistant's voice seconds when its session closes, a connected call's length when it ends.
eventUsage :: Text -> [Pair] -> Maybe Usage
eventUsage name fields = case name of
  "live_session_closed" | Just seconds <- reportedSeconds fields -> Just (Usage "assistant" call seconds)
  "connected_call_finished" | Just seconds <- number "seconds", Just (String destination) <- value "destination" ->
    Just (Usage (connectedKind destination) call seconds)
  _ -> Nothing
  where
    call = callIdentifier fields
    value key = field key (object fields)
    number key = value key >>= whole
    whole (Number amount) = toBoundedInteger amount
    whole _ = Nothing
