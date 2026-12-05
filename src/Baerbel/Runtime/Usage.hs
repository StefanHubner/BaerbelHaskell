{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Usage (meterReport, meteredCall) where

import Baerbel.Core.Error (Failure(..), Result)
import Baerbel.Core.JSON (field)
import Baerbel.Core.Usage
import Baerbel.Core.AccountLog
import Baerbel.Runtime.Effects (monotonicSeconds)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Server (CallHandler)
import Baerbel.Runtime.Store.Database (AccountStore(..))
import Baerbel.Runtime.Store.Usage (recordApiUsage, recordLogLine, recordUsage)
import Control.Exception (finally)
import qualified Data.Aeson.Key as Key
import Data.Aeson (Value(..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)

-- Usage and the account log are bookkeeping: a failure is logged and never affects the call.
bookkeep :: Report -> Text -> [Pair] -> IO (Result ()) -> IO ()
bookkeep output name fields saved = saved >>= either (\err -> output name (("error" .= failureCode err) : fields)) pure

record :: Report -> AccountStore -> Usage -> IO ()
record output store usage = bookkeep output "usage_record_failed" ["kind" .= usageKind usage] (recordUsage store usage)

-- Passes every event on to the log and counts the billed voice seconds and
-- connected calls it reports, for calls of the given kind.
meterReport :: AccountStore -> Text -> Report -> Report
meterReport store kind output name fields = do
  -- The journal line names the account too, so it can be traced back later.
  output name (("account" .= accountStoreId store) : fields)
  mapM_ (logLine output store kind (callIdentifier fields)) (describe name fields)
  mapM_ (recordApi output store) (apiUsageOf name fields)
  case name of
    "live_session_closed" | Just seconds <- reportedSeconds fields -> record output store (Usage "assistant" call seconds)
    "connected_call_finished" | Just seconds <- number "seconds", Just (String destination) <- value "destination" ->
      record output store (Usage (connectedKind destination) call seconds)
    _ -> pure ()
  where
    call = callIdentifier fields
    value key = field key (object fields)
    number key = value key >>= whole
    whole (Number amount) = toBoundedInteger amount
    whole _ = Nothing

-- Counts one call of this kind and its length from connection to hang-up.
meteredCall :: AccountStore -> Text -> Report -> CallHandler -> CallHandler
meteredCall store kind output handler callId socket = do
  started <- monotonicSeconds
  result <- handler callId socket `finally` do
    ended <- monotonicSeconds
    record output store (Usage kind (Just callId) (round (ended - started)))
  either (\err -> meterReport store kind (\_ _ -> pure ()) "call_failed" ["call_id" .= callId, "error" .= failureCode err]) (const (pure ())) result
  pure result

recordApi :: Report -> AccountStore -> ApiUsage -> IO ()
recordApi output store usage = bookkeep output "usage_record_failed" ["kind" .= apiService usage] (recordApiUsage store usage)

callIdentifier :: [(Key.Key, Value)] -> Maybe Text
callIdentifier fields = case lookup "call_id" fields of
  Just (String ident) -> Just ident
  _ -> Nothing

logLine :: Report -> AccountStore -> Text -> Maybe Text -> LogLine -> IO ()
logLine output store kind callId line = bookkeep output "account_log_failed" [] (recordLogLine store kind callId line)
