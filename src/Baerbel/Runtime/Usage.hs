{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Usage (record, recordApi, meterReport, meteredCall) where

import Baerbel.Core.Error (Failure(..), Result)
import Baerbel.Core.Usage
import Baerbel.Core.AccountLog
import Baerbel.Runtime.Effects (monotonicSeconds)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Store.Database (AccountStore(..))
import Baerbel.Runtime.Store.Usage (recordApiUsage, recordLogLine, recordUsage)
import Control.Exception (finally)
import Data.Aeson ((.=))
import Data.Aeson.Types (Pair)
import Data.Text (Text)

-- Usage and the account log are bookkeeping: a failure is logged and never affects the call.
bookkeep :: Report -> Text -> [Pair] -> IO (Result ()) -> IO ()
bookkeep output name fields saved = saved >>= either (\err -> output name (("error" .= failureCode err) : fields)) pure

record :: Report -> AccountStore -> Usage -> IO ()
record output store usage = bookkeep output "usage_record_failed" ["kind" .= usageKind usage] (recordUsage store usage)

-- Passes every event on to the log and counts the billed voice seconds and
-- connected calls it reports, for calls of the given kind.
meterReport :: LogWording -> AccountStore -> Text -> Report -> Report
meterReport says store kind output name fields =
  output name tagged *> mapM_ write entries *> mapM_ (recordApi output store) requests *> mapM_ (record output store) usage
  where
    tagged = ("account" .= accountStoreId store) : fields
    write = logLine output store kind (callIdentifier fields)
    entries = describe says name fields
    requests = apiUsageOf name fields
    usage = eventUsage name fields

-- Counts one call of this kind and its length from connection to hang-up.
meteredCall :: LogWording -> AccountStore -> Text -> Report -> (Text -> a -> IO (Result b)) -> Text -> a -> IO (Result b)
meteredCall says store kind output handler callId client = monotonicSeconds >>= run
  where
    run started = finally (handler callId client) (monotonicSeconds >>= elapsed started) >>= observed
    elapsed started ended = record output store (Usage kind (Just callId) (round (ended - started)))
    observed result@(Left err) = result <$ meterReport says store kind output "call_failed" fields
      where fields = ["call_id" .= callId, "error" .= failureCode err]
    observed result = pure result

recordApi :: Report -> AccountStore -> ApiUsage -> IO ()
recordApi output store usage = bookkeep output "usage_record_failed" ["kind" .= apiService usage] (recordApiUsage store usage)

logLine :: Report -> AccountStore -> Text -> Maybe Text -> LogLine -> IO ()
logLine output store kind callId line = bookkeep output "account_log_failed" [] (recordLogLine store kind callId line)
