{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Usage (initializeUsage, recordUsage, addUsage, meterReport, meteredCall, monthlyUsage, usageReport, apiReport, accountLog, toolCounts, importHistory) where

import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.JSON (field)
import Baerbel.Core.Usage
import Baerbel.Core.AccountLog
import Baerbel.Core.History (Imported(..), historyImport)
import Baerbel.Runtime.Effects (monotonicSeconds)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Server (CallHandler)
import Baerbel.Runtime.Storage (AccountStore(..), withAccountDatabase, withUserDatabase)
import Control.Exception (finally)
import qualified Data.Aeson.Key as Key
import Data.Aeson (Value(..), object, (.=))
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple (Connection, Only(..), Query, changes, execute, execute_, query, query_, withImmediateTransaction)

-- Both tables only ever receive new rows; nothing is updated, and every total
-- is computed by the queries below.
initializeUsage :: Connection -> IO ()
initializeUsage db = do
  upgradeEarlyTables db
  execute_ db accountLogTable
  execute_ db "CREATE INDEX IF NOT EXISTS account_log_recent ON account_log(user_id,at)"
  execute_ db "CREATE TABLE IF NOT EXISTS usage_events (user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, at TEXT NOT NULL, kind TEXT NOT NULL, call_id TEXT, seconds INTEGER NOT NULL)"
  execute_ db "CREATE INDEX IF NOT EXISTS usage_events_recent ON usage_events(user_id,at)"
  execute_ db "CREATE TABLE IF NOT EXISTS api_usage (user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, at TEXT NOT NULL, service TEXT NOT NULL, call_id TEXT, input_tokens INTEGER NOT NULL, output_tokens INTEGER NOT NULL)"
  execute_ db "CREATE INDEX IF NOT EXISTS api_usage_recent ON api_usage(user_id,at)"

-- The first release on 2026-11-29 also created usage_daily (stored totals);
-- totals are computed from usage_events now, so the unused table goes.
upgradeEarlyTables :: Connection -> IO ()
upgradeEarlyTables db = execute_ db "DROP TABLE IF EXISTS usage_daily"

accountLogTable :: Query
accountLogTable = "CREATE TABLE IF NOT EXISTS account_log (user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, at TEXT NOT NULL, level TEXT NOT NULL, kind TEXT NOT NULL, call_id TEXT, event TEXT NOT NULL, subject TEXT, summary TEXT NOT NULL)"

-- Adds one usage event for this account, now.
recordUsage :: AccountStore -> Usage -> IO (Result ())
recordUsage store usage = withAccountDatabase "usage_unavailable" store $ \db ->
  Right <$> addUsage db (accountStoreId store) Nothing usage

-- The same on an open connection, inside the caller's transaction; the time
-- defaults to now (UTC).
addUsage :: Connection -> Text -> Maybe Text -> Usage -> IO ()
addUsage db user at (Usage kind call seconds) = execute db sql (user, at, kind, call, seconds)
  where sql = "INSERT INTO usage_events (user_id,at,kind,call_id,seconds) VALUES (?,COALESCE(?,strftime('%Y-%m-%dT%H:%M:%SZ','now')),?,?,?)"

-- Usage is bookkeeping: a failure is logged and never affects the call.
record :: Report -> AccountStore -> Usage -> IO ()
record output store usage = recordUsage store usage >>= either failed pure
  where failed err = output "usage_record_failed" ["error" .= failureCode err, "kind" .= usageKind usage]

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
recordApi output store (ApiUsage service call input outputTokens) = do
  saved <- withAccountDatabase "usage_unavailable" store $ \db -> do
    execute db "INSERT INTO api_usage (user_id,at,service,call_id,input_tokens,output_tokens) VALUES (?,strftime('%Y-%m-%dT%H:%M:%SZ','now'),?,?,?,?)"
      (accountStoreId store, service, call, input, outputTokens)
    pure (Right ())
  either (\err -> output "usage_record_failed" ["error" .= failureCode err, "kind" .= service]) pure saved

-- Requests and tokens per account, month and service since the start of last month.
apiReport :: FilePath -> IO (Result [ApiRow])
apiReport path = withUserDatabase "usage_unavailable" path $ \db -> do
  rows <- query_ db sql
  pure (Right [ApiRow account month service requests input outputTokens | (account, month, service, requests, input, outputTokens) <- rows])
  where
    sql = "SELECT user_id,substr(at,1,7),service,COUNT(*),SUM(input_tokens),SUM(output_tokens) FROM api_usage \
          \WHERE at>=strftime('%Y-%m-01T00:00:00Z','now','start of month','-1 month') \
          \GROUP BY user_id,substr(at,1,7),service ORDER BY substr(at,1,7) DESC,user_id,service"

callIdentifier :: [(Key.Key, Value)] -> Maybe Text
callIdentifier fields = case lookup "call_id" fields of
  Just (String ident) -> Just ident
  _ -> Nothing

logLine :: Report -> AccountStore -> Text -> Maybe Text -> LogLine -> IO ()
logLine output store kind callId (LogLine level event subject summary) = do
  saved <- withAccountDatabase "account_log_unavailable" store $ \db -> do
    execute db "INSERT INTO account_log (user_id,at,level,kind,call_id,event,subject,summary) VALUES (?,strftime('%Y-%m-%dT%H:%M:%SZ','now'),?,?,?,?,?,?)"
      (accountStoreId store, level, kind, callId, event, subject, summary)
    pure (Right ())
  either (\err -> output "account_log_failed" ["error" .= failureCode err]) pure saved

-- The last 30 days, newest first, of one account (or all when empty), at or above a level.
accountLog :: FilePath -> Text -> Text -> Int -> IO (Result [LogEntry])
accountLog path account level limit = withUserDatabase "account_log_unavailable" path $ \db -> do
  rows <- query db sql (account, account, levelRank level, limit)
  pure (Right [LogEntry user at lvl kind callId event subject summary | (user, at, lvl, kind, callId, event, subject, summary) <- rows])
  where
    sql = "SELECT user_id,at,level,kind,call_id,event,subject,summary FROM account_log \
          \WHERE (?='' OR user_id=?) AND (CASE level WHEN 'error' THEN 2 WHEN 'warning' THEN 1 ELSE 0 END)>=? \
          \AND at>=strftime('%Y-%m-%dT%H:%M:%SZ','now','-30 days') ORDER BY at DESC, rowid DESC LIMIT ?"

-- How often each tool and destination was used in the last 30 days, per account.
toolCounts :: FilePath -> IO (Result [ToolCount])
toolCounts path = withUserDatabase "account_log_unavailable" path $ \db -> do
  rows <- query_ db sql
  pure (Right [ToolCount user event subject uses failures | (user, event, subject, uses, failures) <- rows])
  where
    sql = "SELECT user_id,event,subject,COUNT(*),SUM(level<>'info') FROM account_log \
          \WHERE subject IS NOT NULL AND at>=strftime('%Y-%m-%dT%H:%M:%SZ','now','-30 days') \
          \GROUP BY user_id,event,subject ORDER BY COUNT(*) DESC"

-- This calendar month's totals per kind, computed from the events.
monthlyUsage :: AccountStore -> IO (Result [UsageTotal])
monthlyUsage store = withAccountDatabase "usage_unavailable" store $ \db -> do
  rows <- query db sql [accountStoreId store]
  pure (Right [UsageTotal kind count seconds | (kind, count, seconds) <- rows])
  where
    sql = "SELECT kind,COUNT(*),SUM(seconds) FROM usage_events \
          \WHERE user_id=? AND at>=strftime('%Y-%m-01T00:00:00Z','now') GROUP BY kind ORDER BY kind"

-- Every account's daily usage since the start of last month, for the admin overview.
usageReport :: FilePath -> IO (Result [UsageRow])
usageReport path = withUserDatabase "usage_unavailable" path $ \db -> do
  rows <- query_ db sql
  pure (Right [UsageRow account name plan day kind count seconds | (account, name, plan, day, kind, count, seconds) <- rows])
  where
    sql = "SELECT u.id,u.name,CASE WHEN e.user_id IS NULL THEN u.user_type ELSE 'Enterprise' END,substr(d.at,1,10),d.kind,COUNT(*),SUM(d.seconds) \
          \FROM usage_events d JOIN users u ON u.id=d.user_id LEFT JOIN enterprise_accounts e ON e.user_id=u.id \
          \WHERE d.at>=strftime('%Y-%m-01T00:00:00Z','now','start of month','-1 month') \
          \GROUP BY u.id,substr(d.at,1,10),d.kind ORDER BY substr(d.at,1,10) DESC,u.id,d.kind"

-- One-off: adds the history of one account from log lines written before
-- usage was counted (see Baerbel.Core.History), and notes that it was done,
-- so a second run adds nothing.
importHistory :: FilePath -> Text -> [Value] -> IO (Result Text)
importHistory path account values = withUserDatabase "usage_unavailable" path $ \db -> do
  initializeUsage db
  withImmediateTransaction db $ do
    -- Only what came before the first row counted live, so nothing is counted twice.
    firsts <- query db "SELECT MIN(at) FROM (SELECT at FROM usage_events WHERE user_id=? UNION ALL SELECT at FROM account_log WHERE user_id=?)" (account, account)
    let counted = case firsts of
          [Only first] -> first
          _ -> Nothing
        Imported usage entries = historyImport counted values
    execute_ db "CREATE TABLE IF NOT EXISTS usage_imports (user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, imported_at TEXT NOT NULL) WITHOUT ROWID"
    execute db "INSERT INTO usage_imports VALUES (?,strftime('%Y-%m-%dT%H:%M:%SZ','now')) ON CONFLICT DO NOTHING" [account]
    fresh <- changes db
    if fresh == 0 then pure (Left (failure "history_already_imported")) else do
      mapM_ (\(at, event) -> addUsage db account (Just at) event) usage
      mapM_ (\(at, kind, call, LogLine level event subject summary) -> execute db
        "INSERT INTO account_log (user_id,at,level,kind,call_id,event,subject,summary) VALUES (?,?,?,?,?,?,?,?)"
        (account, at, level, kind, call, event, subject, summary)) entries
      pure (Right (T.pack (show (length usage) <> " usage events and " <> show (length entries) <> " log lines imported.")))
