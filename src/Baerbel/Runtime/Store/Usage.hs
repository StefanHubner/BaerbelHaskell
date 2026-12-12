{-# LANGUAGE FlexibleContexts #-}
-- The account log and usage rows: only ever added, and every total is computed when read.
module Baerbel.Runtime.Store.Usage
  (recordUsage, insertUsage, recordApiUsage, recordLogLine, accountLabels, usageReport, apiReport, accountLog, toolCounts) where

import Baerbel.Core.AccountLog (LogEntry(..), LogLine(..), ToolCount(..), levelRank)
import Baerbel.Core.Error (Result)
import Baerbel.Core.Usage (ApiRow(..), ApiUsage(..), Usage(..), UsageRow(..))
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, transact)
import Baerbel.Runtime.Store.Tables
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Int (Int64)
import Data.String (fromString)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime(..), addGregorianMonthsClip, addUTCTime, defaultTimeLocale, formatTime, fromGregorian, getCurrentTime, toGregorian)
import Database.Beam
    ( QAggregateContext, QExpr, QGenExpr, (&&.), (/=.), (<.), (==.), (>=.), aggregate_, all_, asc_, bigint, cast_, countAll_, customExpr_, default_
    , desc_, else_, filter_, maybeType
    , filterWhere_, group_, if_, in_, insert, insertExpressions, isJust_, join_, leftJoin_, limit_, orderBy_, runInsert
    , runSelectReturningList, select, sum_, then_, val_ )
import Database.Beam.Postgres (Pg, Postgres)

recordUsage :: AccountStore -> Usage -> IO (Result ())
recordUsage store usage = transact "usage_unavailable" (accountDatabase store) (insertUsage (accountStoreId store) usage)

-- One usage event for the account, now, inside the caller's transaction.
insertUsage :: Text -> Usage -> Pg ()
insertUsage user (Usage kind call seconds) =
  runInsert (insert (dbUsageEvents schema) (insertExpressions [Meter default_ (val_ user) default_ (val_ kind) (val_ call) (val_ (fromIntegral seconds))]))

recordApiUsage :: AccountStore -> ApiUsage -> IO (Result ())
recordApiUsage store (ApiUsage service call input output) = transact "usage_unavailable" (accountDatabase store) $
  runInsert (insert (dbApiUsage schema) (insertExpressions [Token default_ (val_ (accountStoreId store)) default_ (val_ service) (val_ call) (val_ (fromIntegral input)) (val_ (fromIntegral output))]))

-- One line of the account's log for a call of the given kind.
recordLogLine :: AccountStore -> Text -> Maybe Text -> LogLine -> IO (Result ())
recordLogLine store kind call (LogLine level event subject summary) = transact "account_log_unavailable" (accountDatabase store) $
  runInsert (insert (dbAccountLog schema) (insertExpressions [Log default_ (val_ (accountStoreId store)) default_ (val_ level) (val_ kind) (val_ call) (val_ event) (val_ subject) (val_ summary)]))

-- Every account has an ID and a name, including accounts with no usage or mailbox.
accountLabels :: Database -> IO (Result (Map.Map Text Text))
accountLabels db = transact "account_labels_unavailable" db (Map.fromList . map label <$> runSelectReturningList (select accounts))
  where
    accounts = all_ (dbUsers schema) >>= \user ->
      let chosen box = mailboxUserId box ==. userId user &&. mailboxPrefixChosen box
          identity box = (userId user, userName user, mailboxPrefix box)
      in identity <$> leftJoin_ (all_ (dbWebEmailAccounts schema)) chosen
    label (ident, name, prefix) = (ident, fromMaybe name prefix)

-- Every account's daily usage since the start of last month, for the admin overview; Enterprise is shown as a plan.
usageReport :: Database -> IO (Result [UsageRow])
usageReport database = getCurrentTime >>= report . monthStart (-1)
  where
    report start = transact "usage_unavailable" database (map usage <$> runSelectReturningList (select rows))
      where rows = orderBy_ newest (aggregate_ totals (recent start >>= account))
    recent start = filter_ (\row -> meterAt row >=. val_ start) (all_ (dbUsageEvents schema))
    account event = join_ (dbUsers schema) (\row -> userId row ==. meterUserId event) >>= withPlan event
    withPlan event user = classify <$> leftJoin_ (all_ (dbEnterpriseAccounts schema)) (\row -> enterpriseUserId row ==. userId user)
      where
        classify enterprise = (event, user, plan enterprise)
        plan enterprise = if_ [isJust_ (enterpriseUserId enterprise) `then_` val_ "Enterprise"] (else_ (userType user))
    totals (event, user, plan) =
      (group_ (userId user), group_ (userName user), group_ plan, group_ (formatted "YYYY-MM-DD" (meterAt event)), group_ (meterKind event), counted, total (meterSeconds event))
    newest (accountId, _, _, day, kind, _, _) = (desc_ day, asc_ accountId, asc_ kind)
    usage (ident, name, plan, day, kind, count, seconds) = UsageRow ident name plan day kind (fromIntegral count) (whole seconds)

-- Requests and tokens per account, month and service since the start of last month.
apiReport :: Database -> IO (Result [ApiRow])
apiReport database = getCurrentTime >>= report . monthStart (-1)
  where
    report start = transact "usage_unavailable" database (map usage <$> runSelectReturningList (select rows))
      where
        rows = orderBy_ newest (aggregate_ totals (filter_ recent (all_ (dbApiUsage schema))))
        recent row = tokenAt row >=. val_ start
    totals row = (group_ (tokenUserId row), group_ (formatted "YYYY-MM" (tokenAt row)), group_ (tokenService row), counted, total (tokenInputTokens row), total (tokenOutputTokens row))
    newest (account, month, service, _, _, _) = (desc_ month, asc_ account, asc_ service)
    usage (account, month, service, count, input, output) = ApiRow account month service (fromIntegral count) (whole input) (whole output)

-- The last 30 days, newest first, of one account (or all when empty), at or above a level.
accountLog :: Database -> Text -> Text -> Maybe Int64 -> Int -> IO (Result [LogEntry])
accountLog database account level before limit = getCurrentTime >>= readPage
  where
    readPage now = transact "account_log_unavailable" database (map entry <$> runSelectReturningList (select (page now)))
    page now = limit_ (fromIntegral limit) (orderBy_ (desc_ . logId) (filter_ (wanted now) (all_ (dbAccountLog schema))))
    wanted now row = chosen row &&. ranked row &&. older row &&. logAt row >=. val_ (daysBefore 30 now)
    chosen row | Text.null account = val_ True
               | otherwise = logUserId row ==. val_ account
    ranked row | levelRank level <= 0 = val_ True
               | otherwise = logLevel row `in_` [val_ name | name <- ["warning", "error"], levelRank name >= levelRank level]
    older row = maybe (val_ True) (\cursor -> logId row <. val_ cursor) before
    entry row = LogEntry (Text.pack (show (logId row))) (logUserId row) (stamp (logAt row)) (logLevel row) (logKind row)
      (logCallId row) (logEvent row) (logSubject row) (logSummary row)
    stamp = Text.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"

-- How often each tool and destination was used in the last 30 days, per account.
toolCounts :: Database -> IO (Result [ToolCount])
toolCounts database = getCurrentTime >>= report . daysBefore 30
  where
    report start = transact "account_log_unavailable" database (counts <$> runSelectReturningList (select rows))
      where
        rows = orderBy_ most (aggregate_ totals (filter_ recent (all_ (dbAccountLog schema))))
        recent row = isJust_ (logSubject row) &&. logAt row >=. val_ start
    totals row = (group_ (logUserId row), group_ (logEvent row), group_ (logSubject row), counted, counted `filterWhere_` (logLevel row /=. val_ "info"))
    most (_, _, _, uses, _) = desc_ uses
    counts found = [ToolCount user event subject (fromIntegral uses) (fromIntegral failures) | (user, event, Just subject, uses, failures) <- found]

-- Postgres counts rows as a bigint.
counted :: QGenExpr QAggregateContext Postgres s Int64
counted = countAll_

-- A sum stays a bigint, as its rows are.
total :: QExpr Postgres s Int64 -> QGenExpr QAggregateContext Postgres s (Maybe Int64)
total amount = cast_ (sum_ amount) (maybeType bigint)

whole :: Maybe Int64 -> Int
whole = maybe 0 fromIntegral

-- The UTC time in a Postgres to_char template; every connection works in UTC.
formatted :: String -> QGenExpr ctxt Postgres s UTCTime -> QGenExpr ctxt Postgres s Text
formatted template = customExpr_ (\time -> "to_char(" <> time <> ", '" <> fromString template <> "')")

-- The start of the month the given number of months away from now's.
monthStart :: Integer -> UTCTime -> UTCTime
monthStart months now = UTCTime (addGregorianMonthsClip months (fromGregorian year month 1)) 0
  where (year, month, _) = toGregorian (utctDay now)

daysBefore :: Int -> UTCTime -> UTCTime
daysBefore days = addUTCTime (fromIntegral (negate days * 86400))
