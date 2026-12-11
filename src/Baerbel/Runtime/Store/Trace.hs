-- The call trace: each account's call events, transcripts included.
module Baerbel.Runtime.Store.Trace (saveTrace) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.Logging (Traced(..))
import Baerbel.Runtime.Store.Database (Database, transact)
import Baerbel.Runtime.Store.Tables
import Data.Time (addUTCTime, getCurrentTime, nominalDay)
import Database.Beam ((<.), default_, delete, insert, insertExpressions, runDelete, runInsert, val_)
import Database.Beam.Postgres (PgJSONB(..))

-- Adds the events and drops those older than the given days.
saveTrace :: Database -> Int -> [Traced] -> IO (Result ())
saveTrace database days events = do
  now <- getCurrentTime
  let oldest = addUTCTime (negate (fromIntegral days) * nominalDay) now
  transact "call_trace_unavailable" database $ do
    runInsert (insert (dbCallTrace schema) (insertExpressions
      [ Trace default_ (val_ account) (val_ at) (val_ call) (val_ event) (val_ (PgJSONB fields))
      | Traced account at call event fields <- events ]))
    runDelete (delete (dbCallTrace schema) (\old -> traceAt old <. val_ oldest))
