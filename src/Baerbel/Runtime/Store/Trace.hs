{-# LANGUAGE FlexibleContexts #-}
-- The call trace: each account's call events, transcripts included.
module Baerbel.Runtime.Store.Trace (saveTrace, transcriptCalls, callTranscript) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.Logging (Traced(..), TranscriptCall(..), TranscriptLine, transcriptEvent, transcriptLines, transcriptSpeakers)
import Baerbel.Runtime.Store.Database (Database, transact)
import Baerbel.Runtime.Store.Tables
import Data.Text (Text)
import Data.Time (addUTCTime, getCurrentTime, nominalDay)
import Database.Beam ((&&.), (<.), (==.), aggregate_, all_, asc_, default_, delete, desc_, filter_, fromMaybe_, group_, in_,
  insert, insertExpressions, isJust_, min_, orderBy_, runDelete, runInsert, runSelectReturningList, select, val_)
import Database.Beam.Postgres (PgJSONB(..), (->$), (->>$), (~.), pgBoolOr, pgJsonTypeOf, pgRegex_)

-- Adds the events and drops those older than the given days.
saveTrace :: Database -> Int -> [Traced] -> IO (Result ())
saveTrace database days events = getCurrentTime >>= save . addUTCTime offset
  where
    offset = negate (fromIntegral days) * nominalDay
    save oldest = transact "call_trace_unavailable" database (append *> prune oldest)
    append = runInsert (insert (dbCallTrace schema) (insertExpressions
      [ Trace default_ (val_ account) (val_ at) (val_ call) (val_ event) (val_ (PgJSONB fields))
      | Traced account at call event fields <- events ]))
    prune oldest = runDelete (delete (dbCallTrace schema) (\old -> traceAt old <. val_ oldest))

-- Include every retained call, even if it contains only lifecycle events.
transcriptCalls :: Database -> IO (Result [TranscriptCall])
transcriptCalls database = transact "call_trace_unavailable" database (summaries <$> runSelectReturningList (select calls))
  where
    calls = orderBy_ newest (aggregate_ earliest (filter_ (isJust_ . traceCallId) (all_ (dbCallTrace schema))))
    earliest row = (group_ (traceUserId row), group_ (traceCallId row), min_ (traceAt row), fromMaybe_ (val_ False) (pgBoolOr (spoken row)))
    spoken row = traceEvent row ==. val_ transcriptEvent &&. speaker `in_` knownSpeakers &&. stringDelta &&. (delta ~. nonblank)
      where
        fields = traceFields row
        speaker = fields ->>$ val_ "speaker"
        knownSpeakers = map (val_ . fst) transcriptSpeakers
        stringDelta = pgJsonTypeOf (fields ->$ val_ "delta") ==. val_ "string"
        delta = fields ->>$ val_ "delta"
        nonblank = pgRegex_ (val_ ("[^[:space:]]" :: Text))
    newest (account, call, at, _) = (desc_ at, asc_ account, asc_ call)
    summaries rows = [TranscriptCall account call at available | (account, Just call, Just at, available) <- rows]

callTranscript :: Database -> Text -> Text -> IO (Result [TranscriptLine])
callTranscript database account call = transact "call_trace_unavailable" database (lines' <$> runSelectReturningList (select fields))
  where
    fields = traceFields <$> orderBy_ chronological (filter_ matches (all_ (dbCallTrace schema)))
    chronological row = (asc_ (traceAt row), asc_ (traceId row))
    matches row = traceUserId row ==. val_ account &&. traceCallId row ==. val_ (Just call) &&. traceEvent row ==. val_ transcriptEvent
    lines' rows = transcriptLines [value | PgJSONB value <- rows]
