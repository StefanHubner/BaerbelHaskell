{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Windguru (module Baerbel.Core.Windguru, windguru) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.HTTP ( Request(requestQuery, requestUrl) )
import Baerbel.Core.ProviderConfig ( WindguruRules(..) )
import Baerbel.Core.Windguru
import Baerbel.Runtime.Cache ( memoize )
import Baerbel.Runtime.Effects
    ( continue, mapResult, within, monotonicSeconds )
import Baerbel.Runtime.HTTP ( Send, requestJSON )
import Baerbel.Runtime.Provider ( Execute, boundedMap )
import Data.Aeson hiding (Result, pairs)
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
import Data.Time ( UTCTime )
import System.Timeout ( timeout )
import qualified Data.Text as Text

type TimedSend = Request -> IO (Result (Received Value))

getForecast :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> ForecastQuery -> IO (Result Value)
getForecast rules send clock local query = do
  spotResponse <- readSpot rules send (querySpot query)
  let selected = spotResponse >>= availableModel (queryModel query) . receivedValue
  continue retrieve selected
  where
    retrieve raw = do
      let wire = forecastRequest rules (querySpot query) (queryModel query)
      response <- mapResult (decodeReceived "windguru_invalid_response") (send wire)
      now <- clock
      let window = queryWindow query
          start = fromMaybe now (windowStart window)
          normalized = response >>= normalizeReceived rules local now raw (queryModel query) start (windowHours window)
      pure (fmap toJSON normalized)

readSpot :: WindguruRules -> TimedSend -> Int -> IO (Result (Received RawSpot))
readSpot rules send ident = do
  let wire = request rules "forecast_spot" [("id_spot", Text.pack (show ident))]
  response <- mapResult (decodeReceived "windguru_invalid_response") (send wire)
  pure (response >>= getSpot rules ident)

newDeadline :: Int -> IO Deadline
newDeadline seconds = do
  now <- monotonicSeconds
  let end = now + fromIntegral seconds
  pure (Deadline end)

beforeDeadline :: Deadline -> IO a -> IO (Maybe a)
beforeDeadline (Deadline end) action = do
  now <- monotonicSeconds
  let remaining = max 0 (end - now)
      micros = secondsToMicros remaining
  timeout micros action

-- The saved spots, each with every set model it offers, within one deadline that includes reading the saved entry.
forecastSet :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> IO (Result Text) -> Window -> IO (Result Value)
forecastSet rules send clock local readSaved window = do
  deadline <- newDeadline (windguruHttpTimeout rules)
  saved <- beforeDeadline deadline readSaved
  let selected = fromMaybe (Left (failure "windguru_timeout")) saved >>= parseSpots rules
  continue (loadSpots rules send clock local deadline window) selected

loadSpots :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> Window -> [Int] -> IO (Result Value)
loadSpots rules send clock local deadline window idents = do
  spots <- beforeDeadline deadline (boundedMap (windguruSetConcurrency rules) (readSpot rules send) idents)
  now <- clock
  let loaded = maybe (Left (failure "windguru_timeout")) sequenceA spots
      start = fromMaybe now (windowStart window)
  continue (spotMembers rules send clock local deadline start (windowHours window) . map receivedValue) loaded

spotMembers :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> UTCTime -> Int -> [RawSpot] -> IO (Result Value)
spotMembers rules send clock local deadline start hours spots = do
  let (selected, capped) = spotPairs rules spots
  results <- boundedMap (windguruSetConcurrency rules) (fetchMember rules send clock local deadline start hours) selected
  let ended = any fst results
  pure (finishSet rules start hours capped ended (map snd results))

fetchMember :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> UTCTime -> Int -> SelectedPair -> IO (Bool, Either FailedForecast Forecast)
fetchMember rules send clock local deadline start hours selected@(raw, model) = do
  response <- beforeDeadline deadline (mapResult (decodeReceived "windguru_invalid_response") (send (planMember rules selected)))
  now <- clock
  pure (memberResult rules local now raw model start hours response)

windguru :: WindguruRules -> Send -> IO UTCTime -> LocalZone -> IO (Result Text) -> IO Execute
windguru rules send clock local readSet = do
  cached <- memoize (windguruCacheEntries rules) (windguruCacheSeconds rules) key retrieve
  pure (execute rules cached clock local readSet)
  where
    key requestValue = (requestUrl requestValue, requestQuery requestValue)
    retrieve requestValue = do
      response <- requestJSON send requestValue apiResult
      continue timestamp response
    timestamp value = Right . Received value <$> clock

execute :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> IO (Result Text) -> Execute
execute rules send clock local readSet name arguments _ = continue run (parseRequest rules name arguments)
  where
    run (SearchSpots args) = bounded $ do
      let wire = request rules "search_spots" [("search", argQuery args)]
      response <- mapResult (decodeReceived "windguru_invalid_response") (send wire)
      pure (fmap toJSON (response >>= search rules args))
    run (SpotMetadata ident) = bounded (readSpot rules send ident >>= continue catalog)
    run (SpotForecast query) = bounded (getForecast rules send clock local query)
    run (SavedForecasts window) = forecastSet rules send clock local readSet window
    catalog value = do
      let wire = request rules "model_info_full" []
      models <- mapResult (decodeReceived "windguru_invalid_response") (send wire)
      pure (Right (toJSON (metadata rules local models value)))
    bounded = within deadline micros
    deadline = failure "windguru_timeout"
    micros = secondsToMicros (windguruHttpTimeout rules)
