{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Windguru (module Baerbel.Core.Windguru, windguru) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.HTTP (httpTimeoutSeconds, Request(requestQuery, requestUrl))
import Baerbel.Core.ProviderConfig ( WindguruRules(..) )
import Baerbel.Core.Windguru
import Baerbel.Runtime.Cache ( memoize )
import Baerbel.Runtime.Effects (monotonicSeconds, Run, within)
import Baerbel.Runtime.Port.HTTP ( Send, requestJSON )
import Baerbel.Runtime.Provider ( Execute, boundedMap )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson hiding (Result, pairs)
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
import Data.Time ( UTCTime )
import System.Timeout ( timeout )
import qualified Data.Text as Text

type TimedSend = Request -> IO (Result (Received Value))

getForecast :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> ForecastQuery -> IO (Result Value)
getForecast rules send clock local query = runExceptT $ do
  found <- ExceptT (readSpot rules send (querySpot query))
  raw <- except (availableModel model (receivedValue found))
  response <- fetch send wire
  now <- lift clock
  let window = queryWindow query
      start = fromMaybe now (windowStart window)
  normalized <- except (normalizeReceived rules local now raw model start (windowHours window) response)
  pure (toJSON normalized)
  where
    model = queryModel query
    wire = forecastRequest rules (querySpot query) model

fetch :: FromJSON a => TimedSend -> Request -> Run (Received a)
fetch send wire = ExceptT (send wire) >>= except . decodeReceived "windguru_invalid_response"

readSpot :: WindguruRules -> TimedSend -> Int -> IO (Result (Received RawSpot))
readSpot rules send ident = runExceptT (fetch send wire >>= except . getSpot rules ident)
  where wire = request rules "forecast_spot" [("id_spot", Text.pack (show ident))]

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
forecastSet rules send clock local readSaved window = runExceptT $ do
  deadline <- lift (newDeadline (httpTimeoutSeconds (windguruHttp rules)))
  saved <- ExceptT (fromMaybe overdue <$> beforeDeadline deadline readSaved)
  spots <- except (parseSpots rules saved)
  ExceptT (loadSpots rules send clock local deadline window spots)

overdue :: Result a
overdue = Left (failure "windguru_timeout")

loadSpots :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> Window -> [Int] -> IO (Result Value)
loadSpots rules send clock local deadline window idents = runExceptT $ do
  spots <- ExceptT (maybe overdue sequenceA <$> beforeDeadline deadline reading)
  now <- lift clock
  let start = fromMaybe now (windowStart window)
      raw = map receivedValue spots
  ExceptT (spotMembers rules send clock local deadline start (windowHours window) raw)
  where reading = boundedMap (windguruSetConcurrency rules) (readSpot rules send) idents

spotMembers :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> UTCTime -> Int -> [RawSpot] -> IO (Result Value)
spotMembers rules send clock local deadline start hours spots = do
  let (selected, capped) = spotPairs rules spots
  results <- boundedMap (windguruSetConcurrency rules) (fetchMember rules send clock local deadline start hours) selected
  let ended = any fst results
  pure (finishSet rules start hours capped ended (map snd results))

fetchMember :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> UTCTime -> Int -> SelectedPair -> IO (Bool, Either FailedForecast Forecast)
fetchMember rules send clock local deadline start hours selected@(raw, model) = do
  response <- beforeDeadline deadline (runExceptT (fetch send (planMember rules selected)))
  now <- clock
  pure (memberResult rules local now raw model start hours response)

windguru :: WindguruRules -> Send -> IO UTCTime -> LocalZone -> IO (Result Text) -> IO Execute
windguru rules send clock local readSet = do
  cached <- memoize (windguruCacheEntries rules) (windguruCacheSeconds rules) key retrieve
  pure (execute rules cached clock local readSet)
  where
    key requestValue = (requestUrl requestValue, requestQuery requestValue)
    retrieve requestValue = runExceptT $ do
      value <- ExceptT (requestJSON send requestValue apiResult)
      lift (Received value <$> clock)

execute :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> IO (Result Text) -> Execute
execute rules send clock local readSet name arguments _ = runExceptT (except (parseRequest rules name arguments) >>= ExceptT . run)
  where
    run (SearchSpots args) = bounded (runExceptT (findSpots args))
    run (SpotMetadata ident) = bounded (runExceptT (catalog ident))
    run (SpotForecast query) = bounded (getForecast rules send clock local query)
    run (SavedForecasts window) = forecastSet rules send clock local readSet window
    findSpots args = do
      let wire = request rules "search_spots" [("search", argQuery args)]
      spots <- fetch send wire
      toJSON <$> except (search rules args spots)
    catalog ident = do
      let wire = request rules "model_info_full" []
      found <- ExceptT (readSpot rules send ident)
      models <- lift (runExceptT (fetch send wire))
      pure (toJSON (metadata rules local models found))
    bounded = within deadline micros
    deadline = failure "windguru_timeout"
    micros = secondsToMicros (httpTimeoutSeconds (windguruHttp rules))
