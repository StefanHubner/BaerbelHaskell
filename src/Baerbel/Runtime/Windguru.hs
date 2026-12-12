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
getForecast rules send clock local query = runExceptT (spotInfo >>= readModel)
  where
    model = queryModel query
    window = queryWindow query
    wire = forecastRequest rules (querySpot query) model
    spotInfo = ExceptT (readSpot rules send (querySpot query)) >>= except . availableModel model . receivedValue
    readModel raw = (normalize raw <$> fetch send wire <*> lift clock) >>= except
    normalize raw response now = toJSON <$> normalizeReceived rules local now raw model start (windowHours window) response
      where start = fromMaybe now (windowStart window)

fetch :: FromJSON a => TimedSend -> Request -> Run (Received a)
fetch send wire = ExceptT (send wire) >>= except . decodeReceived "windguru_invalid_response"

readSpot :: WindguruRules -> TimedSend -> Int -> IO (Result (Received RawSpot))
readSpot rules send ident = runExceptT (fetch send wire >>= except . getSpot rules ident)
  where wire = request rules "forecast_spot" [("id_spot", Text.pack (show ident))]

newDeadline :: Int -> IO Deadline
newDeadline seconds = deadline <$> monotonicSeconds
  where deadline now = Deadline (now + fromIntegral seconds)

beforeDeadline :: Deadline -> IO a -> IO (Maybe a)
beforeDeadline (Deadline end) action = monotonicSeconds >>= run
  where
    run now = timeout micros action
      where micros = secondsToMicros (max 0 (end - now))

-- The saved spots, each with every set model it offers, within one deadline that includes reading the saved entry.
forecastSet :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> IO (Result Text) -> Window -> IO (Result Value)
forecastSet rules send clock local readSaved window = newDeadline seconds >>= load
  where
    seconds = httpTimeoutSeconds (windguruHttp rules)
    load deadline = runExceptT (saved >>= except . parseSpots rules >>= ExceptT . loadSpots rules send clock local deadline window)
      where saved = ExceptT (fromMaybe overdue <$> beforeDeadline deadline readSaved)

overdue :: Result a
overdue = Left (failure "windguru_timeout")

loadSpots :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> Window -> [Int] -> IO (Result Value)
loadSpots rules send clock local deadline window idents = runExceptT (spots >>= load)
  where
    reading = boundedMap (windguruSetConcurrency rules) (readSpot rules send) idents
    spots = ExceptT (maybe overdue sequenceA <$> beforeDeadline deadline reading)
    load found = lift clock >>= ExceptT . members (map receivedValue found)
    members raw now = spotMembers rules send clock local deadline start (windowHours window) raw
      where start = fromMaybe now (windowStart window)

spotMembers :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> UTCTime -> Int -> [RawSpot] -> IO (Result Value)
spotMembers rules send clock local deadline start hours spots =
  finishSet rules start hours (length eligible) <$> boundedMap (windguruSetConcurrency rules) fetchSelected selected
  where
    eligible = spotPairs rules spots
    selected = take (windguruMaximumSetPairs rules) eligible
    fetchSelected = fetchMember rules send clock local deadline start hours

fetchMember :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> Deadline -> UTCTime -> Int -> SelectedPair -> IO (Bool, Either FailedForecast Forecast)
fetchMember rules send clock local deadline start hours selected@(raw, model) = classify <$> response <*> clock
  where
    wire = planMember rules selected
    response = beforeDeadline deadline (runExceptT (fetch send wire))
    classify received now = memberResult rules local now raw model start hours received

windguru :: WindguruRules -> Send -> IO UTCTime -> LocalZone -> IO (Result Text) -> IO Execute
windguru rules send clock local readSet = bind <$> memoize (windguruCacheEntries rules) (windguruCacheSeconds rules) key retrieve
  where
    bind cached = execute rules cached clock local readSet
    key wire = (requestUrl wire, requestQuery wire)
    retrieve wire = runExceptT (Received <$> ExceptT (requestJSON send wire apiResult) <*> lift clock)

execute :: WindguruRules -> TimedSend -> IO UTCTime -> LocalZone -> IO (Result Text) -> Execute
execute rules send clock local readSet name arguments _ = runExceptT (except (parseRequest rules name arguments) >>= ExceptT . run)
  where
    run (SearchSpots args) = bounded (runExceptT (findSpots args))
    run (SpotMetadata ident) = bounded (runExceptT (catalog ident))
    run (SpotForecast query) = bounded (getForecast rules send clock local query)
    run (SavedForecasts window) = forecastSet rules send clock local readSet window
    findSpots args = fetch send wire >>= except . fmap toJSON . search rules args
      where wire = request rules "search_spots" [("search", argQuery args)]
    catalog ident = render <$> ExceptT (readSpot rules send ident) <*> lift models
      where
        wire = request rules "model_info_full" []
        models = runExceptT (fetch send wire)
        render found catalogResult = toJSON (metadata rules local catalogResult found)

    bounded = within deadline micros
    deadline = failure "windguru_timeout"
    micros = secondsToMicros (httpTimeoutSeconds (windguruHttp rules))
