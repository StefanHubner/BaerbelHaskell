{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.MapsRoute (module Baerbel.Core.MapsRoute, route) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Error ( Result )
import Baerbel.Core.HTTP (HttpPolicy(..))
import Baerbel.Core.JSON ( decodeValue )
import Baerbel.Core.MapTypes ( Place )
import Baerbel.Core.MapsRoute
import Baerbel.Core.ProviderConfig ( RouteRules(..) )
import Baerbel.Runtime.Port.HTTP ( Send, requestJSON )
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson hiding (Result, pairs)
import System.Timeout ( timeout )

route :: RouteRules -> Send -> Bool -> Place -> Place -> IO (Result Value)
route rules send elevation origin destination = runExceptT (planned >>= fetch >>= ExceptT . complete)
  where
    planned = except (routeRequest rules origin destination)
    fetch request = ExceptT (requestJSON send request parseRoute)
    parseRoute value = decodeValue "maps_invalid_route_response" value >>= normalize rules origin destination
    complete (value, path)
      | not elevation = pure (finishRoute rules value (unavailable "not_enabled", resultSteps value))
      | otherwise = case planTerrain rules path of
        TerrainUnavailable reason -> pure (finishRoute rules value (unavailable reason, pathSteps path))
        TerrainSamples samples positions spacing -> survey value path samples positions spacing
    survey value path samples positions spacing = finishRoute rules value . ground <$> timeout durationMicros fetchElevation
      where
        request = elevationRequest rules samples
        durationMicros = secondsToMicros (httpTimeoutSeconds (routeElevationHttp rules))
        fetchElevation = requestJSON send request (decodeValue "invalid_elevation_response")
        ground = terrain rules path samples positions spacing
