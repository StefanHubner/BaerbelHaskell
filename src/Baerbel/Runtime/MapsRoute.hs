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
route rules send elevation origin destination = runExceptT $ do
  request <- except (routeRequest rules origin destination)
  response <- ExceptT (requestJSON send request (decodeValue "maps_invalid_route_response"))
  found <- except (normalize rules origin destination response)
  ExceptT (complete found)
  where
    complete (value, path)
      | not elevation = pure (finishRoute rules value (unavailable "not_enabled", resultSteps value))
      | otherwise = case planTerrain rules path of
        TerrainUnavailable reason -> pure (finishRoute rules value (unavailable reason, pathSteps path))
        TerrainSamples samples positions spacing -> survey value path samples positions spacing
    survey value path samples positions spacing = do
      let request = elevationRequest rules samples
          durationMicros = secondsToMicros (httpTimeoutSeconds (routeElevationHttp rules))
      response <- timeout durationMicros (requestJSON send request (decodeValue "invalid_elevation_response"))
      let ground = terrain rules path samples positions spacing response
      pure (finishRoute rules value ground)
