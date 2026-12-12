{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Maps (module Baerbel.Core.Maps, maps) where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.JSON ( decodeValue )
import Baerbel.Core.MapTypes ( Place )
import Baerbel.Core.Maps
import Baerbel.Core.ProviderConfig ( MapsRules(..), RouteRules )
import Baerbel.Runtime.Concurrent ( stateMVar )
import Baerbel.Runtime.Effects (Run)
import Baerbel.Runtime.Port.HTTP ( Send, requestJSON )
import Baerbel.Runtime.MapsRoute ( route )
import Baerbel.Runtime.Provider ( Execute )
import Baerbel.Runtime.Random (randomBytes)
import Control.Concurrent.MVar ( MVar, newMVar, readMVar )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson hiding (Result)
import Data.Text ( Text )
import Data.Time ( UTCTime )
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text

type Places = MVar MapState

saveCandidate :: MapsRules -> Places -> (Place, Candidate) -> IO Candidate
saveCandidate rules places candidate = randomBytes (mapsReferenceBytes rules) >>= save
  where save bytes = stateMVar places (cacheCandidate rules bytes candidate)

lookupArea :: MapsRules -> (Text -> Text) -> Send -> Places -> Text -> IO (Result AreaResolution)
lookupArea rules redact send state text = readMVar state >>= maybe fetch cached . Map.lookup key . fst . storedAreas
  where
    key = Text.toCaseFold text
    cached = pure . Right . ResolvedArea
    request = geocodeRequest rules text
    fetch = runExceptT (ExceptT (requestJSON send request geocode) >>= resolve)
    resolve response = except (resolveArea rules redact response) >>= ExceptT . remember
    remember result@(ResolvedArea value) = stateMVar state (cacheArea rules key value result)
    remember result = pure (Right result)

findPlace :: MapsRules -> (Text -> Text) -> Send -> Places -> FindArgs -> IO (Result Value)
findPlace rules redact send places args = case planFind rules args of
  Left issue -> pure (Left issue)
  Right (FindContext result) -> pure (Right (toJSON result))
  Right (FindQuery area query) -> lookupArea rules redact send places area >>= either (pure . Left) search
    where search = searchArea rules redact send places query

searchArea :: MapsRules -> (Text -> Text) -> Send -> Places -> Text -> AreaResolution -> IO (Result Value)
searchArea rules _ _ _ _ (AreaChoices candidates) = pure (Right (toJSON result))
  where result = NeedsContext "error" "needs_context" (mapsAreaPrompt rules) (Just candidates)
searchArea rules redact send places query (ResolvedArea area) = runExceptT $
  ExceptT (requestJSON send request (decodeValue "maps_invalid_place_response"))
    >>= except . placeCandidates rules redact
    >>= maybe geocoded pure
    >>= lift . savePlaces rules redact places area
  where
    request = searchRequest rules query area
    fallback = geocodeRequest rules query
    geocoded = ExceptT (requestJSON send fallback geocode) >>= except . geocodeCandidates rules redact

savePlaces :: MapsRules -> (Text -> Text) -> Places -> Geocode -> (Bool, [(Place, Candidate)]) -> IO Value
savePlaces rules redact places area (more, candidates) =
  toJSON . findResult rules redact area more <$> traverse (saveCandidate rules places) candidates

maps :: MapsRules -> RouteRules -> (Text -> Text) -> Send -> Bool -> IO UTCTime -> IO Execute
maps rules routeRules redact send elevation clock = execute rules routeRules redact sender elevation clock <$> newMVar initial
  where
    initial = MapState (Map.empty, []) (Map.empty, [])
    sender = apiSend rules send

execute :: MapsRules -> RouteRules -> (Text -> Text) -> Send -> Bool -> IO UTCTime -> Places -> Execute
execute rules routeRules redact send elevation clock places name arguments _ = runExceptT $ case name of
  "maps_find_place" -> decoded >>= ExceptT . findPlace rules redact send places
  "maps_place_details" -> decoded >>= details
  "maps_route" -> decoded >>= directions
  _ -> except (Left (failure "maps_unsupported_tool"))
  where
    decoded :: FromJSON a => Run a
    decoded = except (decodeValue "maps_invalid_arguments" arguments)
    resolved reference = ExceptT (lookupPlace <$> readMVar places)
      where lookupPlace state = resolvePlace (fst (storedPlaces state)) reference
    details args = resolved reference >>= fetch
      where
        reference = detailsPlaceRef args
        fetch place = ExceptT (requestJSON send (detailsRequest rules place) parsePlace) >>= render place
        parsePlace = decodeValue "maps_invalid_place_response"
        render place response = ExceptT (summarize <$> clock)
          where summarize now = placeDetails rules redact now reference place response
    directions args = endpoints >>= ExceptT . uncurry (route routeRules send elevation)
      where endpoints = (,) <$> resolved (routeOriginRef args) <*> resolved (routeDestinationRef args)

apiSend :: MapsRules -> Send -> Send
apiSend rules send request = requestJSON send request (apiResponse rules)
