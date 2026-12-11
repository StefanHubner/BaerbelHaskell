{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Maps (module Baerbel.Core.Maps, maps) where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.JSON ( decodeValue )
import Baerbel.Core.MapTypes ( Place )
import Baerbel.Core.Maps
import Baerbel.Core.ProviderConfig ( MapsRules(..), RouteRules )
import Baerbel.Runtime.Concurrent ( stateMVar )
import Baerbel.Runtime.Effects (Run)
import Baerbel.Runtime.HTTP ( Send, requestJSON )
import Baerbel.Runtime.MapsRoute ( route )
import Baerbel.Runtime.Provider ( Execute )
import Control.Concurrent.MVar ( MVar, newMVar, readMVar )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Crypto.Random ( getRandomBytes )
import Data.Aeson hiding (Result)
import Data.ByteString ( ByteString )
import Data.Text ( Text )
import Data.Time ( UTCTime )
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text

type Places = MVar MapState

saveCandidate :: MapsRules -> Places -> (Place, Candidate) -> IO Candidate
saveCandidate rules places candidate = do
  bytes <- getRandomBytes (mapsReferenceBytes rules) :: IO ByteString
  stateMVar places (cacheCandidate rules bytes candidate)

lookupArea :: MapsRules -> (Text -> Text) -> Send -> Places -> Text -> IO (Result AreaResolution)
lookupArea rules redact send state text = do
  current <- readMVar state
  case Map.lookup key (fst (storedAreas current)) of
    Just value -> pure (Right (ResolvedArea value))
    Nothing -> runExceptT $ do
      let request = geocodeRequest rules text
      response <- ExceptT (requestJSON send request geocode)
      area <- except (resolveArea rules redact response)
      ExceptT (remember area)
  where
    key = Text.toCaseFold text
    remember result@(ResolvedArea value) = stateMVar state (cacheArea rules key value result)
    remember result = pure (Right result)

findPlace :: MapsRules -> (Text -> Text) -> Send -> Places -> FindArgs -> IO (Result Value)
findPlace rules redact send places args = case planFind rules args of
  Left issue -> pure (Left issue)
  Right (FindContext result) -> pure (Right (toJSON result))
  Right (FindQuery area query) -> runExceptT $ do
    found <- ExceptT (lookupArea rules redact send places area)
    ExceptT (searchArea rules redact send places query found)

searchArea :: MapsRules -> (Text -> Text) -> Send -> Places -> Text -> AreaResolution -> IO (Result Value)
searchArea rules _ _ _ _ (AreaChoices candidates) = pure (Right (toJSON result))
  where result = NeedsContext "error" "needs_context" (mapsAreaPrompt rules) (Just candidates)
searchArea rules redact send places query (ResolvedArea area) = runExceptT $ do
  response <- ExceptT (requestJSON send request (decodeValue "maps_invalid_place_response"))
  found <- except (placeCandidates rules redact response)
  candidates <- maybe geocoded pure found
  ExceptT (savePlaces rules redact places area candidates)
  where
    request = searchRequest rules query area
    fallback = geocodeRequest rules query
    geocoded = ExceptT (requestJSON send fallback geocode) >>= except . geocodeCandidates rules redact

savePlaces :: MapsRules -> (Text -> Text) -> Places -> Geocode -> (Bool, [(Place, Candidate)]) -> IO (Result Value)
savePlaces rules redact places area (more, candidates) = do
  saved <- traverse (saveCandidate rules places) candidates
  pure (Right (toJSON (findResult rules redact area more saved)))

maps :: MapsRules -> RouteRules -> (Text -> Text) -> Send -> Bool -> IO UTCTime -> IO Execute
maps rules routeRules redact send elevation clock = do
  places <- newMVar (MapState (Map.empty, []) (Map.empty, []))
  pure (execute rules routeRules redact (apiSend rules send) elevation clock places)

execute :: MapsRules -> RouteRules -> (Text -> Text) -> Send -> Bool -> IO UTCTime -> Places -> Execute
execute rules routeRules redact send elevation clock places name arguments _ = runExceptT $ case name of
  "maps_find_place" -> decoded >>= ExceptT . findPlace rules redact send places
  "maps_place_details" -> decoded >>= details
  "maps_route" -> decoded >>= directions
  _ -> except (Left (failure "maps_unsupported_tool"))
  where
    decoded :: FromJSON a => Run a
    decoded = except (decodeValue "maps_invalid_arguments" arguments)
    resolved reference = do
      known <- lift (fst . storedPlaces <$> readMVar places)
      except (resolvePlace known reference)
    details args = do
      let reference = detailsPlaceRef args
      place <- resolved reference
      let request = detailsRequest rules place
      response <- ExceptT (requestJSON send request (decodeValue "maps_invalid_place_response"))
      now <- lift clock
      except (placeDetails rules redact now reference place response)
    directions args = do
      origin <- resolved (routeOriginRef args)
      destination <- resolved (routeDestinationRef args)
      ExceptT (route routeRules send elevation origin destination)


apiSend :: MapsRules -> Send -> Send
apiSend rules send request = requestJSON send request (apiResponse rules)
