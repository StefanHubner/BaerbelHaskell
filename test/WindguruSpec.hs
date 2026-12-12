module WindguruSpec (spec) where

import Baerbel.Core.Calendar (TimeZones(..))
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.HTTP (HttpPolicy(..), Request(..))
import Baerbel.Core.JSON (decodeValue, field, jsonOptions)
import Baerbel.Core.ProviderConfig (WindguruRules(..))
import Baerbel.Core.TimeZones (timeZones)
import Baerbel.Runtime.Windguru (windguru)
import Baerbel.Core.Windguru
    ( parseStart, Numeric(..), RawSpot(..), Forecast(..), ForecastPoint(..), forecast )
import Data.Aeson hiding (Result)
import Data.Aeson.Types (Pair)
import Data.IORef (newIORef, atomicModifyIORef', readIORef, writeIORef)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime(..), fromGregorian, addUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Control.Concurrent (threadDelay)
import Control.Monad (when)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import Test.Hspec
import TestSupport (withCases, withRules)

data Reply = Reply {replyQuery :: Text, replyParameters :: Map Text Text, replyBody :: Value, replyError :: Maybe Text} deriving (Generic)
instance FromJSON Reply where parseJSON = genericParseJSON (jsonOptions 5)
data Case = Case
  { caseLabel :: Text, caseTool :: Text, caseArguments :: Value
  , caseResponses :: [Reply], caseSavedSpots :: Text, caseExpected :: Value
  , caseExpectedCallCount :: Int } deriving (Generic)
instance FromJSON Case where parseJSON = genericParseJSON (jsonOptions 4)
data Rejected = Rejected {rejectedStatus :: Text, rejectedError :: Text} deriving (Generic)
instance ToJSON Rejected where toJSON = genericToJSON (jsonOptions 8)

response :: Case -> Request -> Result Value
response fixture request = maybe (Left (failure "unexpected_request")) resolve selected
  where
    parameters = Map.fromList [(Text.decodeUtf8 key, Text.decodeUtf8 value) | (key, Just value) <- requestQuery request]
    query = Map.findWithDefault "" "q" parameters
    arguments = Map.delete "q" parameters
    selected = find (\reply -> replyQuery reply == query && replyParameters reply == arguments) (caseResponses fixture)
    resolve reply = maybe (Right (replyBody reply)) (Left . failure) (replyError reply)

fixtureTime :: UTCTime
fixtureTime = UTCTime (fromGregorian 2026 10 15) 28800

withForecast :: WindguruRules -> Case -> IO UTCTime -> Int -> ((Text -> IO (Result Value)) -> Expectation) -> Expectation
withForecast rules fixture clock expected check = newIORef (0 :: Int) >>= run
  where
    run calls = (windguru rules send clock (zonedInstant timeZones) saved >>= exercise) *> (readIORef calls `shouldReturn` expected)
      where
        send request = response fixture request <$ atomicModifyIORef' calls (\count -> (count + 1, ()))
        saved = pure (Right (caseSavedSpots fixture))
        exercise execute = check (execute (caseTool fixture) (caseArguments fixture))

runCase :: WindguruRules -> Case -> Expectation
runCase rules fixture = withForecast rules fixture (pure fixtureTime) (caseExpectedCallCount fixture) $ \execute ->
  either rejected id <$> execute "fixture" `shouldReturn` caseExpected fixture
  where rejected issue = toJSON (Rejected "error" (failureCode issue))

spec :: Spec
spec = describe "Windguru tool equivalence" $ sequence_
  [ timestampSpec
  , forecastArraySpec
  , withCases "windguru_fixtures" "windguru-tools.json" $ \cases -> sequence_
        [ mapM_ fixtureExample cases
        , it "counts eligible forecasts omitted at the configured pair cap" (withRules "windguru" (cappedBatch cases))
        , it "retains original retrieval time across cached requests" (withRules "windguru" (cachedTime cases))
        , it "keeps completed saved-spot forecasts at the shared deadline" (withRules "windguru" (partialDeadline cases))
        , it "includes the saved-spots lookup in the deadline" (withRules "windguru" (resolverDeadline cases))
        ]
  ]
  where fixtureExample fixture = it (Text.unpack (caseLabel fixture)) (withRules "windguru" (`runCase` fixture))


timestampSpec :: Spec
timestampSpec = sequence_
  [ it "accepts Python timezone-bearing timestamps with minute or second precision" $ withRules "windguru" $ \rules ->
      let expected = Right (UTCTime (fromGregorian 2026 11 26) 32400)
          examples = ["2026-11-26T09:00:00Z", "2026-11-26T09:00Z",
                      "2026-11-26T09:00+00:00", "2026-11-26 09:00:00+00:00",
                      "2026-11-26 09:00+00:00", "2026-11-26T11:30+02:30",
                      "2026-11-26 04:00-05:00"]
      in mapM_ (\value -> parseStart rules value `shouldBe` expected) examples
  , it "still rejects timestamps without an explicit timezone" $ withRules "windguru" $ \rules ->
      let invalid = ["2026-11-26", "2026-11-26T09:00", "2026-11-26 09:00:00", "invalid"]
      in mapM_ (\value -> parseStart rules value `shouldBe` Left (failure "windguru_invalid_arguments")) invalid
  ]


forecastArraySpec :: Spec
forecastArraySpec = sequence_
  [ it "ignores trailing weather readings without timestamps" $ withRules "windguru" $ \rules ->
      let fields = ["WINDSPD" .= [10, 11 :: Int], "GUST" .= [20, 21, 999 :: Int]]
          expected = [Map.fromList [("wind_knots", Just 10), ("gust_knots", Just 20)],
                      Map.fromList [("wind_knots", Just 11), ("gust_knots", Just 21)]]
      in forecastReadings rules fields `shouldBe` Right expected
  , it "ignores trailing wave readings without inventing timestamps" $ withRules "windguru" $ \rules ->
      let fields = ["HTSGW" .= [1, 2, 999 :: Int]]
          expected = map (Map.singleton "wave_height_m" . Just) [1, 2]
      in forecastReadings rules fields `shouldBe` Right expected
  , it "rejects a nonempty numeric string as a reading" $ withRules "windguru" $ \rules ->
      forecastReadings rules ["WINDSPD" .= [String "12", Null]] `shouldBe` Left (failure "windguru_invalid_response")
  , it "checks the long model name even when the short name is present" $ withRules "windguru" $ \rules ->
      let fields = ["WINDSPD" .= [1, 2 :: Int], "model_name" .= String "short", "model_longname" .= Number 12]
      in forecastReadings rules fields `shouldBe` Left (failure "windguru_invalid_response")
  , it "rejects forecast arrays missing a timestamped reading slot" $ withRules "windguru" $ \rules ->
      let fields = ["WINDSPD" .= [10 :: Int]]
      in forecastReadings rules fields `shouldBe` Left (failure "windguru_invalid_response")
  , it "retains explicit missing readings before extra trailing values" $ withRules "windguru" $ \rules ->
      let fields = ["WINDSPD" .= [Null, String "", Number 999]]
          expected = replicate 2 (Map.singleton "wind_knots" Nothing)
      in forecastReadings rules fields `shouldBe` Right expected
  ]

forecastReadings :: WindguruRules -> [Pair] -> Result [Map Text (Maybe Double)]
forecastReadings rules fields =
  map pointNumbers . outPoints <$> (decodeValue "fixture" wire >>= predict)
  where
    predict = forecast rules (zonedInstant timeZones) now location 1 now 2
    now = UTCTime (fromGregorian 2026 11 26) 0
    stamp = utcTimeToPOSIXSeconds now
    timed = ["initstamp" .= stamp, "hours" .= [0, 1 :: Int]]
    body = object (timed <> fields)
    wire = object ["id_spot" .= (1 :: Int), "id_model" .= (1 :: Int), "fcst" .= body]
    location = RawSpot (Numeric 1) Nothing Nothing 0 0 Nothing Nothing [Numeric 1] Nothing Nothing Nothing


newtype Retrieved = Retrieved {retrievedRetrievedAt :: Text} deriving (Eq, Show, Generic)
instance FromJSON Retrieved where parseJSON = genericParseJSON (jsonOptions 9)
data BatchFacts = BatchFacts
  { batchSuccessfulForecasts :: Int, batchFailedForecasts :: Int, batchDeadlineReached :: Bool } deriving (Eq, Show, Generic)
instance FromJSON BatchFacts where parseJSON = genericParseJSON (jsonOptions 5)

selectFixture :: Text -> [Case] -> (Case -> Expectation) -> Expectation
selectFixture name cases run = maybe (expectationFailure "missing timing fixture") run (find ((== name) . caseTool) cases)

cachedTime :: [Case] -> WindguruRules -> Expectation
cachedTime cases rules = selectFixture "windguru_forecast" cases run
  where
    run fixture = newIORef fixtureTime >>= \clock ->
      withForecast rules fixture (readIORef clock) 2 $ \execute ->
        let retrieved ident = (>>= decodeValue "retrieved") <$> execute ident :: IO (Result Retrieved)
            later = writeIORef clock (addUTCTime 120 fixtureTime) *> retrieved "second"
        in ((,) <$> retrieved "first" <*> later) >>= uncurry shouldBe

cappedBatch :: [Case] -> WindguruRules -> Expectation
cappedBatch cases rules = selectFixture "windguru_forecast_set" cases run
  where
    bounded = rules {windguruMaximumSetPairs = 2}
    now = pure fixtureTime
    counts value = map (`field` value) ["input_forecast_count", "forecast_count", "omitted_forecast_count", "successful_forecasts", "failed_forecasts", "truncated"]
    run fixture =
      let send = pure . response fixture
          saved = pure (Right (caseSavedSpots fixture))
          check execute = fmap counts <$> execute (caseTool fixture) (caseArguments fixture) "cap"
          expected = map Just [Number 3, Number 2, Number 1, Number 2, Number 0, Bool True]
      in (windguru bounded send now (zonedInstant timeZones) saved >>= check) `shouldReturn` Right expected

partialDeadline :: [Case] -> WindguruRules -> Expectation
partialDeadline cases rules = selectFixture "windguru_forecast_set" cases run
  where
    run fixture =
      let bounded = rules {windguruHttp = (windguruHttp rules) {httpTimeoutSeconds = 1}}
          now = pure fixtureTime
          saved = pure (Right (caseSavedSpots fixture))
          send request = delay request >> pure (response fixture request)
          exercise execute = ((,,) <$> getMonotonicTimeNSec <*> request <*> getMonotonicTimeNSec) >>= check
            where request = execute (caseTool fixture) (caseArguments fixture) "deadline"
      in windguru bounded send now (zonedInstant timeZones) saved >>= exercise
    check (first, result, lastTime) = sequence_
      [ (result >>= decodeValue "batch") `shouldBe` Right (BatchFacts 2 1 True)
      , (lastTime - first) `shouldSatisfy` (< 1800000000)
      ]
    delay request = when (lookup "id_model" (requestQuery request) == Just (Just "3")) (threadDelay 3000000)

resolverDeadline :: [Case] -> WindguruRules -> Expectation
resolverDeadline cases rules = selectFixture "windguru_forecast_set" cases run
  where
    run fixture =
      let bounded = rules {windguruHttp = (windguruHttp rules) {httpTimeoutSeconds = 1}}
          now = pure fixtureTime
          saved = threadDelay 3000000 >> pure (Right (caseSavedSpots fixture))
          send _ = pure (Left (failure "unexpected_request"))
      in windguru bounded send now (zonedInstant timeZones) saved >>= \execute ->
        execute (caseTool fixture) (caseArguments fixture) "resolver" `shouldReturn` Left (failure "windguru_timeout")
