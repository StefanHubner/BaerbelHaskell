module GmailSpec (spec) where

import Baerbel.Core.Error (Failure(..), failure)
import Baerbel.Runtime.Gmail (accountRequest, gmailSession)
import Baerbel.Core.HTTP (Request(..))
import Baerbel.Core.JSON (jsonOptions)
import Baerbel.Core.ProviderConfig (GmailRules)
import Data.Aeson hiding (Result)
import Data.IORef (newIORef, atomicModifyIORef', readIORef)
import Data.Either (isRight)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime(..), fromGregorian)
import GHC.Generics (Generic)
import Test.Hspec
import TestSupport (withCases, withRules)

data Reply = Reply {replyUrl :: Text, replyBody :: Value} deriving (Generic)
instance FromJSON Reply where parseJSON = genericParseJSON (jsonOptions 5)
data Case = Case
  { caseLabel :: Text, caseTool :: Text, caseArguments :: Value
  , caseResponses :: [Reply], caseExpected :: Value, caseExpectedCallCount :: Int } deriving (Generic)
instance FromJSON Case where parseJSON = genericParseJSON (jsonOptions 4)
data Rejected = Rejected {rejectedStatus :: Text, rejectedError :: Text} deriving (Generic)
instance ToJSON Rejected where toJSON = genericToJSON (jsonOptions 8)

runCase :: GmailRules -> Case -> Expectation
runCase rules fixture =
  newIORef (0 :: Int) >>= \calls ->
    let send request = response request <$ atomicModifyIORef' calls (\count -> (count + 1, ()))
        durable _ _ _ action = action
        now = UTCTime (fromGregorian 2026 10 15) 28800
        executeTool execute = execute (caseTool fixture) (caseArguments fixture) "fixture"
        result = gmailSession rules send durable (pure now) >>= executeTool
    in sequence_
      [ either rejected id <$> result `shouldReturn` caseExpected fixture
      , readIORef calls `shouldReturn` caseExpectedCallCount fixture
      ]
  where
    rejected issue = toJSON (Rejected (failureStatus issue) (failureCode issue))
    response request = maybe (Left (failure "unexpected_request")) (Right . replyBody) (find ((== requestUrl request) . replyUrl) (caseResponses fixture))

failureStatus :: Failure -> Text
failureStatus issue
  | failureUncertain issue = "unknown"
  | otherwise = "error"

cachedAddress :: [Case] -> GmailRules -> Expectation
cachedAddress cases rules = case (find (named "send returns validated provider receipt") cases, find (named "reply uses one recipient and original thread") cases) of
  (Just sendCase, Just replyCase) -> newIORef (0 :: Int) >>= run sendCase replyCase
  _ -> expectationFailure "Missing Gmail mutation fixtures"
  where
    named name fixture = caseLabel fixture == name
    run sendCase replyCase attempts = (gmailSession rules send durable (pure now) >>= checkSession) *> (readIORef attempts `shouldReturn` 2)
      where
        durable _ _ _ action = action
        now = UTCTime (fromGregorian 2026 10 15) 28800
        replies = caseResponses sendCase ++ caseResponses replyCase
        send request
          | requestUrl request == requestUrl (accountRequest rules) = atomicModifyIORef' attempts retry
          | otherwise = pure (maybe (Left (failure "unexpected_request")) (Right . replyBody) (find ((== requestUrl request) . replyUrl) replies))
        retry count = (count + 1, if count == 0 then Left (failure "profile_unavailable") else Right (object ["emailAddress" .= ("owner@example.test" :: Text)]))
        checkSession execute = (profile `shouldReturn` Left (failure "profile_unavailable")) *> success profile *>
          success (runCaseTool sendCase) *> success (runCaseTool replyCase)
          where
            profile = execute "gmail_profile" (object []) "profile"
            runCaseTool fixture = execute (caseTool fixture) (caseArguments fixture) "fixture"
            success action = action >>= (`shouldSatisfy` isRight)

spec :: Spec
spec = describe "Gmail tool equivalence" $
  withCases "gmail_fixtures" "gmail-tools.json" $ \cases -> it "retries the first profile failure and shares the validated address across mutations"
      (withRules "gmail" (cachedAddress cases)) *> mapM_ fixtureExample cases
  where fixtureExample fixture = it (Text.unpack (caseLabel fixture)) (withRules "gmail" (`runCase` fixture))
