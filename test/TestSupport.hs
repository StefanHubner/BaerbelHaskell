module TestSupport (withCases, fixture, examplesFrom, expectResult, withRule, withRules, withSection, withMailDomain, withSettings, withLocalSettings, withGlobal, required, settingsCall) where

import Baerbel.Core.Accounts (accountConfig)
import Baerbel.Core.Call (Call, accountCall, parseCallRules)
import Baerbel.Core.Config (Global, Settings, User(..), resolveSettings, rule, ruleSection, setting)
import Baerbel.Core.Error (Result)
import Data.Aeson (FromJSON, eitherDecodeFileStrict')
import Baerbel.Runtime.Config (loadGlobal, loadSettings)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Test.Hspec (Expectation, Spec, it, runIO, expectationFailure)
import Baerbel.Core.JSON (decodeBytes)
import qualified Data.ByteString as Bytes

withCases :: FromJSON a => Text -> FilePath -> ([a] -> Spec) -> Spec
withCases label file examples = runIO load >>= either missing examples
  where
    load = decodeBytes label <$> Bytes.readFile ("test/fixtures/" <> file)
    missing issue = it "loads baseline fixtures" (expectationFailure (show issue))

fixture :: FromJSON a => FilePath -> (a -> Expectation) -> Expectation
fixture path action = eitherDecodeFileStrict' path >>= either expectationFailure action

examplesFrom :: FromJSON a => FilePath -> (a -> Expectation) -> Expectation
examplesFrom path check = cases path (mapM_ check)
  where
    cases :: FromJSON b => FilePath -> ([b] -> Expectation) -> Expectation
    cases = fixture

expectResult :: (a -> Expectation) -> Result a -> Expectation
expectResult = either (expectationFailure . show)

withGlobal :: (Global -> Expectation) -> Expectation
withGlobal run = loadGlobal "config/global.yaml" >>= expectResult run

withSettings :: (Settings -> Expectation) -> Expectation
withSettings run = withGlobal (run . (`resolveSettings` User Map.empty))

withLocalSettings :: (Settings -> Expectation) -> Expectation
withLocalSettings run = loadSettings "config/global.yaml" "test/fixtures/local-user.json" >>= expectResult run

withRule :: FromJSON a => Text -> Text -> (a -> Expectation) -> Expectation
withRule section key run = withSettings (\settings -> expectResult run (rule settings section key))

-- The configured mail domain: tests take it from the configuration, never spell one out.
withMailDomain :: (Text -> Expectation) -> Expectation
withMailDomain run = withSettings (run . (`setting` "BAERBEL_MAIL_DOMAIN"))

withSection :: FromJSON a => Text -> (a -> Expectation) -> Expectation
withSection section run = withSettings (expectResult run . (`ruleSection` section))

withRules :: FromJSON a => Text -> (a -> Expectation) -> Expectation
withRules = withRule "providers"

-- A parse the test relies on; evaluated lazily, so a test that never reaches it needs none.
required :: Result a -> a
required = either (error . show) id

-- One account's call from its complete settings: the rules and the account record
-- that production parses from the installation and the database.
-- A call for an account whose own number is a UK one.
settingsCall :: Settings -> Result Call
settingsCall settings = accountCall <$> parseCallRules settings <*> accountConfig "44" settings
