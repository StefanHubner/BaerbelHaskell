module TestSupport (withRule, withRules, withSection, withMailDomain, withSettings, withGlobal, required, settingsCall) where

import Baerbel.Core.Accounts (accountConfig)
import Baerbel.Core.Call (Call, accountCall, parseCallRules)
import Baerbel.Core.Config (Global, Settings, User(..), resolveSettings, rule, ruleSection, setting)
import Baerbel.Core.Error (Result)
import Data.Aeson (FromJSON)
import Baerbel.Runtime.Config (loadGlobal)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Test.Hspec (Expectation, expectationFailure)

withGlobal :: (Global -> Expectation) -> Expectation
withGlobal run = loadGlobal "config/global.yaml" >>= either (expectationFailure . show) run

withSettings :: (Settings -> Expectation) -> Expectation
withSettings run = withGlobal (run . (`resolveSettings` User Map.empty))

withRule :: FromJSON a => Text -> Text -> (a -> Expectation) -> Expectation
withRule section key run = withSettings (\settings -> either (expectationFailure . show) run (rule settings section key))

-- The configured mail domain: tests take it from the configuration, never spell one out.
withMailDomain :: (Text -> Expectation) -> Expectation
withMailDomain run = withSettings (run . (`setting` "BAERBEL_MAIL_DOMAIN"))

withSection :: FromJSON a => Text -> (a -> Expectation) -> Expectation
withSection section run = withSettings (either (expectationFailure . show) run . (`ruleSection` section))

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
