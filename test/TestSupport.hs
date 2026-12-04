module TestSupport (withRule, withRules, withMailDomain, withSettings, withGlobal, required) where

import Baerbel.Core.Config (Global, Settings, User(..), resolveSettings, rule, setting)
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

withRules :: FromJSON a => Text -> (a -> Expectation) -> Expectation
withRules = withRule "providers"

-- A parse the test relies on; evaluated lazily, so a test that never reaches it needs none.
required :: Result a -> a
required = either (error . show) id
