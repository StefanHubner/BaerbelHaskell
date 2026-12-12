module ConfigPathsSpec (spec) where

import Baerbel.Core.Config (Global(..), Settings(..), User(..), resolveSettings, setting)
import Baerbel.Runtime.ConfigPaths (validatePaths)
import Baerbel.Core.Error (failure)
import Control.Monad (void)
import Data.Aeson (Value(..), object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createFileLink, getHomeDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

pathRule :: Bool -> Value -> [Text] -> Value
pathRule existing when separate = object
  [ "key" .= ("DATA" :: Text), "when" .= when, "boolean" .= True
  , "existing" .= existing, "tilde" .= True, "pattern" .= Null, "separate" .= separate ]

configured :: Value -> [(Text, Text)] -> Settings
configured rule values = resolveSettings global (User (Map.fromList values))
  where
    sections = Map.singleton "validation" (Map.singleton "paths" (toJSON [rule]))
    global = Global Map.empty sections Map.empty Nothing

expandedPath :: Expectation
expandedPath = getHomeDirectory >>= check
  where
    check home = observed `shouldReturn` Right (Text.pack (home </> "baerbel-path-check/nonexistent"), False, False)
    settings = configured (pathRule False Null []) [("DATA", "~/baerbel-path-check/nonexistent")]
    observed = fmap inspect <$> validatePaths "/tmp/global.json" "/tmp/user.json" settings
    inspect parsed = (setting parsed "DATA", Map.member "$global" values, Map.member "$user" values)
      where values = settingsValues parsed

separatePaths :: Expectation
separatePaths = withSystemTempDirectory "baerbel-paths" $ \directory ->
  let target = directory </> "data"
      alias = directory </> "alias"
      settings = configured (pathRule True Null ["OTHER"]) [("DATA", Text.pack target), ("OTHER", Text.pack alias)]
  in sequence_
    [ writeFile target "data"
    , createFileLink target alias
    , void <$> validatePaths "/tmp/global.json" "/tmp/user.json" settings `shouldReturn` Left (failure "invalid_setting_path:DATA")
    ]

missingPath :: Expectation
missingPath = withSystemTempDirectory "baerbel-paths" $ \directory ->
  let missing = Text.pack (directory </> "missing")
      settings = configured (pathRule True Null []) [("DATA", missing)]
  in void <$> validatePaths "/tmp/global.json" "/tmp/user.json" settings `shouldReturn` Left (failure "invalid_setting_path:DATA")

conditionalPath :: Expectation
conditionalPath =
  let rules = pathRule True (String "ENABLED") []
      disabled = configured rules [("DATA", "relative/path"), ("ENABLED", "false")]
      enabled = configured rules [("DATA", "relative/path"), ("ENABLED", "true")]
  in sequence_
    [ fmap (`setting` "DATA") <$> validatePaths "/tmp/global.json" "/tmp/user.json" disabled `shouldReturn` Right "relative/path"
    , void <$> validatePaths "/tmp/global.json" "/tmp/user.json" enabled `shouldReturn` Left (failure "invalid_setting_path:DATA")
    ]

spec :: Spec
spec = describe "Configuration filesystem boundary" $ sequence_
  [ it "expands user paths without exposing comparison-only configuration keys" expandedPath
  , it "rejects distinct settings that resolve to the same file" separatePaths
  , it "rejects a missing required file" missingPath
  , it "checks path syntax only when the configured feature is active" conditionalPath
  ]
