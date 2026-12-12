module Baerbel.Runtime.Config
  ( Global (..), User (..), Settings (..), loadSettings, loadGlobal, readGlobal, readConfig, resolveSettings
  , mergeConfig, portalPort, setting, integerSetting, numericSetting, booleanSetting, toolDefinitions, rule, ruleSection
  ) where

import Data.Bifunctor (first)
import Baerbel.Core.Config
    ( Settings(..),
      User(..),
      Global(..),
      resolveSettings,
      withPhoneNumbers,
      withInstructions,
      withLanguageInstructions,
      languageIds,
      baseLanguage,
      withToolSettings,
      Installation,
      releaseInstallation,
      setting,
      integerSetting,
      numericSetting,
      booleanSetting,
      toolDefinitions,
      rule,
      ruleSection )
import Baerbel.Core.Error (failure)
import Baerbel.Core.JSON ( decodeBytes )
import Baerbel.Runtime.Error ( Result, ioResult )
import Baerbel.Runtime.Storage (atomicWrite)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson (FromJSON, object, (.=))
import Data.Char (isSpace)
import Data.Maybe (catMaybes)
import Data.Text (Text, unpack)
import qualified Data.Yaml as Yaml (decodeEither', encode)
import System.Directory (doesFileExist)
import System.FilePath (replaceFileName, takeDirectory, (</>))
import qualified Data.ByteString as BS ( ByteString, readFile )
import qualified Data.ByteString.Char8 as BS8 ( dropWhileEnd )

-- Shared settings with one environment file ({"environment": {...}}), for the live checks.
loadSettings :: FilePath -> FilePath -> IO (Result Settings)
loadSettings globalPath userPath = combine <$> loadGlobal globalPath <*> readConfig "user_config" userPath
  where combine global user = resolveSettings <$> global <*> user

loadGlobal :: FilePath -> IO (Result Global)
loadGlobal path = combine <$> readGlobal path <*> readConfig "phone_config" phonePath
  where
    phonePath = replaceFileName path "phone-numbers.json"
    combine global phones = withPhoneNumbers <$> phones <*> global

readGlobal :: FilePath -> IO (Result Global)
readGlobal path = runExceptT (ExceptT (readYaml "global_config" path) >>= configure)
  where
    configure global = except (baseLanguage global) >>= assemble global
    assemble global base = (withToolSettings <$> instructions <*> tools) >>= translate base
      where
        instructions = withInstructions global <$> ExceptT (readYaml "instructions" (instructionPath base))
        tools = traverse (ExceptT . readProvider) providers
    translate base assembled = applyLanguages assembled <$> traverse (ExceptT . loadLanguage) languages
      where languages = filter (/= base) (languageIds assembled)

    instructionPath code = takeDirectory path </> "instructions" </> (unpack code <> ".yaml")
    providers = ["assistant", "google", "windguru", "mail"]
    readProvider name = readYaml "tool_config" (toolDirectory </> (name <> ".yaml"))
    toolDirectory = takeDirectory path </> "tools"
    loadLanguage code = doesFileExist languagePath >>= readPresent
      where
        languagePath = instructionPath code
        readPresent True = fmap (Just . (,) code) <$> readYaml "language_instructions" languagePath
        readPresent False = pure (Right Nothing)

    applyLanguages base present = foldr apply base (catMaybes present)
    apply (code, content) acc = withLanguageInstructions code acc content

-- The release's global configuration followed by the installed installation block.
mergeConfig :: FilePath -> FilePath -> FilePath -> IO (Result ())
mergeConfig release installed target = runExceptT (merged >>= except >>= ExceptT . atomicWrite target)
  where
    merged = merge <$> template <*> previous
    template = ExceptT (ioResult "global_config_unavailable" (BS.readFile release))
    previous = ExceptT (readYaml "installed_config" installed)
    merge bytes old = withInstallation bytes <$> (decodeYaml "global_config_invalid" bytes >>= apply)
      where apply current = releaseInstallation current old

withInstallation :: BS.ByteString -> Installation -> BS.ByteString
withInstallation template installation = BS8.dropWhileEnd isSpace template <> "\n\n" <> block
  where block = Yaml.encode (object ["installation" .= installation])

-- The portal's listening port, for the deployment's readiness check.
portalPort :: FilePath -> IO (Result Int)
portalPort path = (>>= port) <$> readGlobal path
  where port global = rule (resolveSettings global (User mempty)) "portal" "port"

readYaml :: FromJSON a => Text -> FilePath -> IO (Result a)
readYaml name = readWith name decodeYaml

decodeYaml :: FromJSON a => Text -> BS.ByteString -> Result a
decodeYaml code = first (const (failure code)) . Yaml.decodeEither'

readConfig :: FromJSON a => Text -> FilePath -> IO (Result a)
readConfig name = readWith name decodeBytes

readWith :: Text -> (Text -> BS.ByteString -> Result a) -> FilePath -> IO (Result a)
readWith name decode path = (>>= decode invalid) <$> ioResult unavailable (BS.readFile path)
  where
    unavailable = name <> "_unavailable"
    invalid = name <> "_invalid"
