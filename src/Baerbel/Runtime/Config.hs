module Baerbel.Runtime.Config
  ( Global (..), User (..), Settings (..), loadSettings, loadFileSettings, loadGlobal, readGlobal, readConfig, resolveSettings
  , mergeConfig, portalPort, setting, integerSetting, numericSetting, booleanSetting, toolDefinitions, rule, ruleSection
  ) where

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
      withFileStorage,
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
import Baerbel.Runtime.Effects (continue)
import Baerbel.Runtime.Storage (atomicWrite)
import Control.Monad (join)
import Data.Aeson (FromJSON, object, (.=))
import Data.Char (isSpace)
import Data.Maybe (catMaybes)
import Data.Text (Text, unpack)
import qualified Data.Yaml as Yaml (decodeEither', encode)
import System.Directory (doesFileExist)
import System.FilePath (replaceFileName, takeDirectory, (</>))
import qualified Data.ByteString as BS ( ByteString, readFile )
import qualified Data.ByteString.Char8 as BS8 ( dropWhileEnd )

loadSettings :: FilePath -> FilePath -> IO (Result Settings)
loadSettings globalPath userPath = loadGlobal globalPath >>= continue (loadFileSettings globalPath userPath)

loadFileSettings :: FilePath -> FilePath -> Global -> IO (Result Settings)
loadFileSettings globalPath userPath global = do
  storage <- readYaml "file_storage" storagePath
  user <- readConfig "user_config" userPath
  pure (resolveSettings . withFileStorage global <$> storage <*> user)
  where
    root = takeDirectory (takeDirectory globalPath)
    storagePath = root </> "deploy" </> "file-storage.yaml"

loadGlobal :: FilePath -> IO (Result Global)
loadGlobal path = do
  global <- readGlobal path
  let phonePath = replaceFileName path "phone-numbers.json"
  phones <- readConfig "phone_config" phonePath
  pure (withPhoneNumbers <$> phones <*> global)

readGlobal :: FilePath -> IO (Result Global)
readGlobal path = do
  global <- readYaml "global_config" path
  case global >>= baseLanguage of
    Left err -> pure (Left err)
    Right base -> do
      instructions <- readYaml "instructions" (instructionPath base)
      tools <- traverse readProvider providers
      case withToolSettings <$> (withInstructions <$> global <*> instructions) <*> sequenceA tools of
        Left err -> pure (Left err)
        Right assembled -> fmap (applyLanguages assembled) . sequenceA
          <$> traverse loadLanguage (filter (/= base) (languageIds assembled))
  where
    instructionPath code = takeDirectory path </> "instructions" </> (unpack code <> ".yaml")
    providers = ["assistant", "google", "windguru", "mail"]
    readProvider name = readYaml "tool_config" (toolDirectory </> (name <> ".yaml"))
    toolDirectory = takeDirectory path </> "tools"
    loadLanguage code = do
      let languagePath = instructionPath code
      present <- doesFileExist languagePath
      if present
        then fmap (fmap (Just . (,) code)) (readYaml "language_instructions" languagePath)
        else pure (Right Nothing)
    applyLanguages base present = foldr apply base (catMaybes present)
    apply (code, content) acc = withLanguageInstructions code acc content

-- The release's global configuration followed by the installed installation block.
mergeConfig :: FilePath -> FilePath -> FilePath -> IO (Result ())
mergeConfig release installed target = do
  template <- ioResult "global_config_unavailable" (BS.readFile release)
  previous <- readYaml "installed_config" installed
  let current = template >>= decodeYaml "global_config_invalid"
      installation = join (releaseInstallation <$> current <*> previous)
  continue (atomicWrite target) (withInstallation <$> template <*> installation)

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
decodeYaml code = either (const (Left (failure code))) Right . Yaml.decodeEither'

readConfig :: FromJSON a => Text -> FilePath -> IO (Result a)
readConfig name = readWith name decodeBytes

readWith :: Text -> (Text -> BS.ByteString -> Result a) -> FilePath -> IO (Result a)
readWith name decode path = do
  let unavailable = name <> "_unavailable"
      invalid = name <> "_invalid"
  bytes <- ioResult unavailable (BS.readFile path)
  pure (bytes >>= decode invalid)
