module Baerbel.Core.Config where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.JSON ( camelOptions, decodeValue )
import Data.Either ( fromRight )
import Data.Aeson ( FromJSON(..), ToJSON(..), Options(rejectUnknownFields), Value(..), genericParseJSON, genericToJSON )
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List ( sortOn )
import Data.Map.Strict ( Map )
import Data.Maybe ( listToMaybe, mapMaybe )
import Data.Text ( Text )
import GHC.Generics ( Generic )
import Text.Read ( readMaybe )
import qualified Data.Map.Strict as Map
    ( empty, insert, lookup, union, unions, unionWith, findWithDefault, adjust, mapKeys, toList, difference )
import qualified Data.Text as Text ( toLower, unpack, replace, null, isPrefixOf, length )

data Global = Global
  { globalDefaults :: Map Text Text
  , globalRules :: Map Text (Map Text Value)
  , globalTools :: Map Text [Value]
  , globalInstallation :: Maybe Installation
  } deriving (Generic)

instance FromJSON Global where
  parseJSON = genericParseJSON ((camelOptions 6) {rejectUnknownFields = True}) . addToolDefault
    where
      addToolDefault (Object fields) = Object (KeyMap.union fields (KeyMap.singleton "tools" (Object KeyMap.empty)))
      addToolDefault value = value

data Instructions = Instructions
  { instructionsDefaults :: Map Text Text
  , instructionsRules :: Map Text (Map Text Value)
  } deriving (Generic)

instance FromJSON Instructions where
  parseJSON = genericParseJSON ((camelOptions 12) {rejectUnknownFields = True})

withInstructions :: Global -> Instructions -> Global
withInstructions global content = global {globalDefaults = defaults, globalRules = rules}
  where
    defaults = Map.union (instructionsDefaults content) (globalDefaults global)
    rules = Map.unionWith (Map.unionWith mergeRule) (instructionsRules content) (globalRules global)
    mergeRule (Object prompt) (Object policy) = Object (KeyMap.unionWith mergeRule prompt policy)
    mergeRule prompt _ = prompt

data ToolSettings = ToolSettings
  { toolSettingsTools :: Map Text [Value]
  , toolSettingsProviders :: Map Text (Map Text Value)
  } deriving (Generic)

instance FromJSON ToolSettings where
  parseJSON = genericParseJSON ((camelOptions 12) {rejectUnknownFields = True})

withToolSettings :: Global -> [ToolSettings] -> Global
withToolSettings global configs = global {globalRules = rules, globalTools = tools}
  where
    tools = Map.unions (map toolSettingsTools configs)
    providers = Map.unions (map toolSettingsProviders configs)
    rules = Map.insert "providers" (toJSON <$> providers) (globalRules global)

data Installation = Installation
  { installationEnvironment :: Map Text Text, installationDatabase :: FilePath }
  deriving (Generic)

instance FromJSON Installation where
  parseJSON = genericParseJSON ((camelOptions 12) {rejectUnknownFields = True})

instance ToJSON Installation where
  toJSON = genericToJSON (camelOptions 12)

-- The installed block for a new release, without the environment keys the release's
-- defaults now set, so the deploy applies the repository's values.
releaseInstallation :: Global -> Global -> Result Installation
releaseInstallation release installed = maybe missing (Right . repositoryFirst) (globalInstallation installed)
  where
    missing = Left (failure "installation_required")
    repositoryFirst current = current {installationEnvironment = Map.difference (installationEnvironment current) (globalDefaults release)}

newtype User = User { userEnvironment :: Map Text Text }
  deriving (Generic)

instance FromJSON User where
  parseJSON = genericParseJSON (camelOptions 4)

data FileStorage = FileStorage
  { fileStorageDefaults :: Map Text Text, fileStoragePaths :: [Value] }
  deriving (Generic)

instance FromJSON FileStorage where
  parseJSON = genericParseJSON ((camelOptions 11) {rejectUnknownFields = True})

withFileStorage :: Global -> FileStorage -> Global
withFileStorage global storage = global {globalDefaults = defaults, globalRules = rules}
  where
    defaults = Map.union (globalDefaults global) (fileStorageDefaults storage)
    paths = Map.insert "paths" (toJSON (fileStoragePaths storage))
    rules = Map.adjust paths "validation" (globalRules global)

data Settings = Settings
  { settingsGlobal :: Global
  , settingsValues :: Map Text Text
  , settingsDefaultLanguage :: Text
  , settingsAssistantName :: Text
  }

withPhoneNumbers :: Map Text Value -> Global -> Global
withPhoneNumbers phones global = global {globalRules = Map.insert "phone_numbers" phones (globalRules global)}

resolveSettings :: Global -> User -> Settings
resolveSettings global user = Settings global values (lookupValue "PHONE_ASSISTANT_DEFAULT_LANGUAGE") assistant
  where
  values = foldr (Map.adjust (renderOwnerName (Settings global scoped "" assistant))) scoped templates
  scoped = Map.union (userEnvironment user) (globalDefaults global)
  templates = ["PHONE_ASSISTANT_GREETING", "PHONE_ASSISTANT_LIVE_INSTRUCTIONS"]
  lookupValue key = Map.findWithDefault "" key scoped
  assistant = assistantName global (lookupValue "OPENAI_LIVE_VOICE")

-- The assistant's character name is the selected voice's catalogue name
-- (rules.live.voices), else rules.live.default_assistant_name.
assistantName :: Global -> Text -> Text
assistantName global voice = case [name row | row <- liveCatalogue "voices" global, Map.lookup "id" row == Just voice] of
  (named : _) | not (Text.null named) -> named
  _ -> case Map.lookup "default_assistant_name" =<< Map.lookup "live" (globalRules global) of
    Just (String fallback) -> fallback
    _ -> ""
  where name = Map.findWithDefault "" "name"

-- Language ids declared in rules.live.languages. Each id names an
-- instructions/<id>.yaml file and is the matching rule-section suffix.
languageIds :: Global -> [Text]
languageIds global = filter (not . Text.null) (map (Map.findWithDefault "" "id") (liveCatalogue "languages" global))

-- A conversation with someone other than the owner starts in the language
-- configured for the first of its numbers that matches rules.live.number_languages
-- (longest prefix wins); without a match the owner's default language stays.
withPartyLanguage :: [Text] -> Settings -> Settings
withPartyLanguage numbers settings = case mapMaybe languageOf numbers of
  (language : _) -> settings {settingsDefaultLanguage = language}
  [] -> settings
  where
    entry = Map.lookup "number_languages" =<< Map.lookup "live" (globalRules (settingsGlobal settings))
    table = fromRight Map.empty (maybe (Right Map.empty) (decodeValue "number_languages") entry) :: Map Text Text
    languageOf number = fmap snd (listToMaybe (sortOn (negate . Text.length . fst)
      (filter ((`Text.isPrefixOf` number) . fst) (Map.toList table))))

-- An id/name catalogue under rules.live.
liveCatalogue :: Text -> Global -> [Map Text Text]
liveCatalogue key global = fromRight [] (maybe (Right []) (decodeValue "live_catalogue") entry)
  where entry = Map.lookup key =<< Map.lookup "live" (globalRules global)

-- Fill the assistant-name placeholder in every string of a configured value.
fillAssistantName :: Text -> Value -> Value
fillAssistantName name value = case value of
  String text -> String (Text.replace "{{assistant_name}}" name text)
  Array items -> Array (fmap (fillAssistantName name) items)
  Object fields -> Object (fmap (fillAssistantName name) fields)
  other -> other

-- The language whose instruction file is complete (rules.live.base_language);
-- every other language overlays it key by key.
baseLanguage :: Global -> Result Text
baseLanguage global = maybe missing (decodeValue "invalid_rule") entry
  where
  entry = Map.lookup "base_language" =<< Map.lookup "live" (globalRules global)
  missing = Left (failure "missing_rule:live.base_language")

-- Merge a translated instruction set under language-suffixed rule sections
-- (e.g. "live" -> "live@de"), so `rule` can prefer them over the base language.
withLanguageInstructions :: Text -> Global -> Instructions -> Global
withLanguageInstructions lang global content =
  global {globalRules = Map.union localized (globalRules global)}
  where localized = Map.mapKeys (\section -> section <> "@" <> lang) (instructionsRules content)

renderOwnerName :: Settings -> Text -> Text
renderOwnerName settings = Text.replace "{{owner_name}}" name
  where
    configured = setting settings "INCOMING_OWNER_NAME"
    name | Text.null configured = "there"
         | otherwise = configured

setting :: Settings -> Text -> Text
setting settings key =
  Text.replace "{{assistant_name}}" (settingsAssistantName settings) (Map.findWithDefault "" key (settingsValues settings))

integerSetting :: Settings -> Text -> Result Int
integerSetting = readSetting

numericSetting :: Settings -> Text -> Result Double
numericSetting = readSetting

readSetting :: Read a => Settings -> Text -> Result a
readSetting settings key = maybe invalid Right parsed
  where
  value = Text.unpack (setting settings key)
  parsed = readMaybe value
  invalid = Left (failure ("invalid_setting:" <> key))

booleanSetting :: Settings -> Text -> Result Bool
booleanSetting settings key = choose (Text.toLower (setting settings key))
  where
  choose "true" = Right True
  choose "1" = Right True
  choose "false" = Right False
  choose "0" = Right False
  choose _ = Left (failure ("invalid_setting:" <> key))

toolDefinitions :: Settings -> Text -> [Value]
toolDefinitions settings key = Map.findWithDefault [] key catalogue
  where
  catalogue = globalTools (settingsGlobal settings)

rule :: FromJSON a => Settings -> Text -> Text -> Result a
rule settings section key = case localized of
  Just value -> decode value
  Nothing -> maybe missing decode base
  where
  decode = decodeValue "invalid_rule" . fillAssistantName (settingsAssistantName settings)
  sections = globalRules (settingsGlobal settings)
  lang = settingsDefaultLanguage settings
  localized
    | Text.null lang = Nothing
    | otherwise = Map.lookup (section <> "@" <> lang) sections >>= Map.lookup key
  base = Map.lookup key (Map.findWithDefault Map.empty section sections)
  missing = Left (failure ("missing_rule:" <> section <> "." <> key))

ruleSection :: FromJSON a => Settings -> Text -> Result a
ruleSection settings section = maybe missing decode values
  where
  values = Map.lookup section (globalRules (settingsGlobal settings))
  decode = decodeValue "invalid_rule_section" . toJSON
  missing = Left (failure ("missing_rule_section:" <> section))
