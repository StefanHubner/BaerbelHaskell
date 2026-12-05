module Baerbel.Core.Accounts where

import Baerbel.Core.Config (Global(..), Settings(..), User(..), booleanSetting, resolveSettings, setting)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Pin (parsePinHash)
import Baerbel.Core.Routing (RouteSettings(..), normalizeDestination)
import Control.Monad (unless, void)
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

data Plan = Standard | Pro deriving (Eq)

data Account = Account
  { accountPlan :: Plan, accountName :: Text, accountPhone :: Text, accountEnvironment :: Map Text Text
  -- Enterprise is a Pro account with rules.plans.Enterprise applied on top.
  , accountEnterprise :: Bool }

-- The account's own settings from the database, with its plan's switches.
data AccountConfig = AccountConfig
  { liveVoice :: Text, assistant :: Text, language :: Text, ownerName :: Text, mobile :: Text
  , greetingText :: Text, instructionsText :: Text, pinHash :: Text, putThrough :: Text, eventsFile :: Text
  , useWindguru :: Bool, ownerNotes :: Bool, noteTaker :: Bool, taskCalls :: Bool, screening :: Bool
  , messages :: Bool, incomingSms :: Bool, directCalls :: Bool, routes :: RouteSettings }

-- An account with its settings and the call configuration parsed from them.
data Subscriber = Subscriber { subscriberAccount :: Account, subscriberSettings :: Settings, subscriberConfig :: AccountConfig }

subscriber :: Account -> Settings -> Result Subscriber
subscriber account settings = Subscriber account settings <$> accountConfig settings

accountSettings :: Global -> Map Text Text -> Map Text Account -> Result (Map Text Subscriber)
accountSettings global shared accounts = do
  unless separatePhones invalid
  checkKeys "shared" infrastructure shared
  subscribers <- Map.traverseWithKey prepare accounts
  let active switch = filter (switch . subscriberConfig) (Map.elems subscribers)
      sharedResource key = length (active key) <= 1
  unless (all sharedResource [homeEnabled . routes, incomingSms]) overlap
  Right subscribers
  where
    entries = Map.elems accounts
    separatePhones = not (null entries) && unique (map accountPhone entries)
    prepare name account = do
      unless (validId name && normalizeDestination (accountPhone account) == Right (accountPhone account)) invalid
      let plan = accountPlan account
          private = accountEnvironment account
      checkKeys name (personalKeys plan) private
      base <- planFeatures global plan
      extra <- if accountEnterprise account then namedFeatures global "Enterprise" else Right Map.empty
      let features = Map.union extra base
      let values = Map.union shared private
          identity = Map.fromList [("OWNER_MOBILE_E164", accountPhone account), ("INCOMING_OWNER_NAME", accountName account)]
          scoped = Map.union identity values
          settings = resolveSettings global (User (Map.union features scoped))
      let pin = setting settings "PHONE_ASSISTANT_PRIVATE_PIN_HASH"
      unless (T.null pin) (void (parsePinHash pin))
      subscriber account settings
    overlap = Left (failure "account_resources_overlap")
    invalid = Left (failure "invalid_accounts")

accountConfig :: Settings -> Result AccountConfig
accountConfig settings = AccountConfig (value "OPENAI_LIVE_VOICE") (settingsAssistantName settings)
    (settingsDefaultLanguage settings) (value "INCOMING_OWNER_NAME") (value "OWNER_MOBILE_E164")
    (value "PHONE_ASSISTANT_GREETING") (value "PHONE_ASSISTANT_LIVE_INSTRUCTIONS") (value "PHONE_ASSISTANT_PRIVATE_PIN_HASH")
    (value "PHONE_ASSISTANT_PUT_THROUGH") (value "INCOMING_EVENTS_FILE")
  <$> switch "PHONE_ASSISTANT_WINDGURU" <*> switch "PHONE_ASSISTANT_OWNER_NOTES" <*> switch "PHONE_ASSISTANT_NOTE_TAKER"
  <*> switch "PHONE_ASSISTANT_TASK_CALLS" <*> switch "INCOMING_SCREENING_ENABLED" <*> switch "INCOMING_MESSAGES_ENABLED"
  <*> switch "INCOMING_SMS_ENABLED" <*> switch "PHONE_ASSISTANT_DIRECT_CALLS" <*> routing
  where
    value = setting settings
    switch = booleanSetting settings
    routing = RouteSettings <$> switch "TELEMATICA_OUTBOUND_ENABLED" <*> pure True
      <*> switch "HOME_PHONE_ENABLED" <*> switch "PHONE_ASSISTANT_CALLS_ABROAD"

checkKeys :: Text -> [Text] -> Map Text Text -> Result ()
checkKeys scope allowed values = case filter (`notElem` allowed) (Map.keys values) of
  [] -> Right ()
  keys -> Left (failure ("unsupported_account_settings:" <> scope <> ":" <> T.intercalate "," keys))

infrastructure :: [Text]
infrastructure = ["OPENAI_API_KEY", "GOOGLE_MAPS_API_KEY", "PHONE_ASSISTANT_AMI_USERNAME"
  , "PHONE_ASSISTANT_AMI_PASSWORD", "PHONE_ASSISTANT_SMS_USERNAME", "PHONE_ASSISTANT_SMS_PASSWORD"
  , "PHONE_ASSISTANT_LOG_FILE", "PHONE_ASSISTANT_PORTAL_ORIGIN"
  , "PHONE_ASSISTANT_PORTAL_ADMINS", "PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_ID", "PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_SECRET"
  , "BAERBEL_MAIL_ENABLED", "BAERBEL_MAIL_DOMAIN", "BAERBEL_MAIL_FROM", "AWS_REGION"
  , "BAERBEL_MAIL_BUCKET", "BAERBEL_MAIL_QUEUE_URL", "BAERBEL_MAIL_MAX_SENDS_PER_DAY"
  , "AWS_ACCESS_KEY_ID", "AWS_SECRET_ACCESS_KEY", "AWS_SESSION_TOKEN", "REVOLUT_SECRET_KEY", "REVOLUT_WEBHOOK_SECRET"]

personalKeys :: Plan -> [Text]
personalKeys plan = planKeys plan ++
  ["PHONE_ASSISTANT_WINDGURU", "PHONE_ASSISTANT_PRIVATE_PIN_HASH", "PHONE_ASSISTANT_GREETING", "PHONE_ASSISTANT_OWNER_NOTES", "OPENAI_LIVE_VOICE", "PHONE_ASSISTANT_DEFAULT_LANGUAGE"]
  where
    planKeys :: Plan -> [Text]
    planKeys Standard = ["PHONE_ASSISTANT_DIRECT_CALLS"]
    planKeys Pro = "INCOMING_EVENTS_FILE" : proSwitches

proSwitches :: [Text]
proSwitches = ["HOME_PHONE_ENABLED", "TELEMATICA_OUTBOUND_ENABLED", "INCOMING_MESSAGES_ENABLED", "INCOMING_SMS_ENABLED"]

-- What each plan switches on or off, from rules.plans in global.yaml. These
-- values override the account's own settings.
planFeatures :: Global -> Plan -> Result (Map Text Text)
planFeatures global = namedFeatures global . planName

namedFeatures :: Global -> Text -> Result (Map Text Text)
namedFeatures global name = case Map.lookup "plans" (globalRules global) >>= Map.lookup name of
  Just (Object fields) -> traverse switch (KeyMap.toMapText fields)
  _ -> missing
  where
    switch (Bool True) = Right "true"
    switch (Bool False) = Right "false"
    switch (String text) = Right text
    switch _ = missing
    missing = Left (failure "plan_features_unavailable")

planName :: Plan -> Text
planName Standard = "Standard"
planName Pro = "Pro"

validId :: Text -> Bool
validId name = name /= "shared" && not (T.null name) && T.length name <= 40 && T.all allowed name
  where allowed char = char `elem` ("abcdefghijklmnopqrstuvwxyz0123456789-" :: String)

unique :: Eq a => [a] -> Bool
unique values = length (nub values) == length values

accountForPhone :: Map Text Subscriber -> Text -> Maybe (Text, Subscriber)
accountForPhone accounts phone = Map.lookup canonical index
  where
    canonical = case T.stripPrefix "00" phone of
      Just digits -> "+" <> digits
      Nothing | T.isPrefixOf "44" phone -> "+" <> phone
      Nothing -> maybe phone ("+44" <>) (T.stripPrefix "0" phone)
    index = Map.fromList [(accountPhone (subscriberAccount user), (ident, user)) | (ident, user) <- Map.toList accounts]
