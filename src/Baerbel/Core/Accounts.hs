module Baerbel.Core.Accounts where

import Baerbel.Core.Asterisk (accountEntryContext)
import Baerbel.Core.Config (Global(..), Settings(..), User(..), booleanSetting, resolveSettings, rule, setting)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Pin (parsePinHash)
import Baerbel.Core.PhoneNumber (callingCode)
import Baerbel.Core.Routing (RouteSettings(..), isE164, parseRoutes)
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
  , accountEnterprise :: Bool
  -- The account's own number: its Pro number, or the shared line.
  , accountLine :: Text }

-- The account's own settings from the database, with its plan's switches.
data AccountConfig = AccountConfig
  { liveVoice :: Text, assistant :: Text, language :: Text, ownerName :: Text, mobile :: Text
  , greetingText :: Text, instructionsText :: Text, pinHash :: Text, putThrough :: Text, eventsFile :: Text
  , useWindguru :: Bool, ownerNotes :: Bool, noteTaker :: Bool, taskCalls :: Bool, screening :: Bool
  , messages :: Bool, incomingSms :: Bool, directCalls :: Bool, routes :: RouteSettings }

-- An account with its settings and the call configuration parsed from them.
data Subscriber = Subscriber { subscriberAccount :: Account, subscriberSettings :: Settings, subscriberConfig :: AccountConfig }

subscriber :: Account -> Settings -> Result Subscriber
subscriber account settings = do
  codes <- rule settings "phone_numbers" "metadata"
  code <- callingCode codes (accountLine account)
  Subscriber account settings <$> accountConfig code settings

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
      unless (validId name && isE164 (accountPhone account)) invalid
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

-- The calling code is the account's own number's.
accountConfig :: Text -> Settings -> Result AccountConfig
accountConfig code settings = AccountConfig (value "OPENAI_LIVE_VOICE") (settingsAssistantName settings)
    (settingsDefaultLanguage settings) (value "INCOMING_OWNER_NAME") (value "OWNER_MOBILE_E164")
    (value "PHONE_ASSISTANT_GREETING") (value "PHONE_ASSISTANT_LIVE_INSTRUCTIONS") (value "PHONE_ASSISTANT_PRIVATE_PIN_HASH")
    (value "PHONE_ASSISTANT_PUT_THROUGH") (value "INCOMING_EVENTS_FILE")
  <$> switch "PHONE_ASSISTANT_WINDGURU" <*> switch "PHONE_ASSISTANT_OWNER_NOTES" <*> switch "PHONE_ASSISTANT_NOTE_TAKER"
  <*> switch "PHONE_ASSISTANT_TASK_CALLS" <*> switch "INCOMING_SCREENING_ENABLED" <*> switch "INCOMING_MESSAGES_ENABLED"
  <*> switch "INCOMING_SMS_ENABLED" <*> switch "PHONE_ASSISTANT_DIRECT_CALLS" <*> parseRoutes code settings
  where
    value = setting settings
    switch = booleanSetting settings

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

-- Asterisk hands over the caller's number in E.164.
accountForPhone :: Map Text Subscriber -> Text -> Maybe (Text, Subscriber)
accountForPhone accounts phone = Map.lookup phone index
  where
    index = Map.fromList [(accountPhone (subscriberAccount user), (ident, user)) | (ident, user) <- Map.toList accounts]

callerAccount :: Map Text Subscriber -> Map Text Text -> Result Text
callerAccount accounts headers
  | Map.lookup "agi_context" headers == Just accountEntryContext = maybe denied permitted candidate
  | otherwise = denied
  where
    phone = Map.findWithDefault "" "agi_arg_1" headers
    entry = Map.findWithDefault "" "agi_arg_2" headers
    candidate = accountForPhone accounts phone
    permitted (ident, sub)
      | entry == "shared" && accountPlan (subscriberAccount sub) == Standard = Right ident
      | entry == ident && accountPlan (subscriberAccount sub) == Pro = Right ident
      | otherwise = denied

denied :: Result a
denied = Left (failure "account_authentication_failed")

planOf :: Text -> Result Plan
planOf "Standard" = Right Standard
planOf "Pro" = Right Pro
planOf _ = Left (failure "invalid_user_type")
