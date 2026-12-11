module Baerbel.Core.Services where

import Baerbel.Core.Config (Settings, booleanSetting, rule, setting, toolDefinitions)
import Baerbel.Core.Authorize (AuthorizationRules)
import Baerbel.Core.Calendar (eventUrl)
import Baerbel.Core.OAuth (OAuthRules)
import Baerbel.Core.Error ( Failure(..), Result, failure )
import Baerbel.Core.HTTP (Auth(..), authorize, Request(..))
import Baerbel.Core.Profile ( ProfileState(..), snapshot )
import Baerbel.Core.Directory ( DirectoryRules )
import Baerbel.Core.Gmail (sendUrl)
import Baerbel.Core.NoteMail ( NoteMailRules )
import Baerbel.Core.ProviderConfig
    ( CalendarRules, ContactsRules, GmailRules, MapsRules(mapsDetailsUrl), ProfileRules, RouteRules, WindguruRules )
import Baerbel.Core.Store ( StoreRules )
import Data.Aeson
    ( toJSON, FromJSON(..), ToJSON, Value, genericParseJSON, genericToJSON )
import Data.List ( find )
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text ( Text )
import GHC.Generics ( Generic )
import qualified Baerbel.Core.JSON ( jsonOptions, encodeReference )
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map ( findWithDefault, fromList, lookup )
import qualified Data.Text as Text ( isPrefixOf )
import qualified Data.Text.Encoding as Text ( encodeUtf8 )

data AccountSpec = AccountSpec Text Text Text

accounts :: [AccountSpec]
accounts = [AccountSpec "gmail" "PHONE_ASSISTANT_GMAIL_TOKEN_FILE" "gmail",
            AccountSpec "calendar" "PHONE_ASSISTANT_CALENDAR_TOKEN_FILE" "calendar",
            AccountSpec "contacts" "PHONE_ASSISTANT_CONTACTS_TOKEN_FILE" "contacts"]

googleAccount :: Text -> Result AccountSpec
googleAccount service = maybe missing Right (find matches accounts)
  where
    matches (AccountSpec name _ _) = name == service
    missing = Left (failure "unknown_google_service")

-- Google OAuth, read once at startup: token refresh, each service's scopes,
-- the scopes allowed and the sign-in flow.
data Google = Google
  { googleRefresh :: OAuthRules, googleScopes :: Map Text (Set Text), googleAllowed :: Set Text
  , googleAuthorization :: AuthorizationRules }

google :: Settings -> Result Google
google settings = Google <$> rule settings "oauth" "refresh" <*> (Map.fromList <$> traverse needed accounts)
  <*> (Set.fromList <$> rule settings "oauth" "allowed") <*> rule settings "oauth" "authorization"
  where needed (AccountSpec name _ key) = (,) name . Set.fromList <$> rule settings "oauth" key

googleRequirements :: Google -> AccountSpec -> (OAuthRules, Set Text, Set Text)
googleRequirements oauth (AccountSpec name _ _) =
  (googleRefresh oauth, Map.findWithDefault Set.empty name (googleScopes oauth), googleAllowed oauth)

-- A provider's rules with the tool schemas the model sees for it.
data Toolset r = Toolset { toolsetRules :: r, toolsetSchemas :: [Value] }

-- The phone services' rules, read once at startup. None is translated or names the
-- assistant; the account's own switches come with its call.
data ServiceRules = ServiceRules
  { httpMutations :: [(Text, Mutation)], serviceGoogle :: Google
  , gmailToolset :: Toolset GmailRules, calendarToolset :: Toolset CalendarRules, profileToolset :: Toolset ProfileRules
  , contactsToolset :: Toolset ContactsRules, mapsToolset :: Toolset MapsRules, mapsRoute :: RouteRules
  , windToolset :: Toolset WindguruRules, noteMail :: NoteMailRules, callerDirectory :: DirectoryRules
  , memoryRules :: StoreRules, profilePrefix :: Text, mapsKey :: Text, mapsElevation :: Bool }

serviceRules :: Settings -> Result ServiceRules
serviceRules settings = do
  gmail <- provider "gmail" ["GMAIL_TOOLS"]
  calendar <- provider "calendar" ["CALENDAR_TOOLS"]
  configured <- rule settings "http" "mutations"
  mutations <- traverse (mutationTarget (toolsetRules gmail) (toolsetRules calendar)) configured
  ServiceRules mutations <$> google settings <*> pure gmail <*> pure calendar <*> provider "profile" ["PROFILE_TOOLS"]
  <*> provider "contacts" ["CONTACTS_TOOLS"] <*> provider "maps" ["MAPS_TOOLS"] <*> rule settings "providers" "route"
  <*> provider "windguru" ["WINDGURU_TOOLS", "WINDGURU_SET_TOOL"] <*> rule settings "notes" "mail"
  <*> rule settings "incoming_contacts" "directory" <*> rule settings "profile" "store" <*> rule settings "profile" "contextPrefix"
  <*> pure (setting settings "GOOGLE_MAPS_API_KEY") <*> booleanSetting settings "PHONE_ASSISTANT_MAPS_ELEVATION"
  where
    provider :: FromJSON r => Text -> [Text] -> Result (Toolset r)
    provider key groups = (`Toolset` concatMap (toolDefinitions settings) groups) <$> rule settings "providers" key

data Mutation = Mutation
  { mutationMethod :: Text, mutationRequest :: Text, mutationDefiniteMinimum :: Int
  , mutationDefiniteMaximum :: Int, mutationUncertainStatuses :: [Int] } deriving (Generic)
instance FromJSON Mutation where parseJSON = genericParseJSON (Baerbel.Core.JSON.jsonOptions 8)

-- Each configured mutation at the URL its provider sends it to.
mutationTarget :: GmailRules -> CalendarRules -> Mutation -> Result (Text, Mutation)
mutationTarget gmail calendar mutation = case mutationRequest mutation of
  "gmail_send" -> Right (sendUrl gmail, mutation)
  "calendar_create" -> Right (eventUrl calendar "primary", mutation)
  _ -> Left (failure "mutation_request_unknown")

mutationPolicy :: [(Text, Mutation)] -> Request -> Maybe (Int -> Bool)
mutationPolicy mutations request = uncertainStatus . snd <$> find matches mutations
  where
  uncertainStatus mutation status = status < mutationDefiniteMinimum mutation
    || status > mutationDefiniteMaximum mutation || status `elem` mutationUncertainStatuses mutation
  matches (url, mutation) = Text.encodeUtf8 (mutationMethod mutation) == requestMethod request && url == requestUrl request

prefixErrors :: Text -> Result a -> Result a
prefixErrors prefix = either (Left . addPrefix) Right
  where
  addPrefix err = err {failureCode = prefix <> "_" <> failureCode err}

mapsAuthorization :: MapsRules -> Text -> Request -> Request
mapsAuthorization rules key request = authorize auth request
  where
  auth | requestMethod request == "POST" || places = KeyHeader "X-Goog-Api-Key" key
       | otherwise = KeyQuery "key" key
  places = mapsDetailsUrl rules `Text.isPrefixOf` requestUrl request

readSavedSpots :: Result (Maybe ProfileState) -> Result Text
readSavedSpots result = result >>= maybe missing select
  where
    select state = maybe missing Right (Map.lookup "windguru_spots" (profileValues state))
    missing = Left (failure "windguru_spots_not_saved")

renderProfileContext :: ProfileRules -> Text -> Result ProfileState -> Text
renderProfileContext rules prefix result = prefix <> Baerbel.Core.JSON.encodeReference value
  where value = either (toJSON . unavailableProfile) (\state -> snapshot rules state Nothing) result

data UnavailableProfile = UnavailableProfile
  { unavailableStatus :: Text, unavailableError :: Text, unavailableProfileState :: Text } deriving (Generic)
instance ToJSON UnavailableProfile where toJSON = genericToJSON (Baerbel.Core.JSON.jsonOptions 11)

unavailableProfile :: Failure -> UnavailableProfile
unavailableProfile err = UnavailableProfile "error" (failureCode err) "unavailable"
