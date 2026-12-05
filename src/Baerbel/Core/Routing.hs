{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.Routing
  ( Permission(..), Provider(..), Route(..), RouteSettings(..)
  , NumberValidator, normalizeDestination, isE164, parseRoutes, selectRoute, providerLabel, providerName
  , RoutePhrases(..), announcement, routeValue
  ) where

import Baerbel.Core.Config (Settings, booleanSetting)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.JSON (jsonOptions)
import Data.Aeson (FromJSON(..), Value, genericParseJSON, object, (.=))
import Data.Char (isAscii, isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

data Permission = Owner | Screening deriving (Eq, Show)
data Provider = AA | Telematica | Home deriving (Eq, Show)
data Route = Route
  { routeNumber :: Text
  , routeProvider :: Provider
  , routeConfirmation :: Bool
  } deriving (Eq, Show)
data RouteSettings = RouteSettings
  -- The calling code of the account's own number, without its plus.
  { lineCode :: Text
  , telematicaEnabled :: Bool
  , telematicaAvailable :: Bool
  , homeEnabled :: Bool
  -- Calls to a country other than the outgoing line's (PHONE_ASSISTANT_CALLS_ABROAD).
  , abroadAllowed :: Bool
  } deriving (Eq, Show)

-- The capability must enforce libphonenumber validity, canonical equality and
-- ordinary fixed/mobile classes; a syntactic E.164 check is not sufficient.
type NumberValidator = Text -> Result Text

asciiDigit :: Char -> Bool
asciiDigit char = isAscii char && isDigit char

normalizeDestination :: Text -> Result Text
normalizeDestination value
  | T.length value > 64 = Left (failure "invalid_e164_number")
  | not prefix || T.null body || not (T.all permitted body) = Left (failure "international_number_required")
  | not valid = Left (failure "invalid_e164_number")
  | otherwise = Right canonical
  where
    prefix :: Bool
    prefix = T.isPrefixOf "+" value || T.isPrefixOf "00" value
    body :: Text
    body | T.isPrefixOf "+" value = T.drop 1 value
         | otherwise = T.drop 2 value
    permitted :: Char -> Bool
    permitted char = asciiDigit char || char `elem` (" ()-" :: String)
    digits :: Text
    digits = T.filter asciiDigit body
    canonical :: Text
    canonical = "+" <> digits
    valid :: Bool
    valid = T.length digits >= 2 && T.length digits <= 15
      && not (T.isPrefixOf "0" digits)

-- A number already in E.164 form.
isE164 :: Text -> Bool
isE164 number = normalizeDestination number == Right number

-- The routing switches of an account whose own number has the given calling code.
parseRoutes :: Text -> Settings -> Result RouteSettings
parseRoutes code settings = RouteSettings code <$> switch "TELEMATICA_OUTBOUND_ENABLED" <*> pure True
  <*> switch "HOME_PHONE_ENABLED" <*> switch "PHONE_ASSISTANT_CALLS_ABROAD"
  where switch = booleanSetting settings

selectRoute :: NumberValidator -> RouteSettings -> Permission -> Text -> Result Route
selectRoute _ _ Screening _ = Left (failure "owner_required")
selectRoute _ settings Owner "home"
  | homeEnabled settings = Right (Route "home" Home False)
  | otherwise = Left (failure "home_phone_disabled")
selectRoute validate settings Owner value = do
  candidate <- normalizeDestination value
  canonical <- validate candidate
  chooseProvider settings canonical

chooseProvider :: RouteSettings -> Text -> Result Route
chooseProvider settings number
  | austrian && not available = Left (failure "telematica_unavailable_no_automatic_fallback")
  | austrian = Right (Route number Telematica False)
  | international && not (abroadAllowed settings) = Left (failure "calls_abroad_not_in_plan")
  | otherwise = Right (Route number AA international)
  where
    austrian :: Bool
    austrian = T.isPrefixOf "+43" number
    available :: Bool
    available = telematicaEnabled settings && telematicaAvailable settings
    international :: Bool
    international = not (T.isPrefixOf ("+" <> lineCode settings) number)

providerLabel :: Provider -> Text
providerLabel AA = "A&A"
providerLabel Telematica = "Telematica"
providerLabel Home = "Home"

providerName :: Provider -> Text
providerName AA = "aa"
providerName Telematica = "telematica"
providerName Home = "home"

-- Spoken route phrases come from configuration (telephony.speech), so they
-- follow the configured language. Templates use {name}, {digits} and
-- {provider}; `completion` is the spoken ending that marks playback done.
data RoutePhrases = RoutePhrases
  { phraseInternationalWarning :: Text, phraseHome :: Text, phraseNamed :: Text, phraseNumber :: Text
  , phraseConfirmation :: Text, phraseHomeLabel :: Text, phraseAaSpoken :: Text, phraseCompletion :: Text
  } deriving (Generic)
instance FromJSON RoutePhrases where parseJSON = genericParseJSON (jsonOptions 6)

announcement :: RoutePhrases -> Route -> Maybe Text -> Text
announcement phrases Route {routeProvider = Home} _ = phraseHome phrases
announcement phrases route label = fillPhrase phrases route label template
  where template = maybe (phraseNumber phrases) (const (phraseNamed phrases)) label

-- The caller-supplied name is substituted last so its text is never re-expanded.
fillPhrase :: RoutePhrases -> Route -> Maybe Text -> Text -> Text
fillPhrase phrases route label =
  T.replace "{name}" (fromMaybe "" label) . T.replace "{digits}" (spokenSuffix (routeNumber route))
    . T.replace "{provider}" provider
  where
    provider = case routeProvider route of
      AA -> phraseAaSpoken phrases
      selected -> providerLabel selected

routeValue :: RoutePhrases -> Text -> Route -> Maybe Text -> Value
routeValue phrases token route label = object
  [ "status" .= ("ok" :: Text), "result" .= result, "number" .= routeNumber route
  , "display_name" .= label, "provider" .= provider, "route_token" .= token
  , "provider_label" .= providerLabel (routeProvider route)
  , "announcement" .= announcement phrases route label, "confirmation_label" .= confirmation
  , "requires_international_confirmation" .= routeConfirmation route
  , "international_warning" .= warning
  ]
  where
    result :: Text
    warning :: Text
    (result, warning)
      | routeConfirmation route = ("confirmation_required", phraseInternationalWarning phrases)
      | otherwise = ("route_ready", "")
    provider :: Text
    provider = providerName (routeProvider route)
    confirmation :: Text
    confirmation = case routeProvider route of
      Home -> phraseHomeLabel phrases
      _ -> fillPhrase phrases route label (phraseConfirmation phrases)

spokenSuffix :: Text -> Text
spokenSuffix = T.intercalate " " . map T.singleton . T.unpack . T.takeEnd 3
