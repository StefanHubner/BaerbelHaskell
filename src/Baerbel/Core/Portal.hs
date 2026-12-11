module Baerbel.Core.Portal where

import Baerbel.Core.Accounts (Plan(..))
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.JSON (camelOptions)
import Baerbel.Core.Mail (Draft(..))
import Baerbel.Core.Routing (NumberValidator)
import Baerbel.Core.Authorize (pkceChallenge)
import Baerbel.Core.Config (fillTemplate)
import Control.Monad (guard)
import Data.Aeson (FromJSON(..), Options(..), ToJSON(..), genericParseJSON, genericToJSON, withObject, (.:))
import Data.Int (Int64)
import Data.Char (isAlphaNum, isAscii, isControl, isDigit, isMark)
import Data.Text (Text)
import Data.Maybe (fromMaybe)
import GHC.Generics (Generic)
import qualified Baerbel.Core.GoogleValidation as Mail
import qualified Data.Text as T
import Data.Text.Normalize (NormalizationMode(NFD), normalize)

-- Signup countries come from rules.portal.countries, each with the currency it pays in.
data Country = Country {countryCode :: Text, countryName :: Text, countryCallingCode :: Text, countryCurrency :: Text}
  deriving (Generic)
instance ToJSON Country where toJSON = genericToJSON (camelOptions 7)
instance FromJSON Country where parseJSON = genericParseJSON ((camelOptions 7) {rejectUnknownFields = True})

data Mobile = Mobile {mobileCountry :: Text, mobileNumber :: Text} deriving (Generic)
instance FromJSON Mobile where parseJSON = genericParseJSON (camelOptions 0)

data Signup = Signup
  { signupName :: Text, signupMobileCountry :: Text, signupMobile :: Text
  , signupPlan :: Text, signupEmail :: Maybe Text, signupProCountry :: Maybe Text, signupProArea :: Maybe Text } deriving (Generic)
instance FromJSON Signup where parseJSON = genericParseJSON (camelOptions 6)

newtype PersonalEmail = PersonalEmail {personalEmail :: Text} deriving (Generic)
instance FromJSON PersonalEmail where parseJSON = genericParseJSON (camelOptions 8)

newtype EmailUsername = EmailUsername {emailUsername :: Text} deriving (Generic)
instance FromJSON EmailUsername where parseJSON = genericParseJSON (camelOptions 5)

newtype Code = Code {verificationCode :: Text} deriving (Generic)
instance FromJSON Code where parseJSON = genericParseJSON (camelOptions 12)

data Registration = Registration
  { registrationId :: Text, registrationName :: Text, registrationPhone :: Text
  , registrationPlan :: Text, registrationEmail :: Maybe Text, registrationStatus :: Text
  , registrationUser :: Maybe Text, registrationPrefix :: Maybe Text }

-- The subscription paying for a registration, as last checked with Revolut.
data Payment = Payment {paymentSubscription :: Text, paymentOrder :: Text, paymentChecked :: Int}

data AccountView = AccountView
  { viewName :: Text, viewPhone :: Text, viewPlan :: Text, viewEmail :: Maybe Text
  , viewStatus :: Text, viewAccessNumber :: Maybe Text, viewEmailVerified :: Bool
  , viewBaerbelEmail :: Maybe Text, viewBaerbelEmailUsernameSet :: Bool, viewVoice :: Text, viewDefaultLanguage :: Text
  , viewNumberPrefix :: Maybe Text }
  deriving (Generic)
instance ToJSON AccountView where toJSON = genericToJSON (camelOptions 4)

-- Voices and languages are independent configuration catalogues (id -> name):
-- rules.live.voices and rules.live.languages.
data LiveVoice = LiveVoice { liveVoiceId :: Text, liveVoiceName :: Text } deriving (Generic)
instance FromJSON LiveVoice where parseJSON = genericParseJSON (camelOptions 9)
instance ToJSON LiveVoice where toJSON = genericToJSON (camelOptions 9)

data LiveLanguage = LiveLanguage { liveLanguageId :: Text, liveLanguageName :: Text } deriving (Generic)
instance FromJSON LiveLanguage where parseJSON = genericParseJSON (camelOptions 12)
instance ToJSON LiveLanguage where toJSON = genericToJSON (camelOptions 12)

data Limits = Limits
  { limitCodeSeconds :: Int, limitResendSeconds :: Int, limitAttempts :: Int
  , limitSendsPerWindow :: Int, limitWindowSeconds :: Int, limitSessionSeconds :: Int
  , limitGmailReauthSeconds :: Int } deriving (Generic)
instance FromJSON Limits where parseJSON = genericParseJSON (camelOptions 5)

validateSignup :: [Country] -> NumberValidator -> Text -> Signup -> Result Registration
validateSignup countries validate ident input
  | T.null name || T.length name > 80 || T.any isControl name = Left (failure "invalid_name")
  | not (maybe True validEmail email) = Left (failure "invalid_email")
  | otherwise = do
      phone <- validateMobile countries validate (Mobile (signupMobileCountry input) (signupMobile input))
      plan <- planName (signupPlan input)
      pure (Registration ident name phone plan email "awaiting_verification" Nothing Nothing)
  where
    name = T.strip (signupName input)
    email = signupEmail input >>= nonempty . T.strip
    validEmail address = case T.splitOn "@" address of
      [local, domain] -> not (T.null local || T.null domain) && T.length address <= 254
        && T.all (\char -> char > ' ' && not (isControl char)) address
      _ -> False

validatePersonalEmail :: Text -> Result Text
validatePersonalEmail = either (const invalid) Right . Mail.address . T.strip
  where invalid = Left (failure "invalid_personal_email")

-- Reserved usernames match regardless of case, dots, hyphens and underscores.
validateEmailUsername :: [Text] -> Text -> Result Text
validateEmailUsername reserved input
  | not (T.length username <= 64 && T.all allowed username && edge first && edge lastChar
      && not (".." `T.isInfixOf` username)) = Left (failure "invalid_email_username")
  | squash username `elem` map squash reserved = Left (failure "reserved_email_username")
  | otherwise = Right (T.toLower username)
  where
    username = T.strip input
    squash = T.filter alphanumeric . T.toLower
    first = fst <$> T.uncons username
    lastChar = snd <$> T.unsnoc username
    edge = maybe False alphanumeric
    allowed char = alphanumeric char || char `elem` (".-_" :: String)
    alphanumeric char = isAscii char && isAlphaNum char

-- A Pro signup chooses its number: a country that offers Pro numbers and, in the UK, a geographic area code if it has a preference.
proPrefix :: [Country] -> [Text] -> Text -> Signup -> Result (Maybe Text)
proPrefix countries offered plan input
  | plan /= "Pro" = Right Nothing
  | otherwise = case [country | country <- countries, countryCode country `elem` offered, Just (countryCode country) == signupProCountry input] of
      [country] -> Just <$> numberPrefix country
      _ -> Left (failure "invalid_pro_country")
  where
    area = fmap (\digits -> fromMaybe digits (T.stripPrefix "0" digits)) (signupProArea input >>= nonempty . T.strip)
    geographic digits = T.length digits `elem` [2, 3, 4] && T.all isDigit digits && T.take 1 digits `elem` ["1", "2"]
    numberPrefix country
      | countryCode country /= "GB" = Right (countryCallingCode country)
      | otherwise = case area of
          Nothing -> Right (countryCallingCode country)
          Just digits | geographic digits -> Right (countryCallingCode country <> " " <> digits)
          _ -> Left (failure "invalid_pro_area")

-- A Bärbel address from the name: its ASCII letters and digits, words joined by dots, then the given digits.
nameUsername :: Text -> Text -> Maybe Text
nameUsername name digits
  | null parts = Nothing
  | otherwise = either (const Nothing) Just (validateEmailUsername [] (T.take 40 (T.intercalate "." parts) <> digits))
  where
    plain = T.filter (not . isMark) (normalize NFD (T.replace "ß" "ss" (T.toLower name)))
    parts = filter (not . T.null) (T.split (\char -> not (isAscii char && isAlphaNum char)) plain)

planName :: Text -> Result Text
planName "standard" = Right "Standard"
planName "pro" = Right "Pro"
planName _ = Left (failure "invalid_plan")

nonempty :: Text -> Maybe Text
nonempty value
  | T.null value = Nothing
  | otherwise = Just value

-- The currency a visitor's country pays in; countries outside the signup list see the fallback.
visitorCurrency :: [Country] -> Text -> Text -> Text
visitorCurrency countries fallback region = case [countryCurrency country | country <- countries, countryCode country == region] of
  [currency] -> currency
  _ -> fallback

validateMobile :: [Country] -> NumberValidator -> Mobile -> Result Text
validateMobile countries validate (Mobile region input) = do
  prefix <- case [countryCallingCode country | country <- countries, countryCode country == region] of
    [code] -> Right code
    _ -> Left (failure "invalid_country")
  phone <- either (const invalid) Right (validate (international prefix))
  if prefix `T.isPrefixOf` phone then Right phone else invalid
  where
    value = T.strip input
    international prefix
      | "+" `T.isPrefixOf` value || "00" `T.isPrefixOf` value = value
      | otherwise = prefix <> fromMaybe value (T.stripPrefix "0" value)
    invalid = Left (failure "invalid_mobile")

registrationOutcome :: Registration -> Text
registrationOutcome registration
  | registrationPlan registration == "Pro" = "pending_provisioning"
  | otherwise = "active"

-- A registration is settled once it leaves the signup steps; the operator email comes then.
registrationSettled :: Text -> Bool
registrationSettled status = status `notElem` ["awaiting_email", "awaiting_payment"]

paymentDue :: Registration -> Result ()
paymentDue reg
  | registrationStatus reg == "awaiting_payment" = Right ()
  | otherwise = Left (failure "payment_not_required")

-- An email template from config/instructions; the code fills its {{placeholders}}.
data EmailTemplate = EmailTemplate {templateSubject :: Text, templateText :: Text, templateHtml :: Text} deriving (Generic)
instance FromJSON EmailTemplate where parseJSON = genericParseJSON ((camelOptions 8) {rejectUnknownFields = True})

-- Values are escaped in the HTML part, which sits in the shared layout at {{content}}.
renderEmail :: Text -> EmailTemplate -> [(Text, Text)] -> Text -> Draft
renderEmail layout template values recipient = Draft recipient (fill id (templateSubject template)) (fill id (templateText template)) (Just html) Nothing []
  where
    fill escape = fillTemplate [(key, escape value) | (key, value) <- values]
    html = fill escapeHtml (T.replace "{{content}}" (templateHtml template) layout)

escapeHtml :: Text -> Text
escapeHtml = T.concatMap escape
  where
    escape '<' = "&lt;"
    escape '>' = "&gt;"
    escape '&' = "&amp;"
    escape '"' = "&quot;"
    escape char = T.singleton char

-- An uncertain submission waits for review rather than risk a duplicate; a definite rejection is retried.
deliveryStatus :: Result () -> Text
deliveryStatus (Right ()) = "sent"
deliveryStatus (Left problem)
  | failureUncertain problem = "needs_review"
  | otherwise = "pending"

-- Enterprise accounts are closed by the operator on request.
closureAllowed :: Bool -> Result ()
closureAllowed enterprise
  | enterprise = Left (failure "account_closure_unavailable")
  | otherwise = Right ()

-- The account a portal signup creates, Standard on payment or Pro when its number is staged.
portalUser :: Text -> Text
portalUser = ("web-" <>)

-- Revolut confirms by webhook; a registration still waiting after twenty quiet seconds asks Revolut itself.
quietSubscription :: Int -> Registration -> Maybe Payment -> Maybe Text
quietSubscription now reg payment = do
  stored <- payment
  guard (registrationStatus reg == "awaiting_payment" && now - paymentChecked stored >= 20)
  pure (paymentSubscription stored)

validCode :: Int -> Text -> Bool
validCode size value = T.length value == size && T.all isDigit value

codeDigest :: Text -> Text -> Text
codeDigest browser code = pkceChallenge (browser <> ":" <> code)

data SipCredentials = SipCredentials Text Text
instance FromJSON SipCredentials where
  parseJSON = withObject "SIP credentials" (\fields -> SipCredentials <$> fields .: "username" <*> fields .: "password")

-- A Pro line's SIP login goes into Asterisk's config one field per line.
sipLogin :: SipCredentials -> Result (Text, Text)
sipLogin (SipCredentials username password)
  | all singleLine [username, password] = Right (username, password)
  | otherwise = Left (failure "invalid_sip_assignment")
  where singleLine value = not (T.null value || T.any (`elem` ("\n\r" :: String)) value)

-- The plan a settled registration opens: a verified signup is Standard, a paid one waiting for its number is Pro.
activatedPlan :: Text -> Maybe Plan
activatedPlan "active" = Just Standard
activatedPlan "pending_provisioning" = Just Pro
activatedPlan _ = Nothing

-- A requester may have a code sent while it is under its limit for the window.
underSendLimit :: Limits -> Maybe Int64 -> Bool
underSendLimit limits = maybe False ((< limitSendsPerWindow limits) . fromIntegral)

-- The HTTP status a failed portal request answers with: the visitor's mistakes are 4xx, the rest 503.
failureStatus :: Text -> Int
failureStatus code
  | code `elem` [
      "verification_invalid", "invalid_name", "invalid_contact_name", "invalid_contact_number",
      "invalid_contact_label", "invalid_vcard", "invalid_email", "invalid_personal_email",
      "invalid_email_username", "invalid_mobile", "invalid_country", "invalid_plan",
      "invalid_pro_country", "invalid_pro_area", "invalid_input", "invalid_voice",
      "invalid_default_language", "code_call_unavailable"] = 400
  | code == "sign_in_required" = 401
  | code `elem` ["invalid_origin", "reauthentication_required", "enterprise_required"] = 403
  | code `elem` ["registration_not_found", "account_not_found", "not_found"] = 404
  | code `elem` [
      "email_username_taken", "reserved_email_username", "email_username_already_set", "phone_in_use",
      "phone_change_unavailable", "account_not_active", "gmail_not_connected", "sip_number_in_use",
      "payment_not_required", "email_not_required", "account_closure_unavailable"] = 409
  | code == "verification_rate_limited" = 429
  | otherwise = 503
