module Baerbel.Core.Portal.Config (PortalConfig(..), PortalEmails(..), parsePortal, callingCodes, errorText, registrationTemplates) where

import Baerbel.Core.Accounts (Plan(..))
import Baerbel.Core.Config (Settings, booleanSetting, rule, setting)
import Baerbel.Core.Error (Result)
import Baerbel.Core.PhoneNumber (numberValidator)
import Baerbel.Core.Portal (Country(..), Registration(..), EmailTemplate, Limits, LiveLanguage, LiveVoice(..), nonempty)
import Baerbel.Core.Portal.Revolut (Revolut, revolutSettings)
import Baerbel.Core.Routing (NumberValidator)
import Baerbel.Core.SES (Mailer, mailer)
import Baerbel.Core.Services (Google, google)
import Baerbel.Core.SMS (Gateway, PinSms, gateway, pinSms)
import Baerbel.Core.Telephony (TelephonyConfig, telephonyConfiguration)
import Data.Aeson (FromJSON, Value)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)

-- What the portal reads from configuration, parsed once when it starts.
data PortalConfig = PortalConfig
  { portalAdmins :: Text, portalClientId :: Text, portalClientSecret :: Text, portalVoice :: Text, portalLanguage :: Text
  , portalMailDomain :: Maybe Text, portalMailer :: Mailer, portalRevolut :: Revolut, portalForwarding :: Text
  , portalCountries :: [Country], portalOffered :: [Text]
  , portalPrices :: Map Text Value, portalFallback :: Text, portalReserved :: [Text]
  , portalVoices :: [LiveVoice], portalLanguages :: [LiveLanguage], portalEmails :: PortalEmails
  , portalCodeText :: Text, portalErrorTexts :: Map Text Text, portalErrorFallback :: Text, portalValidator :: NumberValidator, portalGateway :: Gateway, portalPin :: PinSms
  , portalTelephony :: TelephonyConfig, portalGoogle :: Google, portalOrigin :: Text, portalPort :: Int, portalLimits :: Limits
  , portalCodeRing :: Int, portalTrace :: FilePath }

-- A shared layout and one template per occasion.
data PortalEmails = PortalEmails
  { emailLayout :: Text, emailVerification :: EmailTemplate, emailAccountDeleted :: EmailTemplate
  , emailSubscriptionEnding :: EmailTemplate, emailPaymentOverdue :: EmailTemplate
  , emailRegistrationActive :: EmailTemplate, emailRegistrationPro :: EmailTemplate
  , emailWelcomeActive :: EmailTemplate, emailWelcomePro :: EmailTemplate }

-- The plan determines the product. Only paid Pro registrations awaiting a line need setup instructions.
registrationTemplates :: Registration -> PortalEmails -> (EmailTemplate, EmailTemplate)
registrationTemplates reg emails
  | registrationPlan reg == Pro && registrationStatus reg == "pending_provisioning" = (emailRegistrationPro emails, emailWelcomePro emails)
  | otherwise = (emailRegistrationActive emails, emailWelcomeActive emails)

parsePortal :: Settings -> Result PortalConfig
parsePortal settings = PortalConfig (value "PHONE_ASSISTANT_PORTAL_ADMINS") (value "PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_ID")
    (value "PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_SECRET") (value "OPENAI_LIVE_VOICE")
    (value "PHONE_ASSISTANT_DEFAULT_LANGUAGE") mailDomain
  <$> mailer settings <*> revolutSettings settings <*> rule settings "mail_forwarding" "to" <*> portal "countries" <*> portal "pro_number_countries" <*> portal "prices" <*> portal "fallback_currency"
  <*> portal "reserved_email_usernames" <*> voices <*> rule settings "live" "languages" <*> emails
  <*> rule settings "portal_sms" "verification" <*> errors "messages" <*> errors "fallback" <*> numberValidator settings <*> gateway settings <*> pinSms settings
  <*> telephonyConfiguration settings <*> google settings <*> pure (value "PHONE_ASSISTANT_PORTAL_ORIGIN")
  <*> portal "port" <*> portal "limits" <*> portal "codeRingSeconds" <*> portal "trace"
  where
    value = setting settings
    portal, email, errors :: FromJSON a => Text -> Result a
    portal = rule settings "portal"
    email = rule settings "portal_email"
    errors = rule settings "portal_errors"
    voices = shortlisted <$> rule settings "live" "portal_voices" <*> rule settings "live" "voices"
    emails = PortalEmails <$> email "layout" <*> email "verification" <*> email "account_deleted"
      <*> email "subscription_ending" <*> email "payment_overdue"
      <*> email "registration_active" <*> email "registration_pro" <*> email "welcome_active" <*> email "welcome_pro"
    mailDomain
      | booleanSetting settings "BAERBEL_MAIL_ENABLED" == Right True = nonempty (value "BAERBEL_MAIL_DOMAIN")
      | otherwise = Nothing

-- Catalogue voices on the portal shortlist, in shortlist order. Every catalogue
-- voice stays valid as a config value.
shortlisted :: [Text] -> [LiveVoice] -> [LiveVoice]
shortlisted wanted catalogue = [voice | name <- wanted, voice <- catalogue, liveVoiceId voice == name]

callingCodes :: PortalConfig -> [Text]
callingCodes = map countryCallingCode . portalCountries

-- What the portal tells a visitor about a failure.
errorText :: PortalConfig -> Text -> Text
errorText conf code = Map.findWithDefault (portalErrorFallback conf) code (portalErrorTexts conf)
