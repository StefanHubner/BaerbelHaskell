{-# LANGUAGE LambdaCase #-}
module Baerbel.Runtime.Portal (Portal(..), application, runPortal, preparePro, activatePro) where


import Baerbel.Core.AddressBook (Contact, validateContact, vCards)
import Baerbel.Core.Config (Settings, booleanSetting, rule, setting)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.JSON (decodeUnique)
import Baerbel.Core.PhoneNumber (numberValidator)
import Baerbel.Core.Mail (Draft, emailAddress)
import Baerbel.Core.Portal
import Baerbel.Core.Revolut (Revolut, revolutSettings, webhookSubscription)
import Baerbel.Core.Routing (normalizeDestination)
import Baerbel.Core.SMS (SMSCredentials(..), Delivery(..), classify, deliveryText, smsRequest)
import Baerbel.Runtime.Accounts (issueAccountPin, randomDigits)
import Baerbel.Runtime.AddressBook (deleteContact, listContacts, saveContacts)
import Baerbel.Runtime.Effects (continue)
import Baerbel.Runtime.Error (ioResult)
import Baerbel.Runtime.HTTP (RawSend, newRawSender)
import Baerbel.Runtime.Logging (Report, withLogging)
import Baerbel.Runtime.Payments (closeAccount, paymentProgress, settleSubscription, startCheckout)
import Baerbel.Runtime.PortalGoogle
import Baerbel.Runtime.PortalStore
import Baerbel.Runtime.SES (sendEmail)
import Baerbel.Runtime.Storage (AccountStore(..), privateFile)
import Baerbel.Runtime.CodeCall (callCode)
import Baerbel.Runtime.Usage (accountLog, apiReport, toolCounts, usageReport)
import Baerbel.Core.Usage (isAdmin)
import Baerbel.Runtime.UserDatabase (removeGoogleConnection, googleCredentials)
import Baerbel.Core.Services (googleAccount, googleRequirements)
import Baerbel.Core.OAuth (checkCredentials)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Monad (forever, join, unless, when, (>=>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON(..), ToJSON, Value, encode, object, toJSON, withObject, (.:), (.=))
import Data.ByteArray.Encoding (Base(Base16), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as L
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Either (fromRight)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Types
import qualified Network.Wai as W
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (doesFileExist)
import System.FilePath ((</>), takeDirectory, takeExtension)

data Portal = Portal
  { settings :: Settings, database :: FilePath, frontend :: FilePath, origin :: Text
  , limits :: Limits, portalReport :: Report, portalEmail :: Draft -> IO (Result ()) }
data Browser = Browser
  { browserToken :: Text, browserSession :: Text, browserNow :: Int, browserRequester :: Text
  , browserTrace :: Text }
data Reply = Reply W.Response Text

data SipCredentials = SipCredentials Text Text
instance FromJSON SipCredentials where
  parseJSON = withObject "SIP credentials" (\fields -> SipCredentials <$> fields .: "username" <*> fields .: "password")

newtype VoiceChoice = VoiceChoice Text
instance FromJSON VoiceChoice where
  parseJSON = withObject "voice" (fmap VoiceChoice . (.: "voice"))

newtype DefaultLanguageChoice = DefaultLanguageChoice Text
instance FromJSON DefaultLanguageChoice where
  parseJSON = withObject "default language" (fmap DefaultLanguageChoice . (.: "defaultLanguage"))

preparePro :: FilePath -> Text -> Text -> FilePath -> IO (Result ())
preparePro db ident number file = runExceptT $ do
  did <- except (normalizeDestination number)
  raw <- ExceptT (ioResult "sip_credentials_unavailable" (B.readFile file))
  SipCredentials username password <- except (decodeUnique "invalid_sip_credentials" raw)
  let singleLine value = not (T.null value || T.any (`elem` ("\n\r" :: String)) value)
      valid = "+44" `T.isPrefixOf` did && T.length did == 13 && all singleLine [username, password]
  ExceptT (if valid then stagePro db ident did username password else pure (Left (failure "invalid_sip_assignment")))

runPortal :: Settings -> FilePath -> FilePath -> IO (Result ())
runPortal config db files = continue serve prepared
  where
    hostOrigin = setting config "PHONE_ASSISTANT_PORTAL_ORIGIN"
    prepared = (,) <$> rule config "portal" "port" <*> rule config "portal" "limits"
    traceFile = takeDirectory db </> "portal-trace.jsonl"
    serve (port, policy) = do
      opened <- privateFile traceFile
      continue (const (withLogging (Just traceFile) (start port policy))) opened
    start port policy report = do
      result <- initializePortal db >>= continue (const (withAsync (mailWorker portal) (const http)))
      either (\err -> report "portal_stopped" ["outcome" .= failureCode err]) (const (pure ())) result
      pure result
      where
        portal = Portal config db files hostOrigin policy report (sendEmail config)
        http = ioResult "portal_listener_unavailable" (Warp.runSettings listener (application portal))
        ready = do
          google <- googleConfigured config db hostOrigin
          report "portal_started" ["port" .= port, "google_configured" .= google]
        listener = Warp.setBeforeMainLoop ready (Warp.setPort port (Warp.setHost "127.0.0.1" Warp.defaultSettings))

application :: Portal -> W.Application
application portal req respond = do
  now <- floor <$> getPOSIXTime
  token <- maybe (randomToken 32) pure (requestCookie "baerbel-flow" req)
  ref <- randomToken 8
  let browser = Browser token session now requester ref
  route portal req browser >>= respond
  where
    session = fromMaybe "" (requestCookie "baerbel-session" req)
    requester = maybe (T.pack (takeWhile (/= ':') (show (W.remoteHost req)))) T.decodeLatin1 (lookup "X-Real-IP" (W.requestHeaders req))

route :: Portal -> W.Request -> Browser -> IO W.Response
route portal req browser = case (W.requestMethod req, W.pathInfo req) of
  ("GET", ["api","registration-options"]) -> traced "registration_options" (pure (ok options))
  ("GET", ["api","region"]) -> traced "region" (pure (ok region))
  ("GET", ["api","voices"]) -> traced "voices" (pure (ok (toJSON (voiceCatalog config))))
  ("GET", ["api","languages"]) -> traced "languages" (pure (ok (toJSON (languageCatalog config))))
  ("POST", ["api","revolut","webhook"]) -> traced "revolut_webhook" (revolutWebhook portal req)
  ("POST", _) | not originMatches -> traced "mutation" (pure prohibited)
  ("DELETE", _) | not originMatches -> traced "mutation" (pure prohibited)
  ("POST", ["api","registrations"]) -> traced "registration_start" (parse req (startRegistration portal browser))
  ("GET", ["api","registrations", ident]) -> traced "registration_status" (registration portal browser ident >>= reply (ok . registrationResult))
  ("POST", ["api","registrations", ident,"resend"]) -> traced "registration_resend" (resendRegistration portal browser ByText ident)
  ("POST", ["api","registrations", ident,"call"]) -> traced "registration_call" (resendRegistration portal browser ByCall ident)
  ("POST", ["api","registrations", ident,"verify"]) -> traced "registration_verify" (parse req (verify portal browser "registration" ident))
  ("POST", ["api","sign-in","challenges"]) -> traced "sign_in_start" (parse req (startSignIn portal browser))
  ("POST", ["api","sign-in","challenges", ident,"call"]) -> traced "sign_in_call" (callSignIn portal browser ident)
  ("POST", ["api","sign-in","challenges", ident,"verify"]) -> traced "sign_in_verify" (parse req (verify portal browser "signin" ident))
  ("DELETE", ["api","session"]) -> traced "sign_out" (removeSession db (browserSession browser) >>= reply (const (signedOut portal)))
  ("GET", ["api","me"]) -> traced "account" (authorized portal browser loadAccount)
  ("DELETE", ["api","me"]) -> traced "account_delete" (authorized portal browser (deleteAccount portal))
  ("GET", ["api","me","contacts"]) -> traced "contacts_list" (authorized portal browser (addressBook portal listContacts))
  ("POST", ["api","me","contacts"]) -> traced "contacts_add" (authorized portal browser (parse req . addContact portal))
  ("POST", ["api","me","contacts","import"]) -> traced "contacts_import" (authorized portal browser (importContacts portal req))
  ("DELETE", ["api","me","contacts"]) -> traced "contacts_delete" (authorized portal browser (parse req . removeContact portal))
  ("GET", ["api","admin","usage"]) -> traced "admin_usage" (authorized portal browser adminUsage)
  ("GET", ["api","admin","logs"]) -> traced "admin_logs" (authorized portal browser (admin (accountLog db (parameter "account") (parameter "level") 500)))
  ("GET", ["api","admin","tools"]) -> traced "admin_tools" (authorized portal browser (admin (toolCounts db)))
  ("GET", ["api","admin","api-usage"]) -> traced "admin_api_usage" (authorized portal browser (admin (apiReport db)))
  ("POST", ["api","me","email","challenge"]) -> traced "email_challenge" (authorized portal browser (parse req . startEmailChallenge portal browser))
  ("POST", ["api","me","email","verify"]) -> traced "email_verify" (authorized portal browser (parse req . verifyEmailChallenge portal browser))
  ("POST", ["api","me","signup-email"]) -> traced "signup_email" (authorized portal browser (parse req . sendSignupEmail portal browser))
  ("POST", ["api","me","signup-email","verify"]) -> traced "signup_email_verify" (authorized portal browser (parse req . verifySignupEmail portal browser))
  ("POST", ["api","me","phone","challenge"]) -> traced "phone_challenge" (authorized portal browser (parse req . startPhoneChallenge portal browser))
  ("POST", ["api","me","phone","verify"]) -> traced "phone_verify" (authorized portal browser (parse req . verifyPhoneChallenge portal browser))
  ("POST", ["api","me","email","username"]) -> traced "email_username" (authorized portal browser (parse req . saveEmailUsername portal))
  ("POST", ["api","me","voice"]) -> traced "voice_update" (authorized portal browser (parse req . saveVoice portal))
  ("POST", ["api","me","default-language"]) -> traced "default_language_update" (authorized portal browser (parse req . saveDefaultLanguage portal))
  ("POST", ["api","me","payment"]) -> traced "payment_start" (authorized portal browser (startPayment portal browser))
  ("GET", ["api","me","payment"]) -> traced "payment_status" (authorized portal browser (paymentStatus portal browser))
  ("GET", ["api","me","services"]) -> traced "service_status" (authorized portal browser (serviceStatuses config db >=> reply ok))
  ("POST", ["api","me","services","gmail","pin"]) -> traced "gmail_pin" (authorized portal browser (sendGmailPin portal browser))
  ("POST", ["api","me","services", name,"connect"]) -> tracedService "google_connect" name (authorized portal browser (googleStart portal browser name))
  ("GET", ["api","oauth","google","callback"]) -> callback
  ("GET", []) | desktopCallback (origin portal) query -> callback
  ("DELETE", ["api","me","services", name]) -> tracedService "google_disconnect" name (authorized portal browser (disconnect portal name))
  (_, "api" : _) -> traced "unknown_api" (pure missing)
  ("GET", path) -> responseOnly <$> static portal browser path
  _ -> pure (responseOnly missing)
  where
    config = settings portal
    db = database portal
    offered = fromRight [] (rule config "portal" "pro_number_countries") :: [Text]
    prices = fromRight Map.empty (rule config "portal" "prices") :: Map.Map Text Value
    options = object ["countries" .= signupCountries config, "plans" .= (["standard","pro"] :: [Text]), "prices" .= prices
      , "proCountries" .= [country | country <- signupCountries config, countryCode country `elem` offered]]
    -- CloudFront names the visitor's country; the landing page shows the prices in its currency.
    viewer = maybe "" T.decodeLatin1 (lookup "CloudFront-Viewer-Country" (W.requestHeaders req))
    fallback = fromRight "" (rule config "portal" "fallback_currency")
    currency = visitorCurrency (signupCountries config) fallback viewer
    region = object ["currency" .= currency, "prices" .= Map.lookup currency prices]
    expectedOrigin = Just (T.encodeUtf8 (origin portal))
    originMatches = lookup "Origin" (W.requestHeaders req) == expectedOrigin
    prohibited = problem (failure "invalid_origin")
    missing = problem (failure "not_found")
    -- Only listed admin phones see it; to anyone else the endpoint does not exist.
    adminUsage = admin (usageReport db)
    admin :: ToJSON a => IO (Result a) -> WebSession -> IO Reply
    admin load session = do
      account <- activeAccountFor db session
      if either (const False) (isAdmin (setting config "PHONE_ASSISTANT_PORTAL_ADMINS") . accountStoreId) account
        then load >>= reply (ok . toJSON)
        else pure missing
    parameter key = maybe "" T.decodeUtf8Lenient (join (lookup key (W.queryString req)))
    loadAccount session = accountView db (sessionPhone session) (mailDomain config) >>= reply (ok . toJSON . effective)
    -- Report the effective voice and language: the user's choice, else the configured default.
    effective account = account
      { viewVoice = orDefault (viewVoice account) "OPENAI_LIVE_VOICE"
      , viewDefaultLanguage = orDefault (viewDefaultLanguage account) "PHONE_ASSISTANT_DEFAULT_LANGUAGE" }
    orDefault value key = if T.null value then setting config key else value
    traced operation = track operation []
    query = W.queryString req
    callback = traced "google_callback" (googleCallback portal browser (W.rawPathInfo req) query)
    tracedService operation name = track operation fields
      where fields = either (const []) (const ["service" .= name]) (googleAccount name)
    track operation fields action = do
      Reply response outcome <- action
      let ref = browserTrace browser
          info = ["request_id" .= ref, "operation" .= (operation :: Text), "status" .= statusCode (W.responseStatus response), "outcome" .= outcome]
          traceHeader = ("X-Baerbel-Request-Id", T.encodeUtf8 ref)
      portalReport portal "portal_request" (info ++ fields)
      pure (W.mapResponseHeaders (traceHeader :) response)

startRegistration :: Portal -> Browser -> Signup -> IO Reply
startRegistration portal browser fields = do
  ident <- randomToken 16
  let checked = do
        validate <- numberValidator (settings portal)
        reg <- validateSignup countries validate ident fields
        prefix <- proPrefix countries offered (registrationPlan reg) fields
        pure reg {registrationPrefix = prefix}
  either (pure . problem) send checked
  where
    offered = fromRight [] (rule (settings portal) "portal" "pro_number_countries")
    countries = signupCountries (settings portal)
    send reg = requestCode portal browser ByText "registration" (registrationId reg) (registrationPhone reg) (Just reg)
      (registrationResult reg)

registration :: Portal -> Browser -> Text -> IO (Result Registration)
registration portal browser ident = runExceptT $ do
  session <- ExceptT (currentSession portal browser)
  ExceptT (visibleRegistration (database portal) ident (browserToken browser) session)

-- How the code reaches the phone: a text, or a call that reads it out.
-- Landlines always get the call.
data Channel = ByText | ByCall deriving (Eq)

resendRegistration :: Portal -> Browser -> Channel -> Text -> IO Reply
resendRegistration portal browser channel ident = registration portal browser ident >>= \case
  Right reg | registrationStatus reg == "awaiting_verification" ->
    requestCode portal browser channel "registration" ident (registrationPhone reg) Nothing (registrationResult reg)
  Right _ -> pure (problem (failure "verification_invalid"))
  Left err -> pure (problem err)

startSignIn :: Portal -> Browser -> Mobile -> IO Reply
startSignIn portal browser input = either (pure . problem) send checked
  where
    checked = numberValidator (settings portal) >>= \validate -> validateMobile (signupCountries (settings portal)) validate input
    send phone = do
      ident <- randomToken 16
      let result = object ["id" .= ident]
      requestCode portal browser ByText "signin" ident phone Nothing result

-- A new code for the same sign-in, read out by phone.
callSignIn :: Portal -> Browser -> Text -> IO Reply
callSignIn portal browser ident = codePhone (database portal) ident "signin" (browserToken browser) >>= \case
  Right phone -> requestCode portal browser ByCall "signin" ident phone Nothing (object ["id" .= ident])
  Left err -> pure (problem err)

requestCode :: Portal -> Browser -> Channel -> Text -> Text -> Text -> Maybe Registration -> Value -> IO Reply
requestCode portal browser channel kind ident phone signup payload = do
  code <- T.decodeUtf8 <$> randomDigits 6
  let attempt = newAttempt browser kind ident code
  result <- runExceptT $ do
    send <- ExceptT (reserveCode (database portal) (limits portal) medium (browserRequester browser) phone attempt signup)
    ExceptT (if send then notify code else pure (Right ()))
  reply (const response) result
  where
    byCall = channel == ByCall || landline phone
    medium | byCall = "call"
           | otherwise = "text"
    notify code = do
      delivered <- if byCall then callCode (settings portal) phone code else deliverCode (settings portal) phone code
      let outcome = either failureCode deliveryText delivered
      portalReport portal (if byCall then "portal_code_call" else "portal_sms") ["request_id" .= browserTrace browser, "flow" .= kind, "outcome" .= outcome]
      pure (if kind == "signin" then Right () else delivered >>= accepted)
    accepted Failed = Left (failure "sms_unavailable")
    accepted _ = Right ()
    response = json status202 [cookie portal "baerbel-flow" (browserToken browser) (limitSessionSeconds (limits portal))] payload

deliverCode :: Settings -> Text -> Text -> IO (Result Delivery)
deliverCode config phone code
  | T.null username || T.null password = pure (Left (failure "sms_unavailable"))
  | otherwise = continue deliver (rule config "sms" "transport")
  where
    username = setting config "PHONE_ASSISTANT_SMS_USERNAME"
    password = setting config "PHONE_ASSISTANT_SMS_PASSWORD"
    credentials = SMSCredentials username password phone
    message = "Your Bärbel verification code is " <> code <> "."
    deliver rules = do
      sender <- newRawSender
      response <- sender (smsRequest rules credentials message)
      pure (Right (either (const Uncertain) (classify rules) response))

verify :: Portal -> Browser -> Text -> Text -> Code -> IO Reply
verify portal browser kind ident (Code code)
  | not (validCode 6 code) = pure (problem (failure "verification_invalid"))
  | otherwise = do
      token <- randomToken 32
      result <- verifyCode (database portal) policy (newAttempt browser kind ident code) token
      reply (response token) result
  where
    policy = limits portal
    response token result = json status200 [cookie portal "baerbel-session" token (limitSessionSeconds policy)] payload
      where payload = maybe (object []) registrationResult result

newAttempt :: Browser -> Text -> Text -> Text -> CodeAttempt
newAttempt browser kind ident code = CodeAttempt ident kind token (codeDigest token code) (browserNow browser)
  where token = browserToken browser

authorized :: Portal -> Browser -> (WebSession -> IO Reply) -> IO Reply
authorized portal browser action = currentSession portal browser >>= \case
  Right (Just session) -> action session
  Right Nothing -> pure (problem (failure "sign_in_required"))
  Left err -> pure (problem err)

addressBook :: ToJSON a => Portal -> (AccountStore -> IO (Result a)) -> WebSession -> IO Reply
addressBook portal action session = do
  owner <- activeAccountFor (database portal) session
  result <- continue action owner
  reply (ok . toJSON) result

addContact :: Portal -> WebSession -> Contact -> IO Reply
addContact portal session entry = addressBook portal save session
  where
    checked = do
      validate <- numberValidator (settings portal)
      validateContact (callingCodes (settings portal)) validate (sessionPhone session) entry
    save store = continue (saveContacts store 0 . pure) checked

removeContact :: Portal -> WebSession -> Contact -> IO Reply
removeContact portal session entry = addressBook portal remove session
  where remove store = fmap (\count -> object ["removed" .= count]) <$> deleteContact store entry

importContacts :: Portal -> W.Request -> WebSession -> IO Reply
importContacts portal req session = addressBook portal save session
  where
    save store = do
      bytes <- readBody req 524288
      continue (persist store) (bytes >>= parseVCards)
    parseVCards bytes = do
      text <- either (const (Left (failure "invalid_vcard"))) Right (T.decodeUtf8' bytes)
      cards <- vCards text
      validate <- numberValidator (settings portal)
      let valid entry = either (const Nothing) Just (validateContact (callingCodes (settings portal)) validate (sessionPhone session) entry)
          entries = mapMaybe (>>= valid) cards
      pure (length cards - length entries, entries)
    persist store (skipped, entries) = saveContacts store skipped entries

signupCountries :: Settings -> [Country]
signupCountries config = fromRight [] (rule config "portal" "countries")

callingCodes :: Settings -> [Text]
callingCodes = map countryCallingCode . signupCountries

mailDomain :: Settings -> Maybe Text
mailDomain config
  | booleanSetting config "BAERBEL_MAIL_ENABLED" == Right True = nonempty name
  | otherwise = Nothing
  where name = setting config "BAERBEL_MAIL_DOMAIN"

startEmailChallenge :: Portal -> Browser -> WebSession -> PersonalEmail -> IO Reply
startEmailChallenge portal browser session (PersonalEmail input) = emailChallenge portal session input reserve
  where reserve email = fmap (email <$) . reserveEmailCode (database portal) (limits portal) session (browserNow browser) email

-- After the phone, the signup's email address gets its code.
sendSignupEmail :: Portal -> Browser -> WebSession -> PersonalEmail -> IO Reply
sendSignupEmail portal browser session (PersonalEmail input) =
  emailChallenge portal session input (reserveSignupEmailCode (database portal) (limits portal) session (browserNow browser))

-- A valid address gets a code; the reservation returns the address it went to.
emailChallenge :: Portal -> WebSession -> Text -> (Text -> Text -> IO (Result Text)) -> IO Reply
emailChallenge portal session input reserve = either (pure . problem) (emailCode portal session . reserve) (validatePersonalEmail input)

verifySignupEmail :: Portal -> Browser -> WebSession -> Code -> IO Reply
verifySignupEmail portal browser session (Code code)
  | not (validCode 6 code) = pure (problem (failure "verification_invalid"))
  | otherwise = verifySignupEmailCode (database portal) (limits portal) session (browserNow browser) code
      >>= reply (\status -> ok (object ["status" .= status]))

-- A six-digit code, reserved first so its limits apply, then emailed through SES to the address the reservation names.
emailCode :: Portal -> WebSession -> (Text -> IO (Result Text)) -> IO Reply
emailCode portal session reserve = runExceptT send >>= reply (const (json status202 [] (object [])))
  where
    send = do
      _ <- except (requireMail portal)
      code <- T.decodeUtf8 <$> lift (randomDigits 6)
      address <- ExceptT (reserve (codeDigest (sessionKey session) code))
      draft <- except (portalTemplate portal "verification" [("code", code), ("minutes", minutes)] address)
      ExceptT (portalEmail portal draft)
    minutes = T.pack (show (limitCodeSeconds (limits portal) `div` 60))

-- An email from its config/instructions template; the layout links back to the portal.
portalTemplate :: Portal -> Text -> [(Text, Text)] -> Text -> Result Draft
portalTemplate portal key values recipient = render <$> rule config "portal_email" "layout" <*> rule config "portal_email" key
  where
    config = settings portal
    render layout template = renderEmail layout template (("site", origin portal) : values) recipient

verifyEmailChallenge :: Portal -> Browser -> WebSession -> Code -> IO Reply
verifyEmailChallenge portal browser session (Code code) = runExceptT verifyAddress >>= reply render
  where
    verifyAddress = do
      _ <- except (requireMail portal)
      _ <- except (if validCode 6 code then Right () else Left (failure "verification_invalid"))
      ExceptT (verifyEmailCode (database portal) (limits portal) session (browserNow browser) code)
    render email = ok (object ["email" .= email])

-- The code goes to the new number; the change happens only on its return.
startPhoneChallenge :: Portal -> Browser -> WebSession -> Mobile -> IO Reply
startPhoneChallenge portal browser session input = runExceptT send >>= reply (const accepted)
  where
    send = do
      phone <- except (numberValidator (settings portal) >>= \validate -> validateMobile (signupCountries (settings portal)) validate input)
      code <- T.decodeUtf8 <$> lift (randomDigits 6)
      ExceptT (reservePhoneCode (database portal) (limits portal) session (browserNow browser) phone (codeDigest (sessionKey session) code))
      delivered <- ExceptT (deliverCode (settings portal) phone code)
      except (if delivered == Failed then Left (failure "sms_unavailable") else Right ())
    accepted = json status202 [] (object [])

verifyPhoneChallenge :: Portal -> Browser -> WebSession -> Code -> IO Reply
verifyPhoneChallenge portal browser session (Code code)
  | not (validCode 6 code) = pure (problem (failure "verification_invalid"))
  | otherwise = verifyPhoneCode (database portal) (limits portal) session (browserNow browser) code
      >>= reply (\phone -> ok (object ["phone" .= phone]))

saveEmailUsername :: Portal -> WebSession -> EmailUsername -> IO Reply
saveEmailUsername portal session (EmailUsername input) = runExceptT save >>= reply render
  where
    save = do
      domain <- except (requireMail portal)
      reserved <- except (rule (settings portal) "portal" "reserved_email_usernames")
      username <- except (validateEmailUsername reserved input)
      prefix <- ExceptT (chooseEmailUsername (database portal) session username)
      pure (emailAddress domain prefix)
    render address = ok (object ["baerbelEmail" .= address])

-- Voices offered in the portal: catalogue entries on rules.live.portal_voices,
-- in shortlist order. Every catalogue voice stays valid as a config value.
voiceCatalog :: Settings -> [LiveVoice]
voiceCatalog config = [voice | wanted <- shortlist, voice <- catalogue, liveVoiceId voice == wanted]
  where
    catalogue = fromRight [] (rule config "live" "voices")
    shortlist = fromRight [] (rule config "live" "portal_voices") :: [Text]

languageCatalog :: Settings -> [LiveLanguage]
languageCatalog config = fromRight [] (rule config "live" "languages")

saveVoice :: Portal -> WebSession -> VoiceChoice -> IO Reply
saveVoice portal session (VoiceChoice choice) = saveChoice portal session "OPENAI_LIVE_VOICE" "invalid_voice"
  (map liveVoiceId (voiceCatalog (settings portal))) choice

saveDefaultLanguage :: Portal -> WebSession -> DefaultLanguageChoice -> IO Reply
saveDefaultLanguage portal session (DefaultLanguageChoice choice) = saveChoice portal session "PHONE_ASSISTANT_DEFAULT_LANGUAGE" "invalid_default_language"
  (map liveLanguageId (languageCatalog (settings portal))) choice

-- Store a per-user setting only when it names an entry of its config catalogue.
saveChoice :: Portal -> WebSession -> Text -> Text -> [Text] -> Text -> IO Reply
saveChoice portal session name problemCode allowed choice
  | choice `notElem` allowed = pure (problem (failure problemCode))
  | otherwise = do
      owner <- activeAccountFor (database portal) session
      result <- continue (\store -> setUserSetting store name choice) owner
      reply (const (ok (object ["setting" .= name, "value" .= choice]))) result

-- Card payments need the Revolut settings and an HTTP client.
payments :: Portal -> (RawSend -> Revolut -> IO (Result a)) -> IO (Result a)
payments portal action = do
  deliver <- newRawSender
  continue (action deliver) (revolutSettings (settings portal))

startPayment :: Portal -> Browser -> WebSession -> IO Reply
startPayment portal browser session = payments portal start >>= reply (ok . toJSON)
  where start deliver api = startCheckout deliver api (database portal) (browserNow browser) session

paymentStatus :: Portal -> Browser -> WebSession -> IO Reply
paymentStatus portal browser session = payments portal progress >>= reply (\status -> ok (object ["status" .= status]))
  where progress deliver api = paymentProgress deliver api (database portal) (browserNow browser) session

-- Deleting cancels the Revolut subscription first, then removes the account and signs the browser out.
deleteAccount :: Portal -> WebSession -> IO Reply
deleteAccount portal session = do
  deliver <- newRawSender
  closed <- closeAccount deliver (revolutSettings (settings portal)) (database portal) session
  traverse_ (confirmClosure portal) closed
  reply (const (signedOut portal)) closed

-- The customer hears that the account and its subscription have ended; a failed email does not undo either.
confirmClosure :: Portal -> Registration -> IO ()
confirmClosure portal reg = do
  sent <- either (pure . Left) (portalEmail portal) draft
  portalReport portal "portal_account_closed" ["outcome" .= either failureCode (const ("sent" :: Text)) sent]
  where
    draft = maybe (Left (failure "invalid_email")) (portalTemplate portal "account_deleted" [("name", registrationName reg)]) (registrationEmail reg)

signedOut :: Portal -> Reply
signedOut portal = normal (W.responseLBS status204 [cookie portal "baerbel-session" "" 0, (hCacheControl, "no-store")] "")

-- Revolut's signed event only names a subscription; its state is read back from Revolut.
revolutWebhook :: Portal -> W.Request -> IO Reply
revolutWebhook portal req = do
  now <- floor . (* 1000) <$> getPOSIXTime
  body <- readBody req 65536
  webhookReply <$> payments portal (handle now body)
  where
    header name = fromMaybe "" (lookup name (W.requestHeaders req))
    signed api now body = body >>= webhookSubscription api now (header "Revolut-Request-Timestamp") (header "Revolut-Signature")
    settle deliver api now = maybe (pure (Right Nothing)) (settleSubscription deliver api (database portal) (fromInteger (now `div` 1000)))
    handle now body deliver api = continue (settle deliver api now) (signed api now body)

-- Revolut retries a 4XX reply three more times, ten minutes apart.
webhookReply :: Result (Maybe Text) -> Reply
webhookReply (Right status) = withOutcome (fromMaybe "ignored" status) (normal (W.responseLBS status204 [] ""))
webhookReply (Left err) = withOutcome code (normal (W.responseLBS status [] ""))
  where
    code = failureCode err
    status | code == "webhook_unsigned" = status401
           | otherwise = status429

requireMail :: Portal -> Result Text
requireMail = maybe (Left (failure "email_unavailable")) Right . mailDomain . settings

currentSession :: Portal -> Browser -> IO (Result (Maybe WebSession))
currentSession portal browser
  | T.null (browserSession browser) = pure (Right Nothing)
  | otherwise = loadSession (database portal) (browserNow browser) (browserSession browser)

googleStart :: Portal -> Browser -> Text -> WebSession -> IO Reply
googleStart portal browser name session = do
  state <- randomToken 32
  verifier <- randomToken 32
  result <- startGoogle (settings portal) (database portal) (origin portal) session (browserNow browser) name state verifier
  reply (\url -> ok (object ["url" .= url])) result

googleCallback :: Portal -> Browser -> ByteString -> Query -> IO Reply
googleCallback portal browser path query = currentSession portal browser >>= \case
  Right (Just session) -> do
    result <- finishGoogle newRawSender (settings portal) (database portal) (origin portal) session (browserNow browser) path query
    pure (either failed (const (redirect "/account.html?google=connected")) result)
  Right Nothing -> pure (withOutcome "sign_in_required" (redirect "/login.html"))
  Left err -> pure (withOutcome (failureCode err) (redirect "/login.html"))
  where
    failed err = withOutcome (failureCode err) (redirect (rejected err))
    rejected err = case failureCode err of
      "authorization_scopes_mismatch" -> "/account.html?google=permissions"
      "authorization_declined" -> "/account.html?google=declined"
      _ -> "/account.html?google=failed"

disconnect :: Portal -> Text -> WebSession -> IO Reply
disconnect portal name session = runExceptT remove >>= reply (const (ok (object [])))
  where
    remove = do
      _ <- except (googleAccount name)
      (user, _) <- ExceptT (enterpriseUserFor db session)
      ExceptT (removeGoogleConnection (AccountStore db user) name)
    db = database portal

sendGmailPin :: Portal -> Browser -> WebSession -> IO Reply
sendGmailPin portal browser session = runExceptT send >>= reply (const (ok (object [])))
  where
    config = settings portal
    db = database portal
    send = do
      (user, _) <- ExceptT (enterpriseUserFor db session)
      let store = AccountStore db user
          phone = sessionPhone session
      (rules, required, allowed) <- except (googleAccount "gmail" >>= googleRequirements config)
      stored <- ExceptT (googleCredentials store "gmail")
      grant <- except (maybe (Left (failure "gmail_not_connected")) Right stored)
      _ <- except (checkCredentials rules required allowed grant)
      let recent = browserNow browser - sessionTime session <= limitGmailReauthSeconds (limits portal)
      _ <- except (if recent then Right () else Left (failure "reauthentication_required"))
      ExceptT (issueAccountPin store config phone)

registrationResult :: Registration -> Value
registrationResult reg = object ["id" .= registrationId reg, "status" .= registrationStatus reg]

randomToken :: Int -> IO Text
randomToken count = do
  bytes <- getRandomBytes count :: IO ByteString
  pure (T.decodeUtf8 (convertToBase Base16 bytes))

parse :: FromJSON a => W.Request -> (a -> IO Reply) -> IO Reply
parse req action = do
  body <- readBody req 4096
  either (pure . problem) action (body >>= decodeUnique "invalid_input")

readBody :: W.Request -> Int -> IO (Result ByteString)
readBody req remaining = do
  chunk <- W.getRequestBodyChunk req
  case B.length chunk of
    0 -> pure (Right B.empty)
    size | size <= remaining -> fmap (B.append chunk) <$> readBody req (remaining - size)
    _ -> pure (Left (failure "invalid_input"))

requestCookie :: ByteString -> W.Request -> Maybe Text
requestCookie name req = do
  header <- lookup hCookie (W.requestHeaders req)
  value <- lookup name (map part (B.split 59 header))
  let token = T.decodeLatin1 value
  if T.length token == 64 && T.all (\char -> char `elem` ("0123456789abcdef" :: String)) token then Just token else Nothing
  where
    part value = (key, B.drop 1 rest)
      where (key, rest) = B.break (== 61) (B.dropWhile (== 32) value)

cookie :: Portal -> ByteString -> Text -> Int -> Header
cookie portal name token ttl = ("Set-Cookie", value)
  where
    value = name <> "=" <> T.encodeUtf8 token <> "; Path=/; HttpOnly; SameSite=Lax; Max-Age=" <> age <> secure
    age = T.encodeUtf8 (T.pack (show ttl))
    secure | "https://" `T.isPrefixOf` origin portal = "; Secure"
           | otherwise = ""

static :: Portal -> Browser -> [Text] -> IO Reply
static portal browser path = case path of
  "de" : page -> translated "de/" page
  ["admin.html"] -> protected "" "admin.html"
  ["checkout-return.html"] -> protected "" "checkout-return.html"
  ["application", name] | name `elem` ["api.js","portal.js","admin.js","status.js","say.js","de.js","prices.js"] -> file (T.unpack (T.intercalate "/" path))
  "designs" : asset | not (null asset) && all safe asset -> file (T.unpack (T.intercalate "/" path))
  page -> translated "" page
  where
    -- The German pages mirror the English ones under /de/.
    translated language page = case page of
      ["account.html"] -> protected language "account.html"
      [name] | name `elem` ["index.html","register.html","login.html"] -> file (T.unpack (language <> name))
      _ | page `elem` [[], [""]] -> file (T.unpack (language <> "index.html"))
      _ -> pure (problem (failure "not_found"))
    protected language name = currentSession portal browser >>= \case
      Right (Just _) -> file (T.unpack (language <> name))
      _ -> pure (redirect (T.encodeUtf8 ("/" <> language <> "login.html")))
    file name = do
      let full = frontend portal </> name
      exists <- doesFileExist full
      pure (if exists then normal (W.responseFile status200 (headers (mime name)) full Nothing) else problem (failure "not_found"))
    safe part = not (T.null part || "." `T.isPrefixOf` part) && T.all (/= '/') part

mime :: FilePath -> ByteString
mime name = case takeExtension name of
  ".html" -> "text/html; charset=utf-8"
  ".js" -> "text/javascript; charset=utf-8"
  ".css" -> "text/css; charset=utf-8"
  ".otf" -> "font/otf"
  ".ttf" -> "font/ttf"
  ".svg" -> "image/svg+xml"
  ".png" -> "image/png"
  ".ico" -> "image/x-icon"
  _ -> "application/octet-stream"

normal :: W.Response -> Reply
normal response = Reply response "ok"

responseOnly :: Reply -> W.Response
responseOnly (Reply response _) = response

withOutcome :: Text -> Reply -> Reply
withOutcome outcome (Reply response _) = Reply response outcome

reply :: (a -> Reply) -> Result a -> IO Reply
reply render = pure . either problem render

ok :: Value -> Reply
ok = json status200 []

json :: Status -> ResponseHeaders -> Value -> Reply
json status extra value = normal (W.responseLBS status (headers "application/json" ++ extra) (encode value))

redirect :: ByteString -> Reply
redirect url = normal (W.responseLBS status303 [(hLocation, url), (hCacheControl, "no-store"), ("Referrer-Policy", "no-referrer")] L.empty)

headers :: ByteString -> ResponseHeaders
headers kind = [(hContentType, kind), (hCacheControl, "no-store"), ("Referrer-Policy", "same-origin"), ("X-Content-Type-Options", "nosniff")]

problem :: Failure -> Reply
problem err = withOutcome code (json status [] payload)
  where
    code = failureCode err
    payload = object ["code" .= code, "message" .= message]
    (status, message) = case code of
      "invalid_origin" -> (status403, "Please reload this page and try again.")
      "sign_in_required" -> (status401, "Please sign in to continue.")
      "reauthentication_required" -> (status403, "Please sign in again before requesting a Gmail PIN.")
      "verification_invalid" -> (status400, "That code is incorrect or has expired. Request a new code if needed.")
      "verification_rate_limited" -> (status429, "Please wait before requesting another code.")
      "invalid_name" -> (status400, "Enter the name Bärbel should use.")
      "invalid_contact_name" -> (status400, "Enter the contact’s name.")
      "invalid_contact_number" -> (status400, "Enter a valid phone number with its country or area code.")
      "invalid_contact_label" -> (status400, "Use up to 40 characters for the phone label.")
      "invalid_vcard" -> (status400, "Choose a readable vCard (.vcf) file.")
      "invalid_email" -> (status400, "Enter a valid email address.")
      "invalid_personal_email" -> (status400, "Enter a valid personal email address.")
      "invalid_email_username" -> (status400, "Use letters, numbers, dots, hyphens or underscores. Start and end with a letter or number.")
      "email_username_taken" -> (status409, "That username is taken. Choose another one.")
      "reserved_email_username" -> (status409, "That username is reserved. Choose another one.")
      "email_username_already_set" -> (status409, "Your Bärbel email username has already been set.")
      "invalid_mobile" -> (status400, "Enter a valid mobile number for the selected country.")
      "phone_in_use" -> (status409, "That number is already registered with Bärbel.")
      "phone_change_unavailable" -> (status409, "Accounts with their own number change their phone through us. Please get in touch.")
      "invalid_country" -> (status400, "Choose a supported country.")
      "invalid_plan" -> (status400, "Choose Standard or Pro.")
      "invalid_pro_country" -> (status400, "Choose the country for your Pro number.")
      "invalid_pro_area" -> (status400, "Enter the UK area code for your Pro number, such as 117 for Bristol.")
      "invalid_input" -> (status400, "Check the details you entered and try again.")
      "invalid_voice" -> (status400, "Choose an available voice.")
      "invalid_default_language" -> (status400, "Choose an available default language.")
      "registration_not_found" -> (status404, "This registration has expired or belongs to another browser.")
      "account_not_found" -> (status404, "There is no Bärbel account for this number. Register to create one.")
      "account_not_active" -> (status409, "Email setup is available after your account is active.")
      "not_found" -> (status404, "This page is unavailable.")
      "enterprise_required" -> (status403, "Google services are available on Enterprise accounts.")
      "gmail_not_connected" -> (status409, "Connect Gmail before requesting a PIN.")
      "google_unconfigured" -> (status503, "Google sign-in has not been configured for this portal.")
      "google_client_ambiguous" -> (status503, "The portal has more than one saved Google client. Set up a Google web client to continue.")
      "pin_sms_uncertain" -> (status503, "We could not confirm delivery of your Gmail PIN. Please try again later.")
      "pin_sms_failed" -> (status503, "We could not send your Gmail PIN. Please try again later.")
      "sms_unavailable" -> (status503, "We could not send a verification text. Please try again later.")
      "email_unavailable" -> (status503, "Email verification is unavailable.")
      "ses_not_configured" -> (status503, "Email verification is unavailable.")
      "ses_identity_unverified" -> (status503, "Amazon SES requires a verified sender and, in sandbox mode, a verified recipient.")
      "ses_access_denied" -> (status503, "Amazon SES denied access to the mail service.")
      "ses_send_rejected" -> (status503, "We could not send the verification email. Please try again later.")
      "sip_number_in_use" -> (status409, "That number is already in use.")
      "code_call_unavailable" -> (status400, "We can only call UK numbers with the code. Please use the text message.")
      "payments_unconfigured" -> (status503, "Card payments are not available yet.")
      "revolut_unavailable" -> (status503, "We could not reach our payment provider. Please try again.")
      "payment_not_required" -> (status409, "There is no payment due on this account.")
      "email_not_required" -> (status409, "There is no email to verify on this account.")
      "account_closure_unavailable" -> (status409, "Please email us at hello@baerbel.io to close this account.")
      "usage_unavailable" -> (status503, "The usage figures could not be read from the user database.")
      "account_log_unavailable" -> (status503, "The account logs could not be read from the user database.")
      _ -> (status503, "Something went wrong. Please try again later.") :: (Status, Text)

-- Operator emails go through SES to the configured mail forwarding address.
mailWorker :: Portal -> IO ()
mailWorker portal = either unconfigured (forever . deliver) (rule (settings portal) "mail_forwarding" "to")
  where
    db = database portal
    unconfigured err = portalReport portal "portal_mail" ["outcome" .= failureCode err]
    -- The operator hears of every settled registration; the customer is welcomed at their verified address.
    deliver operator = do
      worked <- mapM handle [(operatorMail, \item -> Right (operatorTemplate item, operator)), (welcomeMail, welcome)]
      unless (or worked) (threadDelay 5000000)
    welcome item = maybe (Left (failure "invalid_email")) (\email -> Right (welcomeTemplate item, email)) (mailEmail item)
    handle (queue, target) = claimMail db queue >>= \case
      Right (Just item) -> send queue (target item) item >> pure True
      _ -> pure False
    send queue target item = do
      result <- either (pure . Left) (\(key, recipient) -> either (pure . Left) (portalEmail portal) (portalTemplate portal key (values item) recipient)) target
      let status = deliveryStatus result
      saved <- finishMail db queue (mailId item) status
      portalReport portal "portal_mail" ["queue" .= queueName queue, "outcome" .= either failureCode (const status) saved, "delivery" .= either failureCode (const "accepted") result]
      when (status == "pending") (threadDelay 30000000)
    values item = [("name", mailName item), ("plan", mailPlan item), ("status", mailStatus item), ("registration", mailId item)
      , ("prefix", fromMaybe "" (mailPrefix item)), ("number", fromMaybe "" (mailNumber item))
      , ("address", fromMaybe "" (emailAddress <$> mailDomain (settings portal) <*> mailAddress item))
      , ("mobile", T.take 3 (mailPhone item) <> " … " <> T.takeEnd 4 (mailPhone item))]
    operatorTemplate item = case mailStatus item of
      "pending_provisioning" -> "registration_pro"
      _ -> "registration_standard"
    welcomeTemplate item = case mailStatus item of
      "pending_provisioning" -> "welcome_pro"
      _ -> "welcome_standard"
