{-# LANGUAGE LambdaCase #-}
module Baerbel.Runtime.Portal (Portal(..), application, runPortal) where


import Data.Bifunctor (first)
import Baerbel.Core.AddressBook (Contact, validateContact, vCards)
import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Config (Settings)
import Baerbel.Core.Error (failure, Failure(..), orFailure, Result)
import Baerbel.Core.JSON (decodeUnique)
import Baerbel.Core.Mail (Draft, emailAddress)
import Baerbel.Core.Portal
import Baerbel.Core.Portal.Revolut (Revolut, webhookSubscription)
import qualified Baerbel.Core.Accounts as Accounts
import Baerbel.Core.Portal.Config
import Baerbel.Core.Protocol (applyInstructions)
import Baerbel.Core.SMS (Delivery(..), Gateway(..), addressed, deliveryText)
import Baerbel.Runtime.Accounts (issueAccountPin)
import Baerbel.Runtime.Store.AddressBook (deleteContact, listContacts, saveContacts)
import Baerbel.Runtime.Effects (Run)
import Baerbel.Runtime.Error (ioResult)
import Baerbel.Runtime.Port.HTTP (RawSend, newClient, rawSend)
import Baerbel.Runtime.Logging (Report, withLogging)
import Baerbel.Runtime.Portal.Payments (cancelSubscription, closeAccount, paymentProgress, settleSubscription, startCheckout)
import Baerbel.Runtime.Portal.Google
import Baerbel.Runtime.Store.Portal
import Baerbel.Runtime.Store.Mailbox (ensureAccountMailboxes)
import Baerbel.Core.Mailbox (validateEmailUsername)
import Baerbel.Runtime.SES (sendEmail)
import Baerbel.Runtime.Storage (privateFile)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Portal.CodeCall (callCode)
import Baerbel.Runtime.Store.Trace (callTranscript, transcriptCalls)
import Baerbel.Runtime.Store.Usage (accountLabels, accountLog, apiReport, toolCounts, usageReport)
import Baerbel.Core.Usage (isAdmin)
import Baerbel.Runtime.Store.Accounts (removeGoogleConnection, googleCredentials)
import Baerbel.Core.Services (googleAccount, googleRequirements)
import Baerbel.Core.OAuth (checkCredentials)
import Baerbel.Runtime.Random (randomDigits, randomHex)
import Baerbel.Runtime.SMS (sendSms)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_, withAsync)
import Control.Monad (forever, join, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson (FromJSON(..), ToJSON, Value, encode, object, toJSON, withObject, (.:), (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as L
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import Network.HTTP.Types
import qualified Network.Wai as W
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (doesFileExist)
import System.FilePath ((</>), takeExtension)

data Portal = Portal
  { setup :: PortalConfig, database :: Database, frontend :: FilePath
  , portalReport :: Report, portalEmail :: Draft -> IO (Result ()), portalSend :: RawSend }

origin :: Portal -> Text
origin = portalOrigin . setup

limits :: Portal -> Limits
limits = portalLimits . setup
data Browser = Browser
  { browserToken :: Text, browserSession :: Text, browserNow :: Int, browserRequester :: Text
  , browserTrace :: Text }
data Reply = Reply W.Response Text | Problem Failure

newtype VoiceChoice = VoiceChoice Text
instance FromJSON VoiceChoice where
  parseJSON = withObject "voice" (fmap VoiceChoice . (.: "voice"))

newtype DefaultLanguageChoice = DefaultLanguageChoice Text
instance FromJSON DefaultLanguageChoice where
  parseJSON = withObject "default language" (fmap DefaultLanguageChoice . (.: "defaultLanguage"))

runPortal :: Settings -> Database -> FilePath -> IO (Result ())
runPortal config db files = runExceptT $ except (parsePortal config) >>= prepare
  where
    prepare parsed = ExceptT (privateFile (portalTrace parsed)) *> lift newClient >>= listen parsed . rawSend
    listen parsed deliver = ExceptT (withLogging (Just (portalTrace parsed)) (start parsed deliver))
    start parsed deliver report = runExceptT serve >>= stopped
      where
        serve = ExceptT (ensureAccountMailboxes db) *> ExceptT (withAsync workers (const http))
        workers = concurrently_ (mailWorker portal) (billingWorker portal)
        stopped result@(Left err) = result <$ report "portal_stopped" ["outcome" .= failureCode err]
        stopped result = pure result
        portal = Portal parsed db files report (sendEmail deliver (portalMailer parsed)) deliver
        port = portalPort parsed
        http = ioResult "portal_listener_unavailable" (Warp.runSettings listener (application portal))
        ready = googleConfigured parsed db (portalOrigin parsed) >>= started
        started google = report "portal_started" ["port" .= port, "google_configured" .= google]
        listener = Warp.setBeforeMainLoop ready (Warp.setPort port (Warp.setHost "127.0.0.1" Warp.defaultSettings))

application :: Portal -> W.Application
application portal req respond = browser >>= route portal req >>= respond
  where
    browser = identify <$> getPOSIXTime <*> flow <*> randomHex 8
    identify now token = Browser token session (floor now) requester
    flow = maybe (randomHex 32) pure (requestCookie "baerbel-flow" req)
    session = fromMaybe "" (requestCookie "baerbel-session" req)
    requester = maybe (T.pack (takeWhile (/= ':') (show (W.remoteHost req)))) T.decodeLatin1 (lookup "X-Real-IP" (W.requestHeaders req))

route :: Portal -> W.Request -> Browser -> IO W.Response
route portal req browser = case (W.requestMethod req, W.pathInfo req) of
  ("GET", ["api","registration-options"]) -> traced "registration_options" (pure (ok options))
  ("GET", ["api","region"]) -> traced "region" (pure (ok region))
  ("GET", ["api","voices"]) -> traced "voices" (pure (ok (toJSON (portalVoices conf))))
  ("GET", ["api","languages"]) -> traced "languages" (pure (ok (toJSON (portalLanguages conf))))
  ("POST", ["api","revolut","webhook"]) -> traced "revolut_webhook" (revolutWebhook portal req)
  ("POST", _) | not originMatches -> traced "mutation" (pure prohibited)
  ("DELETE", _) | not originMatches -> traced "mutation" (pure prohibited)
  ("POST", ["api","registrations"]) -> traced "registration_start" (parse req (startRegistration portal browser))
  ("GET", ["api","registrations", ident]) -> traced "registration_status" (reply (ok . object . registrationFields) <$> registration portal browser ident)
  ("POST", ["api","registrations", ident,"resend"]) -> traced "registration_resend" (resendRegistration portal browser ByText ident)
  ("POST", ["api","registrations", ident,"call"]) -> traced "registration_call" (resendRegistration portal browser ByCall ident)
  ("POST", ["api","registrations", ident,"verify"]) -> traced "registration_verify" (parse req (verify portal browser "registration" ident))
  ("POST", ["api","sign-in","challenges"]) -> traced "sign_in_start" (parse req (startSignIn portal browser))
  ("POST", ["api","sign-in","challenges", ident,"call"]) -> traced "sign_in_call" (callSignIn portal browser ident)
  ("POST", ["api","sign-in","challenges", ident,"verify"]) -> traced "sign_in_verify" (parse req (verify portal browser "signin" ident))
  ("DELETE", ["api","session"]) -> traced "sign_out" (reply (const (signedOut portal)) <$> removeSession db (browserSession browser))
  ("GET", ["api","me"]) -> traced "account" (authorized portal browser loadAccount)
  ("POST", ["api","me","subscription","cancel"]) -> traced "subscription_cancel" (authorized portal browser (endSubscription portal browser))
  ("DELETE", ["api","me"]) -> traced "account_delete" (authorized portal browser (deleteAccount portal))
  ("GET", ["api","me","contacts"]) -> traced "contacts_list" (authorized portal browser (addressBook portal listContacts))
  ("POST", ["api","me","contacts"]) -> traced "contacts_add" (authorized portal browser (parse req . addContact portal))
  ("POST", ["api","me","contacts","import"]) -> traced "contacts_import" (authorized portal browser (importContacts portal req))
  ("DELETE", ["api","me","contacts"]) -> traced "contacts_delete" (authorized portal browser (parse req . removeContact portal))
  ("GET", ["api","admin","accounts"]) -> adminReport "admin_accounts" (accountLabels db)
  ("GET", ["api","admin","usage"]) -> adminReport "admin_usage" (usageReport db)
  ("GET", ["api","admin","logs"]) -> adminReport "admin_logs" logs
  ("GET", ["api","admin","tools"]) -> adminReport "admin_tools" (toolCounts db)
  ("GET", ["api","admin","api-usage"]) -> adminReport "admin_api_usage" (apiReport db)
  ("GET", ["api","admin","transcripts"]) -> adminReport "admin_transcripts" (transcriptCalls db)
  ("GET", ["api","admin","transcripts", account, callId]) -> adminReport "admin_transcript" (callTranscript db account callId)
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
  ("GET", ["api","me","services"]) -> traced "service_status" (authorized portal browser (fmap (reply ok) . serviceStatuses (setup portal) db))
  ("POST", ["api","me","services","gmail","pin"]) -> traced "gmail_pin" (authorized portal browser (sendGmailPin portal browser))
  ("POST", ["api","me","services", name,"connect"]) -> tracedService "google_connect" name (authorized portal browser (googleStart portal browser name))
  ("GET", ["api","oauth","google","callback"]) -> callback
  ("GET", []) | desktopCallback (origin portal) query -> callback
  ("DELETE", ["api","me","services", name]) -> tracedService "google_disconnect" name (authorized portal browser (disconnect portal name))
  (_, "api" : _) -> traced "unknown_api" (pure missing)
  ("GET", path) -> responseOnly conf <$> static portal browser path
  _ -> pure (responseOnly conf missing)
  where
    conf = setup portal
    db = database portal
    countries = portalCountries conf
    prices = portalPrices conf
    options = object ["countries" .= countries, "plans" .= (["standard","pro"] :: [Text]), "prices" .= prices
      , "proCountries" .= [country | country <- countries, countryCode country `elem` portalOffered conf]]
    -- CloudFront names the visitor's country; the landing page shows the prices in its currency.
    viewer = maybe "" T.decodeLatin1 (lookup "CloudFront-Viewer-Country" (W.requestHeaders req))
    currency = visitorCurrency countries (portalFallback conf) viewer
    region = object ["currency" .= currency, "prices" .= Map.lookup currency prices]
    expectedOrigin = Just (T.encodeUtf8 (origin portal))
    originMatches = lookup "Origin" (W.requestHeaders req) == expectedOrigin
    prohibited = Problem (failure "invalid_origin")
    missing = Problem (failure "not_found")
    adminReport event queryReport = traced event (authorized portal browser (admin queryReport))
    admin :: ToJSON a => IO (Result a) -> WebSession -> IO Reply
    admin load session = activeAccountFor db session >>= \case
      Right account | isAdmin (portalAdmins conf) (accountStoreId account) -> reply (ok . toJSON) <$> load
      _ -> pure missing
    parameter key = join (lookup key query)
    logAccount = maybe "" T.decodeUtf8Lenient (parameter "account")
    logLevel = maybe "warning" T.decodeUtf8Lenient (parameter "level")
    logs = either (pure . Left) loadLogs (traverse cursor (parameter "before"))
    loadLogs before = accountLog db logAccount logLevel before 26
    cursor raw = case Char8.readInt64 raw of
      Just (ident, rest) | ident > 0 && B.null rest -> Right ident
      _ -> Left (failure "invalid_input")
    loadAccount session = reply (ok . toJSON . effective) <$> accountView db (sessionPhone session) (portalMailDomain conf)
    -- Report the effective voice and language: the user's choice, else the configured default.
    effective account = account
      { viewVoice = orDefault (viewVoice account) (portalVoice conf)
      , viewDefaultLanguage = orDefault (viewDefaultLanguage account) (portalLanguage conf) }
    orDefault value fallback = if T.null value then fallback else value
    traced operation = track operation []
    query = W.queryString req
    callback = traced "google_callback" (googleCallback portal browser (W.rawPathInfo req) query)
    tracedService operation name = track operation fields
      where fields = either (const []) (const ["service" .= name]) (googleAccount name)
    track operation fields action = action >>= logRequest . rendered conf
      where
        ref = browserTrace browser
        traceHeader = ("X-Baerbel-Request-Id", T.encodeUtf8 ref)
        logRequest (response, outcome) = W.mapResponseHeaders (traceHeader :) response <$ portalReport portal "portal_request" (info ++ fields)
          where info = ["request_id" .= ref, "operation" .= (operation :: Text), "status" .= statusCode (W.responseStatus response), "outcome" .= outcome]

startRegistration :: Portal -> Browser -> Signup -> IO Reply
startRegistration portal browser fields = randomHex 16 >>= either (pure . Problem) send . checked
  where
    conf = setup portal
    countries = portalCountries conf
    checked ident = validateSignup countries (portalValidator conf) ident fields >>= withPrefix
    withPrefix reg = (\prefix -> reg {registrationPrefix = prefix}) <$> proPrefix countries (portalOffered conf) (registrationPlan reg) fields
    send reg = requestCode portal browser ByText "registration" (registrationId reg) (registrationPhone reg) (Just reg) (registrationFields reg)

registration :: Portal -> Browser -> Text -> IO (Result Registration)
registration portal browser ident = runExceptT $
  ExceptT (currentSession portal browser) >>= ExceptT . visibleRegistration (database portal) ident (browserToken browser)

resendRegistration :: Portal -> Browser -> Channel -> Text -> IO Reply
resendRegistration portal browser channel ident = registration portal browser ident >>= \case
  Right reg | registrationStatus reg == "awaiting_verification" ->
    requestCode portal browser channel "registration" ident (registrationPhone reg) Nothing (registrationFields reg)
  Right _ -> pure (Problem (failure "verification_invalid"))
  Left err -> pure (Problem err)

startSignIn :: Portal -> Browser -> Mobile -> IO Reply
startSignIn portal browser input = either (pure . Problem) send checked
  where
    checked = validateMobile (portalCountries conf) (portalValidator conf) input
    conf = setup portal
    send phone = randomHex 16 >>= signInCode portal browser ByText phone

signInCode :: Portal -> Browser -> Channel -> Text -> Text -> IO Reply
signInCode portal browser channel phone ident =
  requestCode portal browser channel "signin" ident phone Nothing ["id" .= ident]

-- A new code for the same sign-in, read out by phone.
callSignIn :: Portal -> Browser -> Text -> IO Reply
callSignIn portal browser ident = codePhone (database portal) ident "signin" (browserToken browser) >>= \case
  Right phone -> signInCode portal browser ByCall phone ident
  Left err -> pure (Problem err)

newCode :: IO Text
newCode = T.decodeUtf8 <$> randomDigits 6

requestCode :: Portal -> Browser -> Channel -> Text -> Text -> Text -> Maybe Registration -> [Pair] -> IO Reply
requestCode portal browser requested kind ident phone signup fields = newCode >>= send
  where
    channel = verificationChannel requested phone
    medium = channelName channel
    send code = reply (const response) <$> runExceptT (ExceptT (reserve code) >> ExceptT (notify code))
    reserve code = reserveCode (database portal) (limits portal) medium (browserRequester browser) phone (newAttempt browser kind ident code) signup
    notify code = deliver code >>= \result -> outcome result <$ portalReport portal event
      ["request_id" .= browserTrace browser, "flow" .= kind, "outcome" .= either failureCode deliveryText result]
    (event, deliver) = case channel of
      ByCall -> ("portal_code_call", callCode (portalTelephony (setup portal)) (portalCodeRing (setup portal)) phone)
      ByText -> ("portal_sms", fmap Right . deliverCode portal phone)
    outcome result | kind == "signin" = Right ()
                   | otherwise = result >>= acceptedDelivery
    response = json status202 [cookie portal "baerbel-flow" (browserToken browser) (limitSessionSeconds (limits portal))] (object (("channel" .= medium) : fields))

acceptedDelivery :: Delivery -> Result ()
acceptedDelivery Failed = Left (failure "sms_unavailable")
acceptedDelivery _ = Right ()

deliverCode :: Portal -> Text -> Text -> IO Delivery
deliverCode portal phone code = sendSms (portalSend portal) rules (addressed sms phone) message
  where
    conf = setup portal
    sms = portalGateway conf
    rules = gatewayRules sms
    message = applyInstructions (portalCodeText conf) [("{{code}}", code)]

verify :: Portal -> Browser -> Text -> Text -> Code -> IO Reply
verify portal browser kind ident (Code code)
  | not (validCode 6 code) = pure (Problem (failure "verification_invalid"))
  | otherwise = randomHex 32 >>= check
  where
    check token = reply (response token) <$> verifyCode (database portal) policy (newAttempt browser kind ident code) token
    policy = limits portal
    response token result = json status200 [cookie portal "baerbel-session" token (limitSessionSeconds policy)] payload
      where payload = object (maybe [] registrationFields result)

newAttempt :: Browser -> Text -> Text -> Text -> CodeAttempt
newAttempt browser kind ident code = CodeAttempt ident kind token (codeDigest token code) (browserNow browser)
  where token = browserToken browser

authorized :: Portal -> Browser -> (WebSession -> IO Reply) -> IO Reply
authorized portal browser = withSession portal browser (Problem (failure "sign_in_required"))

withSession :: Portal -> Browser -> Reply -> (WebSession -> IO Reply) -> IO Reply
withSession portal browser signedOutReply action = currentSession portal browser >>= either (pure . Problem) (maybe (pure signedOutReply) action)

addressBook :: ToJSON a => Portal -> (AccountStore -> IO (Result a)) -> WebSession -> IO Reply
addressBook portal action session = reply (ok . toJSON) <$> runExceptT (ExceptT (activeAccountFor (database portal) session) >>= ExceptT . action)

addContact :: Portal -> WebSession -> Contact -> IO Reply
addContact portal session entry = addressBook portal save session
  where
    checked = validateContact (callingCodes conf) (portalValidator conf) (sessionPhone session) entry
    conf = setup portal
    save store = runExceptT (except checked >>= ExceptT . saveContacts store 0 . pure)

removeContact :: Portal -> WebSession -> Contact -> IO Reply
removeContact portal session entry = addressBook portal remove session
  where remove store = fmap (\count -> object ["removed" .= count]) <$> deleteContact store entry

importContacts :: Portal -> W.Request -> WebSession -> IO Reply
importContacts portal req session = addressBook portal save session
  where
    save store = parseBody req 524288 parseVCards >>= either (pure . Left) (uncurry (saveContacts store))
    parseVCards bytes = checked <$> (first (const (failure "invalid_vcard")) (T.decodeUtf8' bytes) >>= vCards)
    checked cards = (length cards - length entries, entries)
      where entries = mapMaybe (>>= valid) cards
    valid = either (const Nothing) Just . validateContact (callingCodes conf) (portalValidator conf) (sessionPhone session)
    conf = setup portal

startEmailChallenge :: Portal -> Browser -> WebSession -> PersonalEmail -> IO Reply
startEmailChallenge portal browser session (PersonalEmail input) = emailChallenge portal session input reserve
  where reserve email = fmap (email <$) . reserveEmailCode (database portal) (limits portal) session (browserNow browser) email

-- After the phone, the signup's email address gets its code.
sendSignupEmail :: Portal -> Browser -> WebSession -> PersonalEmail -> IO Reply
sendSignupEmail portal browser session (PersonalEmail input) =
  emailChallenge portal session input (reserveSignupEmailCode (database portal) (limits portal) session (browserNow browser))

-- A valid address gets a code; the reservation returns the address it went to.
emailChallenge :: Portal -> WebSession -> Text -> (Text -> Text -> IO (Result Text)) -> IO Reply
emailChallenge portal session input reserve = either (pure . Problem) (emailCode portal session . reserve) (validatePersonalEmail input)

verifySignupEmail :: Portal -> Browser -> WebSession -> Code -> IO Reply
verifySignupEmail portal browser session (Code code)
  | not (validCode 6 code) = pure (Problem (failure "verification_invalid"))
  | otherwise = reply (\status -> ok (object ["status" .= status])) <$> verifySignupEmailCode (database portal) (limits portal) session (browserNow browser) code

-- A six-digit code, reserved first so its limits apply, then emailed through SES to the address the reservation names.
emailCode :: Portal -> WebSession -> (Text -> IO (Result Text)) -> IO Reply
emailCode portal session reserve = reply (const (json status202 [] (object []))) <$> runExceptT send
  where
    send = except (requireMail portal) *> lift newCode >>= deliver
    deliver code = ExceptT (reserve (codeDigest (sessionKey session) code)) >>= ExceptT . portalEmail portal . draft code
    draft code = portalTemplate portal emailVerification [("code", code), ("minutes", minutes)]
    minutes = T.pack (show (limitCodeSeconds (limits portal) `div` 60))

-- An email from its config/instructions template; the layout links back to the portal.
portalTemplate :: Portal -> (PortalEmails -> EmailTemplate) -> [(Text, Text)] -> Text -> Draft
portalTemplate portal pick values = renderEmail (emailLayout emails) (pick emails) (("site", origin portal) : values)
  where emails = portalEmails (setup portal)

verifyEmailChallenge :: Portal -> Browser -> WebSession -> Code -> IO Reply
verifyEmailChallenge portal browser session (Code code) = reply render <$> runExceptT verifyAddress
  where
    verifyAddress = except (requireMail portal) *> check
    check
      | validCode 6 code = ExceptT (verifyEmailCode (database portal) (limits portal) session (browserNow browser) code)
      | otherwise = except (Left (failure "verification_invalid"))
    render email = ok (object ["email" .= email])

-- The code goes to the new number; the change happens only on its return.
startPhoneChallenge :: Portal -> Browser -> WebSession -> Mobile -> IO Reply
startPhoneChallenge portal browser session input = reply (const accepted) <$> runExceptT send
  where
    send = join (reserve <$> except mobile <*> lift newCode)
    mobile = validateMobile (portalCountries conf) (portalValidator conf) input
    reserve phone code = ExceptT reservation *> ExceptT (acceptedDelivery <$> deliverCode portal phone code)
      where reservation = reservePhoneCode (database portal) (limits portal) session (browserNow browser) phone (codeDigest (sessionKey session) code)
    conf = setup portal
    accepted = json status202 [] (object [])

verifyPhoneChallenge :: Portal -> Browser -> WebSession -> Code -> IO Reply
verifyPhoneChallenge portal browser session (Code code)
  | not (validCode 6 code) = pure (Problem (failure "verification_invalid"))
  | otherwise = reply (\phone -> ok (object ["phone" .= phone])) <$> verifyPhoneCode (database portal) (limits portal) session (browserNow browser) code

saveEmailUsername :: Portal -> WebSession -> EmailUsername -> IO Reply
saveEmailUsername portal session (EmailUsername input) = reply render <$> runExceptT save
  where
    save = emailAddress <$> except (requireMail portal) <*> choose
    choose = except username >>= ExceptT . chooseEmailUsername (database portal) session
    username = validateEmailUsername (portalReserved (setup portal)) input
    render address = ok (object ["baerbelEmail" .= address])

saveVoice :: Portal -> WebSession -> VoiceChoice -> IO Reply
saveVoice portal session (VoiceChoice choice) = saveChoice portal session "OPENAI_LIVE_VOICE" "invalid_voice"
  (map liveVoiceId (portalVoices (setup portal))) choice

saveDefaultLanguage :: Portal -> WebSession -> DefaultLanguageChoice -> IO Reply
saveDefaultLanguage portal session (DefaultLanguageChoice choice) = saveChoice portal session "PHONE_ASSISTANT_DEFAULT_LANGUAGE" "invalid_default_language"
  (map liveLanguageId (portalLanguages (setup portal))) choice

-- Store a per-user setting only when it names an entry of its config catalogue.
saveChoice :: Portal -> WebSession -> Text -> Text -> [Text] -> Text -> IO Reply
saveChoice portal session name problemCode allowed choice
  | choice `notElem` allowed = pure (Problem (failure problemCode))
  | otherwise = reply (const success) <$> runExceptT (ExceptT (activeAccountFor (database portal) session) >>= ExceptT . save)
  where
    save store = setUserSetting store name choice
    success = ok (object ["setting" .= name, "value" .= choice])

-- Card payments need the Revolut settings and an HTTP client.
payments :: Portal -> (RawSend -> Revolut -> IO (Result a)) -> IO (Result a)
payments portal action = action (portalSend portal) (portalRevolut (setup portal))

startPayment :: Portal -> Browser -> WebSession -> IO Reply
startPayment portal browser session = reply (ok . toJSON) <$> payments portal start
  where start deliver api = startCheckout deliver api (database portal) (browserNow browser) session

paymentStatus :: Portal -> Browser -> WebSession -> IO Reply
paymentStatus portal browser session = reply (\status -> ok (object ["status" .= status])) <$> payments portal progress
  where progress deliver api = paymentProgress deliver api (database portal) (browserNow browser) session

endSubscription :: Portal -> Browser -> WebSession -> IO Reply
endSubscription portal browser session = reply render <$> payments portal cancel
  where
    cancel deliver api = cancelSubscription deliver api (database portal) (browserNow browser) session
    render end = ok (object ["serviceEndsAt" .= end])

-- Deleting cancels the Revolut subscription first, then removes the account and signs the browser out.
deleteAccount :: Portal -> WebSession -> IO Reply
deleteAccount portal session = closeAccount (portalSend portal) (portalRevolut (setup portal)) (database portal) session >>= confirm
  where confirm result = reply (const (signedOut portal)) result <$ traverse_ (confirmClosure portal) result

-- The customer hears that the account and its subscription have ended; a failed email does not undo either.
confirmClosure :: Portal -> Registration -> IO ()
confirmClosure portal reg = either (pure . Left) (portalEmail portal) draft >>= report
  where
    report sent = portalReport portal "portal_account_closed" ["outcome" .= either failureCode (const ("sent" :: Text)) sent]
    draft = maybe (Left (failure "invalid_email")) (Right . portalTemplate portal emailAccountDeleted [("name", registrationName reg)]) (registrationEmail reg)

signedOut :: Portal -> Reply
signedOut portal = normal (W.responseLBS status204 [cookie portal "baerbel-session" "" 0, (hCacheControl, "no-store")] "")

-- Revolut's signed event only names a subscription; its state is read back from Revolut.
revolutWebhook :: Portal -> W.Request -> IO Reply
revolutWebhook portal req = (handle <$> milliseconds <*> readBody req 65536) >>= fmap webhookReply . payments portal
  where
    milliseconds = floor . (* 1000) <$> getPOSIXTime
    header name = fromMaybe "" (lookup name (W.requestHeaders req))
    signed api now body = body >>= webhookSubscription api now (header "Revolut-Request-Timestamp") (header "Revolut-Signature")
    settle deliver api now = maybe (pure (Right Nothing)) (settleSubscription deliver api (database portal) (fromInteger (now `div` 1000)))
    handle now body deliver api = runExceptT (except (signed api now body) >>= ExceptT . settle deliver api now)

-- Revolut retries a 4XX reply three more times, ten minutes apart.
webhookReply :: Result (Maybe Text) -> Reply
webhookReply (Right status) = withOutcome (fromMaybe "ignored" status) (normal (W.responseLBS status204 [] ""))
webhookReply (Left err) = withOutcome code (normal (W.responseLBS status [] ""))
  where
    code = failureCode err
    status | code == "webhook_unsigned" = status401
           | otherwise = status429

requireMail :: Portal -> Result Text
requireMail = orFailure "email_unavailable" . portalMailDomain . setup

currentSession :: Portal -> Browser -> IO (Result (Maybe WebSession))
currentSession portal browser
  | T.null (browserSession browser) = pure (Right Nothing)
  | otherwise = loadSession (database portal) (browserNow browser) (browserSession browser)

googleStart :: Portal -> Browser -> Text -> WebSession -> IO Reply
googleStart portal browser name session = secrets >>= fmap (reply render) . uncurry start
  where
    secrets = (,) <$> randomHex 32 <*> randomHex 32
    start = startGoogle (setup portal) (database portal) (origin portal) session (browserNow browser) name
    render url = ok (object ["url" .= url])

googleCallback :: Portal -> Browser -> ByteString -> Query -> IO Reply
googleCallback portal browser path query = withSession portal browser login finish
  where
    login = withOutcome "sign_in_required" (redirect "/login.html")
    finish session = either failed (const (redirect "/account.html?google=connected")) <$>
      finishGoogle (portalSend portal) (setup portal) (database portal) (origin portal) session (browserNow browser) path query
    failed err = withOutcome (failureCode err) (redirect (rejected err))
    rejected err = case failureCode err of
      "authorization_scopes_mismatch" -> "/account.html?google=permissions"
      "authorization_declined" -> "/account.html?google=declined"
      _ -> "/account.html?google=failed"

disconnect :: Portal -> Text -> WebSession -> IO Reply
disconnect portal name session = reply (const (ok (object []))) <$> runExceptT remove
  where
    remove = except (googleAccount name) *> enterpriseStore db session >>= disconnectStore
    disconnectStore store = ExceptT (removeGoogleConnection store name)
    db = database portal

enterpriseStore :: Database -> WebSession -> Run AccountStore
enterpriseStore db session = AccountStore db . fst <$> ExceptT (enterpriseUserFor db session)

sendGmailPin :: Portal -> Browser -> WebSession -> IO Reply
sendGmailPin portal browser session = reply (const (ok (object []))) <$> runExceptT send
  where
    send = enterpriseStore (database portal) session >>= issue
    issue store = connected store *> except recent *> ExceptT (issueAccountPin (portalSend portal) store (portalPin conf) (sessionPhone session))
    conf = setup portal
    connected store = (check <$> except requirements <*> ExceptT (googleCredentials store "gmail")) >>= except
    requirements = googleRequirements (portalGoogle conf) <$> googleAccount "gmail"
    check (rules, required, allowed) stored = orFailure "gmail_not_connected" stored >>= checkCredentials rules required allowed
    recent
      | browserNow browser - sessionTime session <= limitGmailReauthSeconds (limits portal) = Right ()
      | otherwise = Left (failure "reauthentication_required")

registrationFields :: Registration -> [Pair]
registrationFields reg = ["id" .= registrationId reg, "status" .= registrationStatus reg]

parse :: FromJSON a => W.Request -> (a -> IO Reply) -> IO Reply
parse req action = parseBody req 4096 (decodeUnique "invalid_input") >>= either (pure . Problem) action

parseBody :: W.Request -> Int -> (ByteString -> Result a) -> IO (Result a)
parseBody req limit decode = (>>= decode) <$> readBody req limit

readBody :: W.Request -> Int -> IO (Result ByteString)
readBody req remaining = W.getRequestBodyChunk req >>= consume
  where
    consume chunk
      | B.null chunk = pure (Right B.empty)
      | size <= remaining = fmap (B.append chunk) <$> readBody req (remaining - size)
      | otherwise = pure (Left (failure "invalid_input"))
      where size = B.length chunk

requestCookie :: ByteString -> W.Request -> Maybe Text
requestCookie name req = lookup hCookie (W.requestHeaders req) >>= cookieValue >>= valid . T.decodeLatin1
  where
    cookieValue = lookup name . map part . B.split 59
    valid token
      | T.length token == 64 && T.all (\char -> char `elem` ("0123456789abcdef" :: String)) token = Just token
      | otherwise = Nothing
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
      _ -> pure (Problem (failure "not_found"))
    protected language name = withSession portal browser login (const (file (T.unpack (language <> name))))
      where login = redirect (T.encodeUtf8 ("/" <> language <> "login.html"))
    file name = serve <$> doesFileExist full
      where
        full = frontend portal </> name
        serve True = normal (W.responseFile status200 (headers (mime name)) full Nothing)
        serve False = Problem (failure "not_found")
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

responseOnly :: PortalConfig -> Reply -> W.Response
responseOnly conf = fst . rendered conf

-- The response a reply sends, and the outcome its trace records.
rendered :: PortalConfig -> Reply -> (W.Response, Text)
rendered _ (Reply response outcome) = (response, outcome)
rendered conf (Problem err) = rendered conf (withOutcome code (json status [] payload))
  where
    code = failureCode err
    status = toEnum (failureStatus code)
    payload = object ["code" .= code, "message" .= errorText conf code]

withOutcome :: Text -> Reply -> Reply
withOutcome outcome (Reply response _) = Reply response outcome
withOutcome _ failed = failed

reply :: (a -> Reply) -> Result a -> Reply
reply = either Problem

ok :: Value -> Reply
ok = json status200 []

json :: Status -> ResponseHeaders -> Value -> Reply
json status extra value = normal (W.responseLBS status (headers "application/json" ++ extra) (encode value))

redirect :: ByteString -> Reply
redirect url = normal (W.responseLBS status303 [(hLocation, url), (hCacheControl, "no-store"), ("Referrer-Policy", "no-referrer")] L.empty)

headers :: ByteString -> ResponseHeaders
headers kind = [(hContentType, kind), (hCacheControl, "no-store"), ("Referrer-Policy", "same-origin"), ("X-Content-Type-Options", "nosniff")]

-- Apply known cutoffs locally even when Revolut is unavailable. Reconcile missed events daily.
billingWorker :: Portal -> IO ()
billingWorker portal = concurrently_ (forever expire) (forever refresh)
  where
    db = database portal
    now = floor <$> getPOSIXTime
    expire = (now >>= expireServices db >>= either report pure) *> threadDelay 5000000
    refresh = (subscriptionsToCheck db >>= either report (traverse_ check)) *> threadDelay day
    day = secondsToMicros (86400 :: Int)
    check ident = now >>= settle ident >>= either report (const (pure ()))
    settle ident time = payments portal (\deliver api -> settleSubscription deliver api db time ident)
    report err = portalReport portal "portal_subscription_check" ["outcome" .= failureCode err]

-- Operator emails go through SES to the configured mail forwarding address.
mailWorker :: Portal -> IO ()
mailWorker portal = forever (deliver (portalForwarding (setup portal)))
  where
    db = database portal
    -- The operator hears of every settled registration; the customer is welcomed at their verified address.
    deliver operator = traverse handle queues >>= pause
      where
        queues = [(operatorMail, \item -> Right (operatorTemplate item, operator)), (welcomeMail, customer welcomeTemplate)
          , (subscriptionMail, customer subscriptionTemplate)]
        pause worked = unless (or worked) (threadDelay 5000000)
    customer pick item = (,) (pick item) <$> orFailure "invalid_email" (registrationEmail (mailRegistration item))
    handle (queue, target) = claimMail db queue >>= \case
      Right (Just item) -> True <$ send queue (target item) item
      Right Nothing -> pure False
      Left err -> False <$ portalReport portal "portal_mail_poll" ["queue" .= queueName queue, "outcome" .= failureCode err]
    send queue target item = either (pure . Left) submit target >>= finish queue (registrationId (mailRegistration item))
      where submit (pick, recipient) = portalEmail portal (portalTemplate portal pick (values item) recipient)
    finish queue ident result = (finishMail db queue ident status >>= report) *> when (status == "pending") (threadDelay 30000000)
      where
        status = deliveryStatus result
        report saved = portalReport portal "portal_mail" ["queue" .= queueName queue, "outcome" .= either failureCode (const status) saved, "delivery" .= either failureCode (const "accepted") result]
    values (Mail reg number address bill) =
      [ ("name", registrationName reg), ("plan", Accounts.planName plan), ("product", productName plan), ("status", registrationStatus reg)
      , ("registration", registrationId reg), ("prefix", fromMaybe "" (registrationPrefix reg)), ("number", fromMaybe "" number)
      , ("address", fromMaybe "" (emailAddress <$> portalMailDomain (setup portal) <*> address))
      , ("end", maybe "" serviceEndText (bill >>= serviceEnd))
      , ("mobile", T.take 3 phone <> " … " <> T.takeEnd 4 phone) ]
      where
        plan = registrationPlan reg
        phone = registrationPhone reg
    productName Accounts.Standard = "Bärbel"
    productName Accounts.Pro = "Bärbel Pro"
    operatorTemplate item = fst . registrationTemplates (mailRegistration item)
    welcomeTemplate item = snd . registrationTemplates (mailRegistration item)
    subscriptionTemplate item
      | any ((== "overdue") . billingState) (mailBilling item) = emailPaymentOverdue
      | otherwise = emailSubscriptionEnding
