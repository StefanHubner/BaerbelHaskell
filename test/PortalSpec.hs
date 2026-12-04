{-# LANGUAGE TupleSections #-}
module PortalSpec (spec, withPortal) where

import Baerbel.Core.AddressBook (Contact(..))
import Baerbel.Core.Authorize (pkceChallenge)
import Baerbel.Core.Config (Global(..), Settings(..), User(..), resolveSettings, rule, setting)
import Baerbel.Core.Mail (Draft(..))
import Baerbel.Core.AccountLog (LogEntry(..), ToolCount(..))
import Baerbel.Runtime.Usage (accountLog, meterReport, toolCounts)
import Baerbel.Runtime.CodeCall (callable, codeCallFields)
import Control.Monad (forM_, (>=>))
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac)
import Data.ByteArray.Encoding (Base(Base16), convertToBase)
import Baerbel.Core.Error (Failure, failure)
import Baerbel.Core.HTTP (Body(FormBody), Request(requestBody), Response(..))
import Baerbel.Core.JSON (encodeBytes, numberField, textField)
import Baerbel.Core.OAuth (Credentials(refreshToken))
import Baerbel.Core.Portal
import Baerbel.Runtime.AddressBook (listContacts, saveContacts)
import Baerbel.Runtime.Config (loadSettings, readGlobal)
import Baerbel.Runtime.Portal (Portal(Portal), application)
import Baerbel.Runtime.PortalGoogle (finishGoogle, googleConfigured, startGoogle)
import Baerbel.Runtime.PortalStore
import Baerbel.Runtime.Services (Services, dispatch, lookupPublicCaller, withCallServices, withServices)
import Baerbel.Runtime.Storage (AccountStore(..))
import Baerbel.Runtime.UserDatabase (enableEnterprise, googleCredentials, initializeAccounts, readAccounts)
import qualified Data.Map.Strict as Map
import Data.Aeson (Value, object, toJSON, (.=))
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.ByteString as B
import Data.Char (isDigit)
import Data.Either (fromRight)
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Database.SQLite.Simple (Only(..), Query(..), execute, execute_, query_, withConnection)
import qualified Network.Wai as Wai
import Network.Wai.Internal (ResponseReceived(..))
import Network.HTTP.Types (RequestHeaders, Status, parseQuery, status200, status202, status204, status303, status400, status401, status403, status404, status409, status429, status503)
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectory)
import System.FilePath ((</>), takeDirectory)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import TestSupport (withGlobal, withMailDomain, withSettings)

spec :: Spec
spec = describe "registration portal" $ do
  it "activates Standard once, publishes its shared number and accepts the verified mobile for sign-in" $ withPortal $ \db -> do
    reserveCode db limits "text" "requester" mobile initial (Just (registration "Standard")) `shouldReturn` Right True
    verifyCode db limits (attempt "wrong-browser" "123456") "other" >>= either failed (const (expectationFailure "wrong browser verified"))
    verifyCode db limits (attempt "browser" "999999") "other" >>= either failed (const (expectationFailure "wrong code verified"))
    verifyCode db limits initial "session" >>= either (expectationFailure . show) (\value -> fmap registrationStatus value `shouldBe` Just "awaiting_email")
    verifyCode db limits initial "duplicate" >>= either failed (const (expectationFailure "code was replayed"))
    verifySignup db "session" 61 "awaiting_payment"
    saveSubscription db "signup" "subscription" "order" 60 `shouldReturn` Right ()
    confirmSubscription db "subscription" "pending" 61 `shouldReturn` Right (Just "awaiting_payment")
    confirmSubscription db "subscription" "active" 62 `shouldReturn` Right (Just "active")
    confirmSubscription db "subscription" "active" 63 `shouldReturn` Right (Just "active")
    confirmSubscription db "elsewhere" "active" 64 `shouldReturn` Right Nothing
    view <- accountView db mobile Nothing
    fmap viewAccessNumber view `shouldBe` Right (Just "+441170000100")
    fmap viewEmailVerified view `shouldBe` Right True
    fmap viewBaerbelEmail view `shouldBe` Right Nothing
    mail <- withConnection db (`query_` "SELECT (SELECT count(*) FROM web_registration_mail), (SELECT count(*) FROM web_welcome_mail)")
    (mail :: [(Int, Int)]) `shouldBe` [(1, 1)]
    let login = CodeAttempt "login" "signin" "browser" (codeDigest "browser" "234567") 121
    reserveCode db limits "text" "requester" mobile login Nothing `shouldReturn` Right True
    reserveCode db limits "text" "requester" "+447700900999" login {attemptId = "stranger"} Nothing `shouldReturn` Left (failure "account_not_found")
    verifyCode db limits login "signed-in" >>= either (expectationFailure . show) (\value -> fmap registrationStatus value `shouldBe` Nothing)
    loadSession db 121 "signed-in" >>= either (expectationFailure . show) (\value -> fmap sessionPhone value `shouldBe` Just mobile)
  it "accepts only signed Revolut webhooks, which carry no browser origin" $ withPortal $ \db -> do
    loaded <- readGlobal "config/global.yaml"
    now <- floor . (* 1000) <$> getPOSIXTime
    let secrets = Map.fromList [("REVOLUT_SECRET_KEY", "sk_test"), ("REVOLUT_WEBHOOK_SECRET", "wsk_test")]
        body = "{\"event\":\"ORDER_COMPLETED\",\"order_id\":\"order-1\"}"
        stamp = Text.encodeUtf8 (Text.pack (show (now :: Integer)))
        digest = hmac ("wsk_test" :: B.ByteString) ("v1." <> stamp <> "." <> body) :: HMAC SHA256
        headers signature = [("Revolut-Request-Timestamp", stamp), ("Revolut-Signature", signature)]
        portal global = application (Portal (configured global) db (takeDirectory db) (setting (configured global) "PHONE_ASSISTANT_PORTAL_ORIGIN") limits (\_ _ -> pure ()) noEmail)
        configured global = resolveSettings global (User secrets)
        webhook signature global = requestStatus (portal global) (headers signature) "POST" ["api", "revolut", "webhook"] body
    either (expectationFailure . show) (webhook ("v1=" <> convertToBase Base16 digest) >=> (`shouldBe` status204)) loaded
    either (expectationFailure . show) (webhook "v1=00" >=> (`shouldBe` status401)) loaded
  it "lets a call follow a text at once but waits before repeating either" $ withPortal $ \db -> do
    reserveCode db limits "text" "requester" mobile initial (Just (registration "Standard")) `shouldReturn` Right True
    reserveCode db limits "call" "requester" mobile initial {attemptTime = 61} Nothing `shouldReturn` Right True
    reserveCode db limits "text" "requester" mobile initial {attemptTime = 62} Nothing `shouldReturn` Left (failure "verification_rate_limited")
    reserveCode db limits "call" "requester" mobile initial {attemptTime = 63} Nothing `shouldReturn` Left (failure "verification_rate_limited")
  it "deletes a signup on request, confirms it by email and lets its phone register again" $ withGlobal $ \global -> withPortal $ \db -> do
    now <- floor <$> getPOSIXTime
    outbound <- newIORef []
    let fresh = initial {attemptTime = now}
        token = Text.replicate 64 "e"
        settings = resolveSettings global (User Map.empty)
        expected = templateSubject <$> rule settings "portal_email" "account_deleted"
        deliver draft = modifyIORef' outbound ((draftRecipient draft, draftSubject draft) :) >> pure (Right ())
        portal = application (Portal settings db (takeDirectory db) closingSite limits (\_ _ -> pure ()) deliver)
    reserveCode db limits "text" "requester" mobile fresh (Just (registration "Standard")) `shouldReturn` Right True
    verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
    requestStatus portal (closing token) "DELETE" ["api", "me"] "" `shouldReturn` status204
    sent <- readIORef outbound
    fmap (\subject -> [("signup@example.com", subject)]) expected `shouldBe` Right (sent :: [(Text.Text, Text.Text)])
    accountView db mobile Nothing >>= either (const (pure ())) (const (expectationFailure "account survived"))
    reserveCode db limits "text" "other" mobile fresh {attemptTime = now + 120} (Just (registration "Standard")) `shouldReturn` Right True
  it "removes a paid account with its subscription link" $ withPortal $ \db -> do
    reserveCode db limits "text" "requester" mobile initial (Just (registration "Standard")) `shouldReturn` Right True
    verifyCode db limits initial "session" >>= either (expectationFailure . show) (const (pure ()))
    paid db
    signedIn <- loadSession db 61 "session"
    found <- either (pure . Left) (maybe (pure (Left (failure "no session"))) (paymentFor db)) signedIn
    either (expectationFailure . show) (\(reg, _) -> deleteRegistration db reg `shouldReturn` Right ()) found
    readAccounts db >>= either (expectationFailure . show) (\accounts -> Map.keys accounts `shouldBe` [])
    links <- withConnection db (`query_` "SELECT count(*) FROM web_subscriptions")
    (links :: [Only Int]) `shouldBe` [Only 0]
  it "removes a staged Pro account and refuses an account set up outside the portal" $ withPortal $ \db -> do
    now <- floor <$> getPOSIXTime
    let fresh = initial {attemptTime = now}
        token = Text.replicate 64 "f"
        owner = Text.replicate 64 "c"
    reserveCode db limits "text" "requester" mobile fresh (Just (registration "Pro")) `shouldReturn` Right True
    verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
    paid db
    stagePro db "signup" "+441170000101" "pro" "private" `shouldReturn` Right ()
    signedIn <- loadSession db now token
    found <- either (pure . Left) (maybe (pure (Left (failure "no session"))) (paymentFor db)) signedIn
    either (expectationFailure . show) (\(reg, _) -> deleteRegistration db reg `shouldReturn` Right ()) found
    readAccounts db >>= either (expectationFailure . show) (\accounts -> Map.keys accounts `shouldBe` [])
    lines' <- withConnection db (`query_` "SELECT number FROM sip_accounts ORDER BY number")
    lines' `shouldBe` [Only ("+441170000100" :: Text.Text), Only "+441170000101"]
    assigned <- withConnection db (`query_` "SELECT count(*) FROM pro_sip_accounts")
    (assigned :: [Only Int]) `shouldBe` [Only 0]
    withConnection db $ \conn -> do
      execute_ conn "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('owner','Standard','Owner','+447700900124','')"
      execute conn "INSERT INTO web_sessions VALUES (?,?,?,?)" (pkceChallenge owner, "+447700900124" :: Text.Text, now, now + 600)
    requestStatus (closingPortal db) (closing owner) "DELETE" ["api", "me"] "" `shouldReturn` status409
  it "leaves closing an Enterprise account to the operator" $ withPortal $ \db -> do
    now <- floor <$> getPOSIXTime
    let fresh = initial {attemptTime = now}
        token = Text.replicate 64 "d"
    reserveCode db limits "text" "requester" mobile fresh (Just (registration "Standard")) `shouldReturn` Right True
    verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
    paid db
    enableEnterprise db "web-signup" `shouldReturn` Right ()
    requestStatus (closingPortal db) (closing token) "DELETE" ["api", "me"] "" `shouldReturn` status409
    readAccounts db >>= either (expectationFailure . show) (\accounts -> Map.keys accounts `shouldBe` ["web-signup"])
  it "moves version 1 lines into lines, the shared line and Pro assignments" $ withSystemTempDirectory "sip-migration" $ \dir -> do
    let db = dir </> "users.sqlite3"
        version1 =
          [ "DROP VIEW user_sip_accounts", "DROP TABLE pro_sip_accounts", "DROP TABLE shared_sip_accounts", "DROP TABLE sip_accounts"
          , "CREATE TABLE sip_accounts (number TEXT PRIMARY KEY, username TEXT NOT NULL, password TEXT NOT NULL, pro_user_id TEXT UNIQUE REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE) WITHOUT ROWID"
          , "CREATE UNIQUE INDEX one_shared_sip ON sip_accounts ((1)) WHERE pro_user_id IS NULL"
          , "CREATE VIEW user_sip_accounts AS SELECT users.id AS user_id, sip_accounts.number AS sip_number FROM users JOIN sip_accounts ON (users.user_type='Standard' AND sip_accounts.pro_user_id IS NULL) OR (users.user_type='Pro' AND sip_accounts.pro_user_id=users.id)"
          , "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('stefan','Pro','Owner','+447700900001',''), ('web-a','Standard','Ann','+447700900002','')"
          , "INSERT INTO sip_accounts VALUES ('+441170000100','shared','one',NULL), ('+441170000200','own','two','stefan')"
          , "CREATE TABLE sip_outbound_credentials (number TEXT PRIMARY KEY REFERENCES sip_accounts(number) ON DELETE CASCADE, password TEXT NOT NULL) WITHOUT ROWID"
          , "INSERT INTO sip_outbound_credentials VALUES ('+441170000200','out')", "PRAGMA user_version = 1" ]
    schema <- Text.readFile "config/users.sql"
    withConnection db (\conn -> mapM_ (execute_ conn . Query) (statements schema) >> mapM_ (execute_ conn) version1)
    initializeAccounts db `shouldReturn` Right ()
    initializeAccounts db `shouldReturn` Right ()
    withConnection db $ \conn -> do
      used <- query_ conn "SELECT user_id, sip_number FROM user_sip_accounts ORDER BY user_id"
      (used :: [(Text.Text, Text.Text)]) `shouldBe` [("stefan", "+441170000200"), ("web-a", "+441170000100")]
      outbound <- query_ conn "SELECT number FROM sip_outbound_credentials"
      outbound `shouldBe` [Only ("+441170000200" :: Text.Text)]
      columns <- query_ conn "SELECT name FROM pragma_table_info('sip_accounts')"
      columns `shouldBe` map Only ["number", "username", "password" :: Text.Text]
      version <- query_ conn "PRAGMA user_version"
      version `shouldBe` [Only (2 :: Int)]
  it "leaves a verified Pro sign-up for manual provisioning" $ withMailDomain $ \domain -> withPortal $ \db -> do
    reserveCode db limits "text" "requester" mobile initial (Just (registration "Pro")) `shouldReturn` Right True
    verifyCode db limits initial "session" >>= either (expectationFailure . show) (\value -> fmap registrationStatus value `shouldBe` Just "awaiting_email")
    verifySignup db "session" 61 "awaiting_payment"
    saveSubscription db "signup" "subscription" "order" 60 `shouldReturn` Right ()
    confirmSubscription db "subscription" "active" 61 `shouldReturn` Right (Just "pending_provisioning")
    view <- accountView db mobile (Just domain)
    fmap viewAccessNumber view `shouldBe` Right Nothing
    fmap (fmap (Text.isSuffixOf ("@" <> domain)) . viewBaerbelEmail) view `shouldBe` Right (Just True)
    stagePro db "signup" "+441170000101" "pro" "private" `shouldReturn` Right ()
    readAccounts db >>= either (expectationFailure . show) (\accounts -> Map.keys accounts `shouldBe` [])
    activatePro db "signup" `shouldReturn` Right ()
    readAccounts db >>= either (expectationFailure . show) (\accounts -> Map.keys accounts `shouldBe` ["web-signup"])
    active <- accountView db mobile (Just domain)
    either (expectationFailure . show) (\value -> viewAccessNumber value `shouldBe` Just "+441170000101") active
    enableEnterprise db "web-signup" `shouldReturn` Right ()
    enableEnterprise db "web-signup" `shouldReturn` Right ()
    enterprise <- accountView db mobile Nothing
    fmap (\profile -> (viewPlan profile, viewAccessNumber profile)) enterprise `shouldBe` Right ("Enterprise", Just "+441170000101")
  it "serves the Ajax application and protects account access and cross-origin mutations" $ withPortal $ \db -> do
    let global = Global Map.empty Map.empty Map.empty Nothing
        config = resolveSettings global (User Map.empty)
        files = takeDirectory db
        assets = files </> "application"
        app = application (Portal config db files "http://127.0.0.1:8080" limits (\_ _ -> pure ()) noEmail)
    createDirectory assets
    writeFile (assets </> "portal.js") ""
    observed <- newIORef status200
    let respond response = writeIORef observed (Wai.responseStatus response) >> pure ResponseReceived
        request method path expected = do
          let req = Wai.defaultRequest {Wai.requestMethod = method, Wai.pathInfo = path}
          _ <- app req respond
          readIORef observed `shouldReturn` expected
    request "GET" ["application", "portal.js"] status200
    request "GET" ["api", "registration-options"] status200
    request "GET" ["api", "region"] status200
    request "GET" ["api", "me"] status401
    request "GET" ["account.html"] status303
    request "GET" ["de", "account.html"] status303
    request "POST" ["api", "registrations"] status403
  it "restricts Google routes to Enterprise and traces connection failures" $ withPortal $ \db -> do
    now <- floor <$> getPOSIXTime
    traces <- newIORef []
    received <- newIORef Nothing
    let fresh = initial {attemptTime = now}
        token = Text.replicate 64 "a"
        site = "http://127.0.0.1:8080"
        global = Global Map.empty Map.empty Map.empty Nothing
        config = resolveSettings global (User Map.empty)
        report name details = modifyIORef' traces ((name, object details) :)
        app = application (Portal config db (takeDirectory db) site limits report noEmail)
        fields = [("Origin", Text.encodeUtf8 site), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
        send method path = do
          let req = Wai.defaultRequest {Wai.requestMethod = method, Wai.pathInfo = path, Wai.requestHeaders = fields}
          _ <- app req (\response -> writeIORef received (Just response) >> pure ResponseReceived)
          fmap Wai.responseStatus <$> readIORef received
        services = ["api", "me", "services"]
        connect = services ++ ["gmail", "connect"]
    reserveCode db limits "text" "requester" mobile fresh (Just (registration "Standard")) `shouldReturn` Right True
    verified <- verifyCode db limits fresh token
    either (expectationFailure . show) (const (pure ())) verified
    paid db
    send "GET" services `shouldReturn` Just status403
    send "POST" connect `shouldReturn` Just status403
    send "POST" (services ++ ["calendar", "connect"]) `shouldReturn` Just status403
    send "POST" (services ++ ["gmail", "pin"]) `shouldReturn` Just status403
    send "DELETE" (services ++ ["contacts"]) `shouldReturn` Just status403
    enableEnterprise db "web-signup" `shouldReturn` Right ()
    writeIORef traces []
    send "POST" connect `shouldReturn` Just status503
    result <- readIORef received
    events <- readIORef traces
    case (result, events) of
      (Just response, [("portal_request", event)]) -> do
        Wai.responseStatus response `shouldBe` status503
        textField "operation" event `shouldBe` Just "google_connect"
        textField "service" event `shouldBe` Just "gmail"
        textField "outcome" event `shouldBe` Just "google_unconfigured"
        let ref = Text.decodeUtf8 <$> lookup "X-Baerbel-Request-Id" (Wai.responseHeaders response)
        ref `shouldSatisfy` isJust
        ref `shouldBe` textField "request_id" event
      _ -> expectationFailure "Expected one portal trace for the connection request."
  it "reuses the saved desktop client for a private Google reconnect" $ withPortal $ \db -> do
    reserveCode db limits "text" "requester" mobile initial (Just (registration "Standard")) `shouldReturn` Right True
    verified <- verifyCode db limits initial "session"
    either (expectationFailure . show) (const (pure ())) verified
    paid db
    enableEnterprise db "web-signup" `shouldReturn` Right ()
    withConnection db (`execute_` "INSERT INTO oauth_clients VALUES ('desktop-client','private')")
    loaded <- readGlobal "config/global.yaml"
    either (expectationFailure . show) (checkGoogle db) loaded
  it "verifies a personal email and preserves a unique Bärbel address independently" $ withGlobal (withPortal . checkEmail)
  it "lets an active account choose an available email username once" $ withMailDomain (withPortal . checkUsername)
  it "rejects reserved email usernames whatever their case or separators" $
    map (validateEmailUsername ["no-reply", "info"]) ["NoReply", "no.reply", "In_fo", "infos"]
      `shouldBe` [Left (failure "reserved_email_username"), Left (failure "reserved_email_username"),
                  Left (failure "reserved_email_username"), Right "infos"]
  it "adds and imports private contacts and uses them in calls and incoming screening" $ withPortal checkAddressBook
  it "shows usage and per-account logs only to listed admin phones" $ withPortal checkAdmin
  it "prices the UK in pounds, the other signup countries in euros and everyone else in the fallback" $ withSettings $ \settings -> do
    let countries = fromRight [] (rule settings "portal" "countries")
    map (visitorCurrency countries "GBP") ["GB", "IE", "DE", "US", ""] `shouldBe` ["GBP", "EUR", "EUR", "GBP", "GBP"]
  it "accepts UK landlines and EU numbers, and sends UK landline codes by a call" $ withSettings $ \settings -> do
    let validate = Right
        countries = fromRight [] (rule settings "portal" "countries")
        landlineNumber = "+441174960123"
    validateMobile countries validate (Mobile "GB" "01174960123") `shouldBe` Right landlineNumber
    validateMobile countries validate (Mobile "GB" "07700900123") `shouldBe` Right "+447700900123"
    validateMobile countries validate (Mobile "GB" "08001234567") `shouldBe` Left (failure "invalid_mobile")
    validateMobile countries validate (Mobile "FR" "0612345678") `shouldBe` Right "+33612345678"
    validateMobile countries validate (Mobile "CH" "0791234567") `shouldBe` Left (failure "invalid_country")
    landline landlineNumber `shouldBe` True
    landline "+447700900123" `shouldBe` False
    landline "+33123456789" `shouldBe` False
    map callable [landlineNumber, "+447700900123", "+448001234567", "+33123456789"] `shouldBe` [True, True, False, False]
    let fields = codeCallFields landlineNumber "123456"
    mapM_ (\field -> fields `shouldContain` [field]) [("Channel", "Local/s@baerbel-code-dial/n"), ("Context", "baerbel-code-say"), ("Variable", "__PA_CODE=123456"), ("Variable", "__PA_CODE_NUMBER=" <> landlineNumber)]
  it "asks for a call only for a code this browser requested" $ withPortal $ \db -> do
    configured <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
    case configured of
      Left issue -> expectationFailure (show issue)
      Right settings -> do
        let app = application (Portal settings db (takeDirectory db) "http://127.0.0.1:8080" limits (\_ _ -> pure ()) noEmail)
            origin = [("Origin", "http://127.0.0.1:8080")]
        requestStatus app origin "POST" ["api","sign-in","challenges","unknown","call"] B.empty `shouldReturn` status400
  it "changes the registered phone only after the code sent to the new number" $ withPortal checkPhoneChange
  where
    failed issue = issue `shouldBe` failure "verification_invalid"

noEmail :: Draft -> IO (Either Failure ())
noEmail _ = expectationFailure "Unexpected outbound email" >> pure (Right ())

checkAdmin :: FilePath -> Expectation
checkAdmin db = do
  now <- floor <$> getPOSIXTime
  configured <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
  let fresh = initial {attemptTime = now}
      token = Text.replicate 64 "d"
      site = "http://127.0.0.1:8080"
      headers = [("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
      store = AccountStore db "web-signup"
      quiet _ _ = pure ()
  reserveCode db limits "text" "requester" mobile fresh (Just (registration "Standard")) `shouldReturn` Right True
  verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
  paid db
  meterReport store "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text.Text), "tool" .= ("contacts_search" :: Text.Text), "status" .= ("ok" :: Text.Text), "elapsed_ms" .= (420 :: Int)]
  meterReport store "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text.Text), "tool" .= ("contacts_search" :: Text.Text), "status" .= ("error" :: Text.Text), "error" .= ("contacts_unavailable" :: Text.Text)]
  meterReport store "owner" quiet "live_transcript" ["call_id" .= ("call-1" :: Text.Text), "delta" .= ("private words" :: Text.Text)]
  meterReport store "owner" quiet "live_provider_error" ["call_id" .= ("call-1" :: Text.Text), "code" .= ("provider_error" :: Text.Text)]
  meterReport store "owner" quiet "connected_call_finished" ["call_id" .= ("call-1" :: Text.Text), "destination" .= ("abroad" :: Text.Text), "seconds" .= (90 :: Int)]
  fmap (fmap (map entrySummary)) (accountLog db "web-signup" "warning" 10) `shouldReturn`
    Right ["Voice provider error code=provider_error", "Tool contacts_search error: contacts_unavailable"]
  fmap (fmap length) (accountLog db "" "info" 10) `shouldReturn` Right 4
  fmap (fmap length) (accountLog db "someone-else" "info" 10) `shouldReturn` Right 0
  fmap (fmap (map (\c -> (countSubject c, countUses c, countFailures c)))) (toolCounts db) `shouldReturn`
    Right [("contacts_search", 2, 1), ("abroad", 1, 0)]
  case configured of
    Left issue -> expectationFailure (show issue)
    Right settings -> do
      let admin = settings {settingsValues = Map.insert "PHONE_ASSISTANT_PORTAL_ADMINS" "other-admin, web-signup" (settingsValues settings)}
          app config = application (Portal config db (takeDirectory db) site limits (\_ _ -> pure ()) noEmail)
      forM_ [["api","admin","usage"], ["api","admin","logs"], ["api","admin","tools"], ["api","admin","api-usage"]] $ \path -> do
        requestStatus (app settings) headers "GET" path B.empty `shouldReturn` status404
        requestStatus (app admin) [] "GET" path B.empty `shouldReturn` status401
        requestStatus (app admin) headers "GET" path B.empty `shouldReturn` status200

checkAddressBook :: FilePath -> Expectation
checkAddressBook db = do
  now <- floor <$> getPOSIXTime
  configured <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
  let fresh = initial {attemptTime = now}
      token = Text.replicate 64 "c"
      site = "http://127.0.0.1:8080"
      headers = [("Origin", Text.encodeUtf8 site), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
      store = AccountStore db "web-signup"
      stranger = AccountStore db "other"
      base = ["api","me","contacts"]
      add = encodeBytes (Contact "Astrid West" "07400 123456" "")
      good = ["BEGIN:VCARD", "VERSION:4.0", "FN:Élo", " die", "TEL;TYPE=cell:tel:+447781123456", "END:VCARD"]
      malformed = ["BEGIN:VCARD", "VERSION:4.0", "FN:Missing number", "END:VCARD"]
      upload = Text.encodeUtf8 (Text.unlines (good ++ malformed))
      astrid = Contact "Astrid West" "+447400123456" ""
      elodie = Contact "Élodie" "+447781123456" "cell"
  reserveCode db limits "text" "requester" mobile fresh (Just (registration "Standard")) `shouldReturn` Right True
  verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
  paid db
  case configured of
    Left issue -> expectationFailure (show issue)
    Right settings -> do
      let app = application (Portal settings db (takeDirectory db) site limits (\_ _ -> pure ()) noEmail)
          submit = requestStatus app headers "POST"
      requestStatus app [] "GET" base B.empty `shouldReturn` status401
      requestStatus app [] "POST" base add `shouldReturn` status403
      requestStatus app headers "GET" base B.empty `shouldReturn` status200
      submit base add `shouldReturn` status200
      let importPath = base ++ ["import"]
      submit importPath "not a vCard" `shouldReturn` status400
      submit importPath upload `shouldReturn` status200
      submit importPath upload `shouldReturn` status200
      listContacts store `shouldReturn` Right [astrid, elodie]
      listContacts stranger `shouldReturn` Right []
      withServices (Just store) settings (checkCallLookups store) `shouldReturn` Right ()
      let removal = encodeBytes (Contact "Élodie" "+447781123456" "")
      requestStatus app [] "DELETE" base removal `shouldReturn` status403
      requestStatus app headers "DELETE" base removal `shouldReturn` status200
      fmap (fmap (filter ((== "Élodie") . contactName))) (listContacts store) `shouldReturn` Right []

checkCallLookups :: AccountStore -> Services -> IO (Either Failure ())
checkCallLookups store services = do
  lookupPublicCaller services "+447400123456" `shouldReturn` Just "Astrid"
  let query tools = do
        let arguments = object ["query" .= ("astrid" :: Text.Text), "limit" .= (3 :: Int)]
        found <- dispatch tools "contacts_search" arguments "id"
        fmap (textField "source") found `shouldBe` Right (Just "address_book")
        fmap (numberField "result_count") found `shouldBe` Right (Just 1)
        pure (Right ())
  withCallServices services query `shouldReturn` Right ()
  _ <- saveContacts store 0 [Contact "Another contact" "+447400123456" ""]
  lookupPublicCaller services "+447400123456" `shouldReturn` Nothing
  pure (Right ())

checkEmail :: Global -> FilePath -> Expectation
checkEmail global db = do
  now <- floor <$> getPOSIXTime
  outbound <- newIORef []
  let fresh = initial {attemptTime = now}
      token = Text.replicate 64 "c"
      site = "http://127.0.0.1:8080"
      other = "+447700900124"
      signup = (registration "Standard") {registrationEmail = Just "signup@example.com"}
      config = resolveSettings global (User (Map.fromList [("BAERBEL_MAIL_ENABLED", "true")]))
      disabled = resolveSettings global (User (Map.fromList [("BAERBEL_MAIL_ENABLED", "false")]))
      domain = setting config "BAERBEL_MAIL_DOMAIN"
      expected = templateSubject <$> rule config "portal_email" "verification"
      deliver draft = modifyIORef' outbound ((draftRecipient draft, draftSubject draft, draftBody draft) :) >> pure (Right ())
      portal cfg = application (Portal cfg db (takeDirectory db) site limits (\_ _ -> pure ()) deliver)
      fields = [("Origin", Text.encodeUtf8 site), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
      send cfg = postAccountEmail (portal cfg)
      ask cfg headers email = send cfg headers "challenge" (object ["email" .= (email :: Text.Text)])
      verify code = send config fields "verify" (object ["code" .= (code :: Text.Text)])
      view phone = accountView db phone (Just domain)
      contacts profile = (viewEmail profile, viewEmailVerified profile)
  reserveCode db limits "text" "requester" mobile fresh (Just signup) `shouldReturn` Right True
  verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
  paid db
  withConnection db (`execute_` "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('legacy','Standard','Legacy','+447700900124','')")
  initializePortal db `shouldReturn` Right ()
  original <- fmap viewBaerbelEmail <$> view mobile
  legacy <- fmap viewBaerbelEmail <$> view other
  either (expectationFailure . show) (`shouldSatisfy` isJust) original
  either (expectationFailure . show) (`shouldSatisfy` isJust) legacy
  original `shouldNotBe` legacy
  fmap (fmap contacts) (view mobile) `shouldReturn` Right (Just "signup@example.com", False)
  ask config [] "new@example.com" `shouldReturn` status403
  ask disabled fields "new@example.com" `shouldReturn` status503
  ask config fields "bad email" `shouldReturn` status400
  readIORef outbound `shouldReturn` []
  ask config fields "new@EXAMPLE.com" `shouldReturn` status202
  ask config fields "next@example.com" `shouldReturn` status429
  delivered <- readIORef outbound
  case delivered of
    [("new@example.com", subject, body)] | Right subject == expected -> do
      let digits = Text.concat (filter (validCode 6) (map (Text.filter isDigit) (Text.words body)))
      digits `shouldSatisfy` validCode 6
      verify digits `shouldReturn` status200
      verify digits `shouldReturn` status400
    _ -> expectationFailure "Expected one email to the candidate address"
  ask config fields "next@example.com" `shouldReturn` status429
  initializePortal db `shouldReturn` Right ()
  fmap (fmap contacts) (view mobile) `shouldReturn` Right (Just "new@example.com", True)
  fmap (fmap viewBaerbelEmail) (view mobile) `shouldReturn` original
  fmap (fmap contacts) (view other) `shouldReturn` Right (Nothing, False)

-- Fictional Ofcom drama numbers throughout.
checkPhoneChange :: FilePath -> Expectation
checkPhoneChange db = do
  now <- floor <$> getPOSIXTime
  let fresh = initial {attemptTime = now}
      token = Text.replicate 64 "c"
      taken = "+447700900124"
      wanted = "+447700900125"
  reserveCode db limits "text" "requester" mobile fresh (Just (registration "Standard")) `shouldReturn` Right True
  verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
  paid db
  withConnection db (`execute_` "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('legacy','Standard','Legacy','+447700900124','')")
  loaded <- loadSession db now token
  case loaded of
    Right (Just session) -> do
      let digest = codeDigest (sessionKey session)
      reservePhoneCode db limits session now taken (digest "111111") `shouldReturn` Left (failure "phone_in_use")
      reservePhoneCode db limits session now wanted (digest "222222") `shouldReturn` Right ()
      reservePhoneCode db limits session now wanted (digest "333333") `shouldReturn` Left (failure "verification_rate_limited")
      verifyPhoneCode db limits session now "999999" `shouldReturn` Left (failure "verification_invalid")
      fmap (fmap (fmap sessionPhone)) (loadSession db now token) `shouldReturn` Right (Just mobile)
      verifyPhoneCode db limits session now "222222" `shouldReturn` Right wanted
      fmap (fmap (fmap sessionPhone)) (loadSession db now token) `shouldReturn` Right (Just wanted)
      phones <- withConnection db (`query_` "SELECT phone FROM users WHERE id<>'legacy' UNION ALL SELECT phone FROM web_registrations WHERE verified_at IS NOT NULL")
      phones `shouldBe` [Only wanted, Only wanted]
      verifyPhoneCode db limits session now "222222" `shouldReturn` Left (failure "account_not_active")
      withConnection db (`execute_` "INSERT INTO sip_accounts VALUES ('+441170000300','own','test')")
      withConnection db (`execute_` "INSERT INTO pro_sip_accounts SELECT id,'+441170000300' FROM users WHERE phone='+447700900125'")
      moved <- loadSession db now token
      case moved of
        Right (Just pro) -> reservePhoneCode db limits pro (now + 3600) "+447700900126" (digest "444444") `shouldReturn` Left (failure "phone_change_unavailable")
        _ -> expectationFailure "Expected the moved session"
    other -> expectationFailure ("Expected a signed-in session, got " <> show (fmap (fmap sessionPhone) other))

postAccountEmail :: Wai.Application -> RequestHeaders -> Text.Text -> Value -> IO Status
postAccountEmail portal headers name payload = requestStatus portal headers "POST" path (encodeBytes payload)
  where path = ["api", "me", "email", name]

requestStatus :: Wai.Application -> RequestHeaders -> B.ByteString -> [Text.Text] -> B.ByteString -> IO Status
requestStatus portal headers method path payload = do
  chunk <- newIORef payload
  observed <- newIORef status200
  let readOnce = atomicModifyIORef' chunk (B.empty,)
      req = Wai.defaultRequest {Wai.requestMethod = method, Wai.pathInfo = path, Wai.requestHeaders = headers}
      respond response = writeIORef observed (Wai.responseStatus response) >> pure ResponseReceived
  _ <- portal (Wai.setRequestBodyChunks readOnce req) respond
  readIORef observed

checkUsername :: Text.Text -> FilePath -> Expectation
checkUsername domain db = do
  now <- floor <$> getPOSIXTime
  let fresh = initial {attemptTime = now}
      token = Text.replicate 64 "d"
      site = "http://127.0.0.1:8080"
      other = "+447700900124"
      reserved = Map.singleton "portal" (Map.singleton "reserved_email_usernames" (toJSON ["postmaster" :: Text.Text]))
      global = Global Map.empty reserved Map.empty Nothing
      values = Map.fromList [("BAERBEL_MAIL_ENABLED", "true"), ("BAERBEL_MAIL_DOMAIN", domain)]
      config = resolveSettings global (User values)
      portal = application (Portal config db (takeDirectory db) site limits (\_ _ -> pure ()) noEmail)
      headers = [("Origin", Text.encodeUtf8 site), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
      setUsername input = postAccountEmail portal headers "username" (object ["username" .= (input :: Text.Text)])
  reserveCode db limits "text" "requester" mobile fresh (Just (registration "Standard")) `shouldReturn` Right True
  verifyCode db limits fresh token >>= either (expectationFailure . show) (const (pure ()))
  paid db
  withConnection db (`execute_` "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('other','Standard','Other','+447700900124','')")
  initializePortal db `shouldReturn` Right ()
  setUsername "bad..name" `shouldReturn` status400
  setUsername "Post_Master" `shouldReturn` status409
  setUsername "Stefan.Hubner" `shouldReturn` status200
  setUsername "another" `shouldReturn` status409
  let otherSession = WebSession other now "other-session"
  chooseEmailUsername db otherSession "STEFAN.HUBNER" `shouldReturn` Left (failure "email_username_taken")
  chooseEmailUsername db otherSession "another" `shouldReturn` Right "another"
  initializePortal db `shouldReturn` Right ()
  let profile view = (viewBaerbelEmail view, viewBaerbelEmailUsernameSet view, viewEmail view)
  fmap (fmap profile) (accountView db mobile (Just domain))
    `shouldReturn` Right (Just ("stefan.hubner@" <> domain), True, Just "signup@example.com")

checkGoogle :: FilePath -> Global -> Expectation
checkGoogle db global = do
  googleConfigured config db site `shouldReturn` True
  googleConfigured config db "https://portal.example.com" `shouldReturn` False
  desktop <- startGoogle config db site session now "gmail" state "test-verifier"
  either (expectationFailure . show) (checkConsent "desktop-client" "http://127.0.0.1:8080/") desktop
  finish "/api/oauth/google/callback" declined `shouldReturn` Left (failure "oauth_invalid_callback")
  finish "/" declined `shouldReturn` Left (failure "authorization_declined")
  restarted <- startGoogle config db site session now "gmail" state "test-verifier"
  either (expectationFailure . show) (const (pure ())) restarted
  withConnection db (`execute_` "DELETE FROM enterprise_accounts WHERE user_id='web-signup'")
  finish "/" consent `shouldReturn` Left (failure "enterprise_required")
  enableEnterprise db "web-signup" `shouldReturn` Right ()
  finish "/" consent `shouldReturn` Right ()
  saved <- googleCredentials (AccountStore db "web-signup") "gmail"
  fmap (fmap refreshToken) saved `shouldBe` Right (Just "refresh-test")
  finish "/" consent `shouldReturn` Left (failure "oauth_attempt_expired")
  web <- startGoogle webConfig db site session now "gmail" "web-state" "test-verifier"
  either (expectationFailure . show) (checkConsent "web-client" "http://127.0.0.1:8080/api/oauth/google/callback") web
  where
    config = resolveSettings global (User Map.empty)
    webConfig = resolveSettings global (User values)
    values = Map.fromList [("PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_ID", "web-client"), ("PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_SECRET", "private")]
    site = "http://127.0.0.1:8080"
    session = WebSession mobile 60 "session"
    now = 70
    state = "google-state"
    declined = [("state", Just "google-state"), ("error", Just "access_denied")]
    consent = [("state", Just "google-state"), ("code", Just "code-test")]
    finish = finishGoogle (pure exchange) config db site session now
    exchange request = do
      case requestBody request of
        FormBody fields -> do
          lookup "redirect_uri" fields `shouldBe` Just "http://127.0.0.1:8080/"
          lookup "code_verifier" fields `shouldBe` Just "test-verifier"
        _ -> expectationFailure "Expected a Google token exchange form."
      let scopes = "https://www.googleapis.com/auth/gmail.readonly https://www.googleapis.com/auth/gmail.send" :: Text.Text
          token = object ["scope" .= scopes, "token_type" .= ("Bearer" :: Text.Text), "access_token" .= ("access-test" :: Text.Text), "refresh_token" .= ("refresh-test" :: Text.Text)]
      pure (Right (Response 200 [] (encodeBytes token)))
    checkConsent client target url = do
      let query = parseQuery (Text.encodeUtf8 (snd (Text.breakOn "?" url)))
      lookup "client_id" query `shouldBe` Just (Just client)
      lookup "redirect_uri" query `shouldBe` Just (Just target)

withPortal :: (FilePath -> IO ()) -> IO ()
withPortal action = withSystemTempDirectory "portal-test" $ \dir -> do
  let db = dir </> "users.sqlite3"
  schema <- Text.readFile "config/users.sql"
  withConnection db $ \conn -> do
    mapM_ (execute_ conn . Query) (statements schema)
    execute_ conn "INSERT INTO sip_accounts VALUES ('+441170000100','shared','private')"
    execute_ conn "INSERT INTO shared_sip_accounts VALUES ('Standard','+441170000100')"
  initializeAccounts db `shouldReturn` Right ()
  initializePortal db `shouldReturn` Right ()
  action db

statements :: Text.Text -> [Text.Text]
statements = filter (not . Text.null . Text.strip) . Text.splitOn ";"

limits :: Limits
limits = Limits 600 60 5 8 600 604800 900

mobile :: Text.Text
mobile = "+447700900123"

registration :: Text.Text -> Registration
registration plan = Registration "signup" "Test user" mobile plan (Just "signup@example.com") "awaiting_verification" Nothing Nothing

-- A portal without Revolut settings: closing an account without a subscription needs none.
closingPortal :: FilePath -> Wai.Application
closingPortal db = application (Portal config db (takeDirectory db) closingSite limits (\_ _ -> pure ()) noEmail)
  where config = resolveSettings (Global Map.empty Map.empty Map.empty Nothing) (User Map.empty)

closingSite :: Text.Text
closingSite = "http://127.0.0.1:8080"

closing :: Text.Text -> RequestHeaders
closing token = [("Origin", Text.encodeUtf8 closingSite), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]

-- The signup verifies its email: a resend waits, a wrong code counts, the right one moves it on.
verifySignup :: FilePath -> Text.Text -> Int -> Text.Text -> Expectation
verifySignup db token now next = loadSession db now token >>= either (expectationFailure . show) (maybe (expectationFailure "no session") check)
  where
    check session = do
      let digest = codeDigest (sessionKey session) "654321"
      reserveSignupEmailCode db limits session now "signup@example.com" digest `shouldReturn` Right "signup@example.com"
      reserveSignupEmailCode db limits session (now + 1) "signup@example.com" digest `shouldReturn` Left (failure "verification_rate_limited")
      verifySignupEmailCode db limits session (now + 2) "000000" `shouldReturn` Left (failure "verification_invalid")
      verifySignupEmailCode db limits session (now + 3) "654321" `shouldReturn` Right next

-- Revolut confirmed the first payment on the signup's subscription; tests about other things skip the email step.
paid :: FilePath -> Expectation
paid db = do
  withConnection db (`execute_` "UPDATE web_registrations SET status='awaiting_payment' WHERE id='signup' AND status='awaiting_email'")
  saveSubscription db "signup" "subscription" "order" 60 `shouldReturn` Right ()
  confirmSubscription db "subscription" "active" 61 >>= either (expectationFailure . show) (const (pure ()))

initial :: CodeAttempt
initial = attempt "browser" "123456"

attempt :: Text.Text -> Text.Text -> CodeAttempt
attempt browser code = CodeAttempt "signup" "registration" browser (codeDigest browser code) 60
