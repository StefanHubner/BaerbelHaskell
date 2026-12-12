{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
module PortalSpec (spec, withPortal) where

import Baerbel.Core.AddressBook (Contact(..))
import Baerbel.Core.Accounts (Plan(..), accountConfig)
import Baerbel.Runtime.Store.Provisioning (activatePro, stagePro)
import Baerbel.Core.Authorize (pkceChallenge)
import Baerbel.Core.Config (Global(..), Settings(..), User(..), resolveSettings, rule, setting)
import Baerbel.Core.Mail (Draft(..))
import Baerbel.Core.AccountLog (LogEntry(..), LogWording, ToolCount(..))
import Baerbel.Runtime.Store.Usage (accountLog, toolCounts)
import Baerbel.Runtime.Usage (meterReport)
import Baerbel.Runtime.Portal.CodeCall (codeCallFields)
import Baerbel.Core.PhoneNumber (numberValidator)
import Control.Monad (forM_, void)
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac)
import Data.ByteArray.Encoding (Base(Base16), convertToBase)
import Baerbel.Core.Error (Failure(..), failure)
import Baerbel.Core.HTTP (Body(FormBody), Request(requestBody, requestMethod, requestUrl), Response(..))
import Baerbel.Core.JSON (encodeBytes, numberField, textField)
import Baerbel.Core.OAuth (Credentials(refreshToken))
import Baerbel.Core.Portal
import qualified Baerbel.Core.Portal.Revolut as Revolut
import Baerbel.Runtime.Portal.Payments (settleSubscription, startCheckout)
import Baerbel.Runtime.Store.AddressBook (listContacts, saveContacts)
import Baerbel.Core.Portal.Config (PortalConfig(..), parsePortal, registrationTemplates)
import Baerbel.Core.Services (serviceRules)
import Baerbel.Runtime.Port.HTTP (RawSend, newClient)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Portal (Portal(..), application)
import Baerbel.Runtime.Portal.Google (finishGoogle, googleConfigured, startGoogle)
import Baerbel.Runtime.Store.Portal
import Baerbel.Runtime.Store.Mailbox (ensureAccountMailboxes)
import Baerbel.Core.Mailbox (validateEmailUsername)
import Baerbel.Runtime.Services (Services, dispatch, lookupPublicCaller, withCallServices, withServices)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Store.Accounts (enableEnterprise, googleCredentials, readAccounts)
import qualified Data.Map.Strict as Map
import Data.Aeson (Value, object, (.=))
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.ByteString as B
import Data.Char (isDigit)
import Data.Either (fromRight)
import Data.Maybe (isJust)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime)
import qualified Data.Text as Text
import Database.PostgreSQL.Simple (Connection, Only(..), execute, execute_, query_)
import qualified Network.Wai as Wai
import Network.Wai.Internal (ResponseReceived(..))
import Network.HTTP.Types (RequestHeaders, Status, parseQuery, status200, status202, status204, status303, status400, status401, status403, status404, status409, status429, status503)
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import TestDatabase (withTestDatabase)
import TestSupport (expectResult, required, withGlobal, withLocalSettings, withMailDomain, withSection, withSettings)

spec :: Spec
spec = describe "registration portal" $ sequence_
  [ it "activates Standard once, publishes its shared number and accepts the verified mobile for sign-in" $ withPortal $ \db conn _ -> sequence_
      [ reserveCode db limits "text" "requester" mobile initial (Just (registration Standard)) `shouldReturn` Right ()
      , verifyCode db limits (attempt "wrong-browser" "123456") "other" >>= either failed (const (expectationFailure "wrong browser verified"))
      , verifyCode db limits (attempt "browser" "999999") "other" >>= either failed (const (expectationFailure "wrong code verified"))
      , verifyCode db limits initial "session" >>= expectResult (\value -> fmap registrationStatus value `shouldBe` Just "awaiting_email")
      , verifyCode db limits initial "duplicate" >>= either failed (const (expectationFailure "code was replayed"))
      , verifySignup db "session" 61 "awaiting_payment"
      , saveSubscription db "signup" "subscription" "order" 60 `shouldReturn` Right ()
      , confirmSubscription db "subscription" (Billing "pending" Nothing) 61 `shouldReturn` Right (Just "awaiting_payment")
      , confirmSubscription db "subscription" (Billing "active" Nothing) 62 `shouldReturn` Right (Just "active")
      , confirmSubscription db "subscription" (Billing "active" Nothing) 63 `shouldReturn` Right (Just "active")
      , confirmSubscription db "elsewhere" (Billing "active" Nothing) 64 `shouldReturn` Right Nothing
      , accountView db mobile Nothing >>= \view ->
          let login = CodeAttempt "login" "signin" "browser" (codeDigest "browser" "234567") 121
          in sequence_
            [ fmap viewAccessNumber view `shouldBe` Right (Just "+441170000100")
            , fmap viewEmailVerified view `shouldBe` Right True
            , fmap viewBaerbelEmail view `shouldBe` Right Nothing
            , (query_ conn "SELECT (SELECT count(*) FROM web_registration_mail), (SELECT count(*) FROM web_welcome_mail)" :: IO [(Int, Int)]) `shouldReturn` [(1, 1)]
            , reserveCode db limits "text" "requester" mobile login Nothing `shouldReturn` Right ()
            , reserveCode db limits "text" "requester" "+447700900999" login {attemptId = "stranger"} Nothing `shouldReturn` Left (failure "account_not_found")
            , verifyCode db limits login "signed-in" >>= expectResult (\value -> fmap registrationStatus value `shouldBe` Nothing)
            , loadSession db 121 "signed-in" >>= expectResult (\value -> fmap sessionPhone value `shouldBe` Just mobile)
            ]
      ]
  , it "accepts only signed Revolut webhooks, which carry no browser origin" $ withPortal $ \db _ files ->
      withGlobal $ \global -> getPOSIXTime >>= \time ->
        let secrets = Map.fromList [("REVOLUT_SECRET_KEY", "sk_test"), ("REVOLUT_WEBHOOK_SECRET", "wsk_test")]
            body = "{\"event\":\"ORDER_COMPLETED\",\"order_id\":\"order-1\"}"
            now = floor (time * 1000) :: Integer
            stamp = Text.encodeUtf8 (Text.pack (show now))
            digest = hmac ("wsk_test" :: B.ByteString) ("v1." <> stamp <> "." <> body) :: HMAC SHA256
            headers signature = [("Revolut-Request-Timestamp", stamp), ("Revolut-Signature", signature)]
            config = resolveSettings global (User secrets)
            origin = setting config "PHONE_ASSISTANT_PORTAL_ORIGIN"
            portal = application (testPortal (parsed config) db files origin (\_ _ -> pure ()) noEmail)
            webhook signature = requestStatus portal (headers signature) "POST" ["api", "revolut", "webhook"] body
        in sequence_
          [ webhook ("v1=" <> convertToBase Base16 digest) `shouldReturn` status204
          , webhook "v1=00" `shouldReturn` status401
          ]
  , it "lets a call follow a text at once but waits before repeating either" $ withPortal $ \db _ _ -> sequence_
      [ reserveCode db limits "text" "requester" mobile initial (Just (registration Standard)) `shouldReturn` Right ()
      , reserveCode db limits "call" "requester" mobile initial {attemptTime = 61} Nothing `shouldReturn` Right ()
      , reserveCode db limits "text" "requester" mobile initial {attemptTime = 62} Nothing `shouldReturn` Left (failure "verification_rate_limited")
      , reserveCode db limits "call" "requester" mobile initial {attemptTime = 63} Nothing `shouldReturn` Left (failure "verification_rate_limited")
      ]
  , it "deletes a signup on request, confirms it by email and lets its phone register again" $ withGlobal $ \global -> withPortal $ \db _ files ->
      ((,) <$> currentSecond <*> newIORef []) >>= \(now, outbound) ->
        let token = Text.replicate 64 "e"
            settings = resolveSettings global (User Map.empty)
            expected = templateSubject <$> rule settings "portal_email" "account_deleted"
            deliver draft = modifyIORef' outbound ((draftRecipient draft, draftSubject draft) :) >> pure (Right ())
            portal = application (testPortal (parsed settings) db files closingSite (\_ _ -> pure ()) deliver)
        in sequence_
          [ signUp db Standard now token
          , requestStatus portal (closing token) "DELETE" ["api", "me"] "" `shouldReturn` status204
          , (Right <$> readIORef outbound) `shouldReturn` fmap (\subject -> [("signup@example.com", subject)]) expected
          , accountView db mobile Nothing >>= either (const (pure ())) (const (expectationFailure "account survived"))
          , reserveCode db limits "text" "other" mobile initial {attemptTime = now + 120} (Just (registration Standard)) `shouldReturn` Right ()
          ]
  , it "cancels renewal once, keeps paid access and allows deletion after expiry" $
      withSettings $ \settings -> withPortal (checkCancellation (parsed settings))
  , it "leaves renewal and service alone when the cycle or cancellation fails" $
      withSettings $ \settings -> withPortal (checkFailedCancellation (parsed settings))
  , it "expires overdue service and restores the staged Pro registration after payment" $
      withSettings $ \settings -> withPortal (checkOverdue (portalRevolut (parsed settings)))
  , it "reconciles external cancellations and completed subscriptions at the paid boundary" $
      withSettings $ \settings -> forM_ ["cancelled", "finished"] (withPortal . checkExternal (portalRevolut (parsed settings)))
  , it "checks the cycle order when cancellation overtakes the first payment webhook" $
      withSettings $ \settings -> withPortal (checkLatePayment (portalRevolut (parsed settings)))
  , it "removes a paid account with its subscription link" $ withPortal $ \db conn _ -> sequence_
      [ paid db conn Standard (attemptTime initial) "session"
      , deletePaid db 61 "session"
      , (query_ conn "SELECT count(*) FROM web_subscriptions" :: IO [Only Int]) `shouldReturn` [Only 0]
      ]
  , it "removes a staged Pro account and refuses an account set up outside the portal" $ withSettings $ \settings -> withPortal $ \db conn files ->
      currentSecond >>= \now ->
        let token = Text.replicate 64 "f"
            owner = Text.replicate 64 "c"
        in sequence_
          [ paid db conn Pro now token
          , stagePro db "signup" "+441170000101" "pro" "private" `shouldReturn` Right ()
          , deletePaid db now token
          , query_ conn "SELECT number FROM sip_accounts ORDER BY number" `shouldReturn` [Only ("+441170000100" :: Text.Text), Only "+441170000101"]
          , (query_ conn "SELECT count(*) FROM pro_sip_accounts" :: IO [Only Int]) `shouldReturn` [Only 0]
          , void (execute_ conn "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('owner','Standard','Owner','+447700900124','')")
          , void (execute conn "INSERT INTO web_sessions VALUES (?,?,?,?)" (pkceChallenge owner, "+447700900124" :: Text.Text, now, now + 600))
          , requestStatus (closingPortal settings db files) (closing owner) "DELETE" ["api", "me"] "" `shouldReturn` status409
          ]
  , it "leaves closing an Enterprise account to the operator" $ withSettings $ \settings -> withPortal $ \db conn files ->
      currentSecond >>= \now ->
        let token = Text.replicate 64 "d"
        in sequence_
          [ paid db conn Standard now token
          , enableEnterprise db "web-signup" `shouldReturn` Right ()
          , requestStatus (closingPortal settings db files) (closing token) "DELETE" ["api", "me"] "" `shouldReturn` status409
          , expectAccounts db ["web-signup"]
          ]
  , it "leaves a verified Pro sign-up for manual provisioning" $ withMailDomain $ \domain -> withPortal $ \db _ _ -> sequence_
      [ reserveCode db limits "text" "requester" mobile initial (Just (registration Pro)) `shouldReturn` Right ()
      , verifyCode db limits initial "session" >>= expectResult (\value -> fmap registrationStatus value `shouldBe` Just "awaiting_email")
      , verifySignup db "session" 61 "awaiting_payment"
      , saveSubscription db "signup" "subscription" "order" 60 `shouldReturn` Right ()
      , confirmSubscription db "subscription" (Billing "active" Nothing) 61 `shouldReturn` Right (Just "pending_provisioning")
      , accountView db mobile (Just domain) >>= checkPendingView domain
      , stagePro db "signup" "+441170000101" "pro" "private" `shouldReturn` Right ()
      , expectAccounts db []
      , activatePro db "signup" `shouldReturn` Right ()
      , fmap (fmap operatorStatus) <$> claimMail db operatorMail `shouldReturn` Right (Just (True, "active"))
      , expectAccounts db ["web-signup"]
      , fmap viewAccessNumber <$> accountView db mobile (Just domain) `shouldReturn` Right (Just "+441170000101")
      , enableEnterprise db "web-signup" `shouldReturn` Right ()
      , enableEnterprise db "web-signup" `shouldReturn` Right ()
      , fmap (\profile -> (viewPlan profile, viewAccessNumber profile)) <$> accountView db mobile Nothing `shouldReturn` Right ("Enterprise", Just "+441170000101")
      ]
  , it "keeps the Pro operator subject after activation and requests setup only while pending" $ withSettings (checkProMail . parsed)
  , it "keeps a missing setup order out of storage and resumes an existing payable order" $
      withPortal (\db conn _ -> withSettings (checkCheckout db conn . portalRevolut . parsed))
  , it "redirects an absent session and surfaces a failed lookup on the page and API" $
      withPortal (\db conn files -> withSettings (checkSessions db conn files . parsed))
  , it "serves the Ajax application and protects account access and cross-origin mutations" $ withPortal $ \db _ files ->
      let global = Global Map.empty Map.empty Map.empty Nothing
          config = resolveSettings global (User Map.empty)
          assets = files </> "application"
          app = application (testPortal (parsed config) db files "http://127.0.0.1:8080" (\_ _ -> pure ()) noEmail)
      in sequence_
        [ createDirectory assets
        , writeFile (assets </> "portal.js") ""
        , newIORef status200 >>= \observed ->
            let respond response = writeIORef observed (Wai.responseStatus response) >> pure ResponseReceived
                request method path expected =
                  let req = Wai.defaultRequest {Wai.requestMethod = method, Wai.pathInfo = path}
                  in app req respond *> (readIORef observed `shouldReturn` expected)
            in sequence_
              [ request "GET" ["application", "portal.js"] status200
              , request "GET" ["api", "registration-options"] status200
              , request "GET" ["api", "region"] status200
              , request "GET" ["api", "me"] status401
              , request "GET" ["account.html"] status303
              , request "GET" ["de", "account.html"] status303
              , request "POST" ["api", "registrations"] status403
              ]
        ]
  , it "restricts Google routes to Enterprise and traces connection failures" $ withGlobal $ \global -> withPortal $ \db conn files ->
      ((,,) <$> currentSecond <*> newIORef [] <*> newIORef Nothing) >>= \(now, traces, received) ->
        let token = Text.replicate 64 "a"
            site = "http://127.0.0.1:8080"
            config = resolveSettings global (User Map.empty)
            report name details = modifyIORef' traces ((name, object details) :)
            app = application (testPortal (parsed config) db files site report noEmail)
            fields = [("Origin", Text.encodeUtf8 site), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
            send method path =
              let req = Wai.defaultRequest {Wai.requestMethod = method, Wai.pathInfo = path, Wai.requestHeaders = fields}
                  record response = ResponseReceived <$ writeIORef received (Just response)
              in app req record *> (fmap Wai.responseStatus <$> readIORef received)
            services = ["api", "me", "services"]
            connect = services ++ ["gmail", "connect"]
        in sequence_
          [ paid db conn Standard now token
          , send "GET" services `shouldReturn` Just status403
          , send "POST" connect `shouldReturn` Just status403
          , send "POST" (services ++ ["calendar", "connect"]) `shouldReturn` Just status403
          , send "POST" (services ++ ["gmail", "pin"]) `shouldReturn` Just status403
          , send "DELETE" (services ++ ["contacts"]) `shouldReturn` Just status403
          , enableEnterprise db "web-signup" `shouldReturn` Right ()
          , writeIORef traces []
          , send "POST" connect `shouldReturn` Just status503
          , ((,) <$> readIORef received <*> readIORef traces) >>= \case
              (Just response, [("portal_request", event)]) ->
                let ref = Text.decodeUtf8 <$> lookup "X-Baerbel-Request-Id" (Wai.responseHeaders response)
                in sequence_
                  [ Wai.responseStatus response `shouldBe` status503
                  , textField "operation" event `shouldBe` Just "google_connect"
                  , textField "service" event `shouldBe` Just "gmail"
                  , textField "outcome" event `shouldBe` Just "google_unconfigured"
                  , ref `shouldSatisfy` isJust
                  , ref `shouldBe` textField "request_id" event
                  ]
              _ -> expectationFailure "Expected one portal trace for the connection request."
          ]
  , it "reuses the saved desktop client for a private Google reconnect" $ withPortal $ \db conn _ -> sequence_
      [ paid db conn Standard (attemptTime initial) "session"
      , enableEnterprise db "web-signup" `shouldReturn` Right ()
      , void (execute_ conn "INSERT INTO oauth_clients VALUES ('desktop-client','private')")
      , withGlobal (checkGoogle db conn)
      ]
  , it "verifies a personal email and preserves a unique Bärbel address independently" $ withGlobal (withPortal . checkEmail)
  , it "lets an active account choose an available email username once" $ withGlobal (\global -> withMailDomain (withPortal . checkUsername global))
  , it "rejects reserved email usernames whatever their case or separators" $
      map (validateEmailUsername ["no-reply", "info"]) ["NoReply", "no.reply", "In_fo", "infos"]
        `shouldBe` [Left (failure "reserved_email_username"), Left (failure "reserved_email_username"),
                    Left (failure "reserved_email_username"), Right "infos"]
  , it "adds and imports private contacts and uses them in calls and incoming screening" $ withPortal checkAddressBook
  , it "shows usage and per-account logs only to listed admin phones" $ withSection "account_log" (withPortal . checkAdmin)
  , it "prices the UK in pounds, the other signup countries in euros and everyone else in the fallback" $ withSettings $ \settings ->
      let countries = fromRight [] (rule settings "portal" "countries")
      in map (visitorCurrency countries "GBP") ["GB", "IE", "DE", "US", ""] `shouldBe` ["GBP", "EUR", "EUR", "GBP", "GBP"]
  , -- The phone data alone decides: landlines and mobiles of every signup country, no premium or freephone numbers.
    it "accepts landlines and mobiles of the signup countries and builds a code call for any of them" $ withSettings $ \settings ->
      let validate = required (numberValidator settings)
          countries = fromRight [] (rule settings "portal" "countries")
          landlineNumber = "+441174960123"
          fields = codeCallFields 35 landlineNumber "123456"
      in sequence_
        [ validateMobile countries validate (Mobile "GB" "01174960123") `shouldBe` Right landlineNumber
        , validateMobile countries validate (Mobile "GB" "07400123456") `shouldBe` Right "+447400123456"
        , validateMobile countries validate (Mobile "GB" "08001234567") `shouldBe` Left (failure "invalid_mobile")
        , validateMobile countries validate (Mobile "FR" "0612345678") `shouldBe` Right "+33612345678"
        , validateMobile countries validate (Mobile "CH" "0791234567") `shouldBe` Left (failure "invalid_country")
        , verificationChannel ByText landlineNumber `shouldBe` ByCall
        , verificationChannel ByText "+447400123456" `shouldBe` ByText
        , verificationChannel ByCall "+447400123456" `shouldBe` ByCall
        , verificationChannel ByText "+33612345678" `shouldBe` ByText
        , mapM_ (\field -> fields `shouldContain` [field]) [("Channel", "Local/s@baerbel-code-dial/n"), ("Context", "baerbel-code-say"), ("Variable", "__PA_CODE=123456"), ("Variable", "__PA_CODE_NUMBER=" <> landlineNumber)]
        ]
  , it "asks for a call only for a code this browser requested" $ withPortal $ \db _ files ->
      withLocalSettings $ \settings ->
          let app = application (testPortal (parsed settings) db files "http://127.0.0.1:8080" (\_ _ -> pure ()) noEmail)
              origin = [("Origin", "http://127.0.0.1:8080")]
          in requestStatus app origin "POST" ["api","sign-in","challenges","unknown","call"] B.empty `shouldReturn` status400
  , it "changes the registered phone only after the code sent to the new number" $ withPortal checkPhoneChange
  ]
  where
    failed issue = issue `shouldBe` failure "verification_invalid"
    checkPendingView domain view = sequence_
      [ fmap viewStatus view `shouldBe` Right "pending_provisioning"
      , fmap viewAccessNumber view `shouldBe` Right Nothing
      , fmap (fmap (Text.isSuffixOf ("@" <> domain)) . viewBaerbelEmail) view `shouldBe` Right (Just True)
      ]
    operatorStatus mail = (registrationPlan reg == Pro, registrationStatus reg)
      where reg = mailRegistration mail

expectAccounts :: Database -> [Text.Text] -> Expectation
expectAccounts db expected = fmap Map.keys <$> readAccounts db `shouldReturn` Right expected

withSession :: Database -> Int -> Text.Text -> (WebSession -> Expectation) -> Expectation
withSession db now token action = loadSession db now token >>= expectResult (maybe (expectationFailure "no session") action)

deletePaid :: Database -> Int -> Text.Text -> Expectation
deletePaid db now token = withSession db now token remove *> expectAccounts db []
  where
    remove session = paymentFor db session >>= expectResult (delete . fst)
    delete reg = deleteRegistration db reg `shouldReturn` Right ()

currentSecond :: IO Int
currentSecond = floor <$> getPOSIXTime

noEmail :: Draft -> IO (Either Failure ())
noEmail _ = expectationFailure "Unexpected outbound email" >> pure (Right ())

checkAdmin :: LogWording -> Database -> Connection -> FilePath -> Expectation
checkAdmin says db conn files =
  currentSecond >>= \now ->
    let token = Text.replicate 64 "d"
        site = "http://127.0.0.1:8080"
        headers = [("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
        store = AccountStore db "web-signup"
        quiet _ _ = pure ()
    in sequence_
      [ paid db conn Standard now token
      , meterReport says store "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text.Text), "tool" .= ("contacts_search" :: Text.Text), "status" .= ("ok" :: Text.Text), "elapsed_ms" .= (420 :: Int)]
      , meterReport says store "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text.Text), "tool" .= ("contacts_search" :: Text.Text), "status" .= ("error" :: Text.Text), "error" .= ("contacts_unavailable" :: Text.Text)]
      , meterReport says store "owner" quiet "live_transcript" ["call_id" .= ("call-1" :: Text.Text), "delta" .= ("private words" :: Text.Text)]
      , void (execute_ conn "INSERT INTO call_trace (user_id, at, call_id, event, fields) VALUES ('web-signup', now(), 'call-1', 'live_transcript', '{\"speaker\":\"user\",\"delta\":\"hello\"}')")
      , meterReport says store "owner" quiet "live_provider_error" ["call_id" .= ("call-1" :: Text.Text), "code" .= ("provider_error" :: Text.Text)]
      , meterReport says store "owner" quiet "connected_call_finished" ["call_id" .= ("call-1" :: Text.Text), "destination" .= ("abroad" :: Text.Text), "seconds" .= (90 :: Int)]
      , fmap (fmap (map entrySummary)) (accountLog db "web-signup" "warning" Nothing 10) `shouldReturn`
          Right ["Voice provider error code=provider_error", "Tool contacts_search error: contacts_unavailable"]
      , fmap (fmap length) (accountLog db "" "info" Nothing 10) `shouldReturn` Right 4
      , fmap (fmap length) (accountLog db "someone-else" "info" Nothing 10) `shouldReturn` Right 0
      , fmap (fmap (map (\c -> (countSubject c, countUses c, countFailures c)))) (toolCounts db) `shouldReturn`
          Right [("contacts_search", 2, 1), ("abroad", 1, 0)]
      , withLocalSettings $ \settings ->
            let admin = settings {settingsValues = Map.insert "PHONE_ASSISTANT_PORTAL_ADMINS" "other-admin, web-signup" (settingsValues settings)}
                app config = application (testPortal (parsed config) db files site (\_ _ -> pure ()) noEmail)
                reports = [["usage"], ["logs"], ["tools"], ["api-usage"], ["transcripts"], ["transcripts","web-signup","call-1"]]
                logs cursor req = app admin req {Wai.queryString = [("before", Just cursor)]}
                getLogs cursor = requestStatus (logs cursor) headers "GET" ["api","admin","logs"] B.empty
            in sequence_
              [ forM_ (map (["api","admin"] ++) reports) $ \path -> sequence_
                  [ requestStatus (app settings) headers "GET" path B.empty `shouldReturn` status404
                  , requestStatus (app admin) [] "GET" path B.empty `shouldReturn` status401
                  , requestStatus (app admin) headers "GET" path B.empty `shouldReturn` status200
                  ]
              , getLogs "1" `shouldReturn` status200
              , getLogs "1x" `shouldReturn` status400
              ]
      ]

checkAddressBook :: Database -> Connection -> FilePath -> Expectation
checkAddressBook db conn files =
  currentSecond >>= \now ->
    let token = Text.replicate 64 "c"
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
    in sequence_
      [ paid db conn Standard now token
      , withLocalSettings $ \settings ->
            let app = application (testPortal (parsed settings) db files site (\_ _ -> pure ()) noEmail)
                submit = requestStatus app headers "POST"
                importPath = base ++ ["import"]
            in sequence_
              [ requestStatus app [] "GET" base B.empty `shouldReturn` status401
              , requestStatus app [] "POST" base add `shouldReturn` status403
              , requestStatus app headers "GET" base B.empty `shouldReturn` status200
              , submit base add `shouldReturn` status200
              , submit importPath "not a vCard" `shouldReturn` status400
              , submit importPath upload `shouldReturn` status200
              , submit importPath upload `shouldReturn` status200
              , listContacts store `shouldReturn` Right [astrid, elodie]
              , listContacts stranger `shouldReturn` Right []
              , newClient >>= \client ->
                  let removal = encodeBytes (Contact "Élodie" "+447781123456" "")
                  in sequence_
                    [ withServices client store (const (pure ())) (required (serviceRules settings)) (required (accountConfig "44" settings)) (checkCallLookups store) `shouldReturn` Right ()
                    , requestStatus app [] "DELETE" base removal `shouldReturn` status403
                    , requestStatus app headers "DELETE" base removal `shouldReturn` status200
                    , fmap (fmap (filter ((== "Élodie") . contactName))) (listContacts store) `shouldReturn` Right []
                    ]
              ]
      ]

checkCallLookups :: AccountStore -> Services -> IO (Either Failure ())
checkCallLookups store services =
  let query tools =
        let arguments = object ["query" .= ("astrid" :: Text.Text), "limit" .= (3 :: Int)]
        in dispatch tools "contacts_search" arguments "id" >>= \found ->
          Right () <$ sequence_
            [ fmap (textField "source") found `shouldBe` Right (Just "address_book")
            , fmap (numberField "result_count") found `shouldBe` Right (Just 1)
            ]
  in Right () <$ sequence_
    [ lookupPublicCaller services "+447400123456" `shouldReturn` Just "Astrid"
    , withCallServices services query `shouldReturn` Right ()
    , void (saveContacts store 0 [Contact "Another contact" "+447400123456" ""])
    , lookupPublicCaller services "+447400123456" `shouldReturn` Nothing
    ]

checkEmail :: Global -> Database -> Connection -> FilePath -> Expectation
checkEmail global db conn files =
  ((,) <$> currentSecond <*> newIORef []) >>= \(now, outbound) ->
    let token = Text.replicate 64 "c"
        site = "http://127.0.0.1:8080"
        other = "+447700900124"
        config = resolveSettings global (User (Map.fromList [("BAERBEL_MAIL_ENABLED", "true")]))
        disabled = resolveSettings global (User (Map.fromList [("BAERBEL_MAIL_ENABLED", "false")]))
        domain = setting config "BAERBEL_MAIL_DOMAIN"
        expected = templateSubject <$> rule config "portal_email" "verification"
        deliver draft = modifyIORef' outbound ((draftRecipient draft, draftSubject draft, draftBody draft) :) >> pure (Right ())
        portal cfg = application (testPortal (parsed cfg) db files site (\_ _ -> pure ()) deliver)
        fields = [("Origin", Text.encodeUtf8 site), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
        send cfg = postAccountEmail (portal cfg)
        ask cfg headers email = send cfg headers "challenge" (object ["email" .= (email :: Text.Text)])
        verify code = send config fields "verify" (object ["code" .= (code :: Text.Text)])
        view phone = accountView db phone (Just domain)
        address phone = fmap viewBaerbelEmail <$> view phone
        contacts profile = (viewEmail profile, viewEmailVerified profile)
    in sequence_
      [ paid db conn Standard now token
      , void (execute_ conn "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('legacy','Standard','Legacy','+447700900124','')")
      , ensureAccountMailboxes db `shouldReturn` Right ()
      , ((,) <$> address mobile <*> address other) >>= \(original, legacy) ->
          sequence_
            [ expectResult (`shouldSatisfy` isJust) original
            , expectResult (`shouldSatisfy` isJust) legacy
            , original `shouldNotBe` legacy
            , fmap (fmap contacts) (view mobile) `shouldReturn` Right (Just "signup@example.com", False)
            , ask config [] "new@example.com" `shouldReturn` status403
            , ask disabled fields "new@example.com" `shouldReturn` status503
            , ask config fields "bad email" `shouldReturn` status400
            , readIORef outbound `shouldReturn` []
            , ask config fields "new@EXAMPLE.com" `shouldReturn` status202
            , ask config fields "next@example.com" `shouldReturn` status429
            , readIORef outbound >>= \case
                [("new@example.com", subject, body)] | Right subject == expected ->
                  let digits = Text.concat (filter (validCode 6) (map (Text.filter isDigit) (Text.words body)))
                  in sequence_
                    [ digits `shouldSatisfy` validCode 6
                    , verify digits `shouldReturn` status200
                    , verify digits `shouldReturn` status400
                    ]
                _ -> expectationFailure "Expected one email to the candidate address"
            , ask config fields "next@example.com" `shouldReturn` status429
            , ensureAccountMailboxes db `shouldReturn` Right ()
            , fmap (fmap contacts) (view mobile) `shouldReturn` Right (Just "new@example.com", True)
            , fmap (fmap viewBaerbelEmail) (view mobile) `shouldReturn` original
            , fmap (fmap contacts) (view other) `shouldReturn` Right (Nothing, False)
            ]
      ]

-- Fictional Ofcom drama numbers throughout.
checkPhoneChange :: Database -> Connection -> FilePath -> Expectation
checkPhoneChange db conn _ =
  currentSecond >>= \now ->
    let token = Text.replicate 64 "c"
        taken = "+447700900124"
        wanted = "+447700900125"
    in sequence_
      [ paid db conn Standard now token
      , void (execute_ conn "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('legacy','Standard','Legacy','+447700900124','')")
      , loadSession db now token >>= \case
          Right (Just session) ->
            let digest = codeDigest (sessionKey session)
            in sequence_
              [ reservePhoneCode db limits session now taken (digest "111111") `shouldReturn` Left (failure "phone_in_use")
              , reservePhoneCode db limits session now wanted (digest "222222") `shouldReturn` Right ()
              , reservePhoneCode db limits session now wanted (digest "333333") `shouldReturn` Left (failure "verification_rate_limited")
              , verifyPhoneCode db limits session now "999999" `shouldReturn` Left (failure "verification_invalid")
              , fmap (fmap (fmap sessionPhone)) (loadSession db now token) `shouldReturn` Right (Just mobile)
              , verifyPhoneCode db limits session now "222222" `shouldReturn` Right wanted
              , fmap (fmap (fmap sessionPhone)) (loadSession db now token) `shouldReturn` Right (Just wanted)
              , query_ conn "SELECT phone FROM users WHERE id<>'legacy' UNION ALL SELECT phone FROM web_registrations WHERE verified_at IS NOT NULL" `shouldReturn` [Only wanted, Only wanted]
              , verifyPhoneCode db limits session now "222222" `shouldReturn` Left (failure "account_not_active")
              , void (execute_ conn "INSERT INTO sip_accounts VALUES ('+441170000300','own','test')")
              , void (execute_ conn "INSERT INTO pro_sip_accounts SELECT id,'+441170000300' FROM users WHERE phone='+447700900125'")
              , loadSession db now token >>= \case
                  Right (Just pro) -> reservePhoneCode db limits pro (now + 3600) "+447700900126" (digest "444444") `shouldReturn` Left (failure "phone_change_unavailable")
                  _ -> expectationFailure "Expected the moved session"
              ]
          other -> expectationFailure ("Expected a signed-in session, got " <> show (fmap (fmap sessionPhone) other))
      ]

postAccountEmail :: Wai.Application -> RequestHeaders -> Text.Text -> Value -> IO Status
postAccountEmail portal headers name payload = requestStatus portal headers "POST" path (encodeBytes payload)
  where path = ["api", "me", "email", name]

requestStatus :: Wai.Application -> RequestHeaders -> B.ByteString -> [Text.Text] -> B.ByteString -> IO Status
requestStatus portal headers method path payload =
  ((,) <$> newIORef payload <*> newIORef status200) >>= \(chunk, observed) ->
    let readOnce = atomicModifyIORef' chunk (B.empty,)
        req = Wai.defaultRequest {Wai.requestMethod = method, Wai.pathInfo = path, Wai.requestHeaders = headers}
        respond response = writeIORef observed (Wai.responseStatus response) >> pure ResponseReceived
    in portal (Wai.setRequestBodyChunks readOnce req) respond *> readIORef observed

checkUsername :: Global -> Text.Text -> Database -> Connection -> FilePath -> Expectation
checkUsername global domain db conn files =
  currentSecond >>= \now ->
    let token = Text.replicate 64 "d"
        site = "http://127.0.0.1:8080"
        other = "+447700900124"
        values = Map.fromList [("BAERBEL_MAIL_ENABLED", "true"), ("BAERBEL_MAIL_DOMAIN", domain)]
        config = resolveSettings global (User values)
        portal = application (testPortal (parsed config) db files site (\_ _ -> pure ()) noEmail)
        headers = [("Origin", Text.encodeUtf8 site), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]
        setUsername input = postAccountEmail portal headers "username" (object ["username" .= (input :: Text.Text)])
        otherSession = WebSession other now "other-session"
        profile view = (viewBaerbelEmail view, viewBaerbelEmailUsernameSet view, viewEmail view)
    in sequence_
      [ paid db conn Standard now token
      , void (execute_ conn "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('other','Standard','Other','+447700900124','')")
      , ensureAccountMailboxes db `shouldReturn` Right ()
      , setUsername "bad..name" `shouldReturn` status400
      , setUsername "Post_Master" `shouldReturn` status409
      , setUsername "Stefan.Hubner" `shouldReturn` status200
      , setUsername "another" `shouldReturn` status409
      , chooseEmailUsername db otherSession "STEFAN.HUBNER" `shouldReturn` Left (failure "email_username_taken")
      , chooseEmailUsername db otherSession "another" `shouldReturn` Right "another"
      , ensureAccountMailboxes db `shouldReturn` Right ()
      , fmap (fmap profile) (accountView db mobile (Just domain))
          `shouldReturn` Right (Just ("stefan.hubner@" <> domain), True, Just "signup@example.com")
      ]

checkGoogle :: Database -> Connection -> Global -> Expectation
checkGoogle db conn global = sequence_
  [ googleConfigured (parsed config) db site `shouldReturn` True
  , googleConfigured (parsed config) db "https://portal.example.com" `shouldReturn` False
  , startDesktop >>= expectResult (checkConsent "desktop-client" "http://127.0.0.1:8080/")
  , finish "/api/oauth/google/callback" declined `shouldReturn` Left (failure "oauth_invalid_callback")
  , finish "/" declined `shouldReturn` Left (failure "authorization_declined")
  , startDesktop >>= expectResult (const (pure ()))
  , void (execute_ conn "DELETE FROM enterprise_accounts WHERE user_id='web-signup'")
  , finish "/" consent `shouldReturn` Left (failure "enterprise_required")
  , enableEnterprise db "web-signup" `shouldReturn` Right ()
  , finish "/" consent `shouldReturn` Right ()
  , fmap (fmap refreshToken) <$> googleCredentials (AccountStore db "web-signup") "gmail" `shouldReturn` Right (Just "refresh-test")
  , finish "/" consent `shouldReturn` Left (failure "oauth_attempt_expired")
  , startGoogle (parsed webConfig) db site session now "gmail" "web-state" "test-verifier" >>= expectResult (checkConsent "web-client" "http://127.0.0.1:8080/api/oauth/google/callback")
  ]
  where
    config = resolveSettings global (User Map.empty)
    webConfig = resolveSettings global (User values)
    values = Map.fromList [("PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_ID", "web-client"), ("PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_SECRET", "private")]
    site = "http://127.0.0.1:8080"
    session = WebSession mobile 60 "session"
    now = 70
    state = "google-state"
    startDesktop = startGoogle (parsed config) db site session now "gmail" state "test-verifier"
    declined = [("state", Just "google-state"), ("error", Just "access_denied")]
    consent = [("state", Just "google-state"), ("code", Just "code-test")]
    finish = finishGoogle exchange (parsed config) db site session now
    exchange request =
      let scopes = "https://www.googleapis.com/auth/gmail.readonly https://www.googleapis.com/auth/gmail.send" :: Text.Text
          token = object ["scope" .= scopes, "token_type" .= ("Bearer" :: Text.Text), "access_token" .= ("access-test" :: Text.Text), "refresh_token" .= ("refresh-test" :: Text.Text)]
      in Right (Response 200 [] (encodeBytes token)) <$ (case requestBody request of
        FormBody fields -> sequence_
          [ lookup "redirect_uri" fields `shouldBe` Just "http://127.0.0.1:8080/"
          , lookup "code_verifier" fields `shouldBe` Just "test-verifier"
          ]
        _ -> expectationFailure "Expected a Google token exchange form.")
    checkConsent client target url =
      let query = parseQuery (Text.encodeUtf8 (snd (Text.breakOn "?" url)))
      in sequence_
        [ lookup "client_id" query `shouldBe` Just (Just client)
        , lookup "redirect_uri" query `shouldBe` Just (Just target)
        ]

-- The portal's database with the shared line, a connection for fixture SQL and a directory for frontend files.
withPortal :: (Database -> Connection -> FilePath -> IO ()) -> IO ()
withPortal action = withSystemTempDirectory "portal-test" $ \files -> withTestDatabase $ \db conn -> sequence_
  [ void (execute_ conn "INSERT INTO sip_accounts VALUES ('+441170000100','shared','private')")
  , void (execute_ conn "INSERT INTO shared_sip_accounts VALUES ('Standard','+441170000100')")
  , ensureAccountMailboxes db `shouldReturn` Right ()
  , action db conn files
  ]

-- A portal over the parsed setup at the given origin, with the test limits.
testPortal :: PortalConfig -> Database -> FilePath -> Text.Text -> Report -> (Draft -> IO (Either Failure ())) -> Portal
testPortal conf db files site report email = Portal conf {portalOrigin = site, portalLimits = limits} db files report email offline
  where offline _ = pure (Left (Failure "connection_failed" True))

limits :: Limits
limits = Limits 600 60 5 8 600 604800 900

mobile :: Text.Text
mobile = "+447700900123"

checkSessions :: Database -> Connection -> FilePath -> PortalConfig -> Expectation
checkSessions db conn files conf = sequence_
  [ page [] `shouldReturn` status303
  , void (execute_ conn "ALTER TABLE web_sessions RENAME TO unavailable_sessions")
  , page cookieHeader `shouldReturn` status503
  , requestStatus app cookieHeader "GET" ["api", "me"] "" `shouldReturn` status503 ]
  where
    app = application (testPortal conf db files closingSite (\_ _ -> pure ()) noEmail)
    page headers = requestStatus app headers "GET" ["de", "account.html"] ""
    cookieHeader = [("Cookie", "baerbel-session=" <> B.replicate 64 97)]

-- A provider with a real subscription/cycle boundary and no network access.
billingProvider :: Text.Text -> Int -> RawSend
billingProvider = cycleProvider "completed"

cycleProvider :: Text.Text -> Text.Text -> Int -> RawSend
cycleProvider payment state end req
  | target "GET" "/subscriptions/subscription" = respond subscription
  | target "GET" "/subscriptions/subscription/cycles/current" = respond period
  | target "GET" "/orders/order" = respond ["state" .= payment, "amount" .= (125 :: Int), "currency" .= ("GBP" :: Text.Text)]
  | target "POST" "/subscriptions/subscription/cancel" = pure (Right (Response 204 [] ""))
  | otherwise = pure (Left (failure "unexpected_revolut_request"))
  where
    target method path = requestMethod req == method && path `Text.isSuffixOf` requestUrl req
    respond fields = pure (Right (Response 200 [] (encodeBytes (object fields))))
    subscription = ["id" .= ("subscription" :: Text.Text), "state" .= state, "plan_id" .= ("plan" :: Text.Text)
      , "plan_variation_id" .= ("pro" :: Text.Text), "current_cycle_id" .= ("current" :: Text.Text)]
    period = ["start_date" .= posixSecondsToUTCTime 70, "end_date" .= posixSecondsToUTCTime (fromIntegral end)
      , "order_id" .= ("order" :: Text.Text)]

cancelPath :: [Text.Text]
cancelPath = ["api", "me", "subscription", "cancel"]

checkCancellation :: PortalConfig -> Database -> Connection -> FilePath -> Expectation
checkCancellation config db conn files = ((,) <$> currentSecond <*> newIORef []) >>= \(now, methods) ->
  let token = Text.replicate 64 "a"
      end = now + 500
      send req = modifyIORef' methods (requestMethod req :) *> billingProvider "active" end req
      portal = application (testPortal config db files closingSite (\_ _ -> pure ()) noEmail) {portalSend = send}
      cancel headers = requestStatus portal headers "POST" cancelPath ""
      profile view = (viewStatus view, viewServiceEndsAt view, viewCanCancelSubscription view, viewCanDeleteAccount view)
      check status ends allowed = fmap profile <$> accountView db mobile Nothing `shouldReturn` Right (status, ends, allowed, True)
  in sequence_
    [ paid db conn Standard now token
    , check "active" Nothing True
    , void (execute_ conn "UPDATE web_email_accounts SET email='current@example.com' WHERE user_id='web-signup'")
    , cancel [] `shouldReturn` status403
    , cancel (take 1 (closing token)) `shouldReturn` status401
    , cancel (closing token) `shouldReturn` status200
    , cancel (closing token) `shouldReturn` status200
    , readIORef methods `shouldReturn` ["POST", "GET", "GET"]
    , check "active" (Just end) False
    , subscriptionsToCheck db `shouldReturn` Right []
    , claimMail db subscriptionMail >>= expectResult (\item -> sequence_
        [ (item >>= mailBilling) `shouldBe` Just (Billing "cancelled" (Just end))
        , (item >>= registrationEmail . mailRegistration) `shouldBe` Just "current@example.com" ])
    , confirmSubscription db "subscription" (Billing "active" Nothing) now `shouldReturn` Right (Just "active")
    , fmap (fmap mailBilling) <$> claimMail db subscriptionMail `shouldReturn` Right Nothing
    , expireServices db (end - 1) `shouldReturn` Right ()
    , expectAccounts db ["web-signup"]
    , expireServices db end `shouldReturn` Right ()
    , expireServices db end `shouldReturn` Right ()
    , expectAccounts db []
    , check "expired" (Just end) False
    , withSession db end token (\session -> fmap (fmap accountStoreId) (activeAccountFor db session) `shouldReturn` Left (failure "account_not_active"))
    , deletePaid db end token
    , query_ conn "SELECT count(*) FROM web_service_ends" `shouldReturn` [Only (0 :: Int)]
    ]

checkFailedCancellation :: PortalConfig -> Database -> Connection -> FilePath -> Expectation
checkFailedCancellation config db conn files = currentSecond >>= \now ->
  let token = Text.replicate 64 "b"
      base = testPortal config db files closingSite (\_ _ -> pure ()) noEmail
      cancel deliver = requestStatus (application base {portalSend = deliver}) (closing token) "POST" cancelPath ""
      failAt path req
        | path `Text.isSuffixOf` requestUrl req = pure (Right (Response 503 [] ""))
        | requestMethod req == "POST" = Left (failure "unexpected_request") <$ expectationFailure "cancelled without a billing period"
        | otherwise = billingProvider "active" (now + 500) req
  in sequence_
    [ paid db conn Standard now token
    , cancel (failAt "/cycles/current") `shouldReturn` status503
    , cancel (failAt "/cancel") `shouldReturn` status503
    , fmap viewCanCancelSubscription <$> accountView db mobile Nothing `shouldReturn` Right True
    , expectAccounts db ["web-signup"]
    , enableEnterprise db "web-signup" `shouldReturn` Right ()
    , cancel (billingProvider "active" 100) `shouldReturn` status409
    ]

checkOverdue :: Revolut.Revolut -> Database -> Connection -> FilePath -> Expectation
checkOverdue api db conn _ = sequence_
  [ paid db conn Pro 60 "session"
  , stagePro db "signup" "+441170000101" "pro" "private" `shouldReturn` Right ()
  , refresh "overdue" 71 `shouldReturn` Right (Just "expired")
  , fmap viewServiceEndsAt <$> accountView db mobile Nothing `shouldReturn` Right (Just 70)
  , subscriptionsToCheck db `shouldReturn` Right ["subscription"]
  , expectAccounts db []
  , refresh "active" 72 `shouldReturn` Right (Just "pending_provisioning")
  , fmap viewServiceEndsAt <$> accountView db mobile Nothing `shouldReturn` Right Nothing
  , expectAccounts db []
  , activatePro db "signup" `shouldReturn` Right ()
  , expectAccounts db ["web-signup"]
  , refresh "overdue" 73 `shouldReturn` Right (Just "expired")
  , refresh "active" 74 `shouldReturn` Right (Just "active")
  , expectAccounts db ["web-signup"]
  , refresh "overdue" 75 `shouldReturn` Right (Just "expired")
  , refresh "cancelled" 76 `shouldReturn` Right (Just "active")
  , expectAccounts db ["web-signup"]
  , expireServices db 120 `shouldReturn` Right ()
  , expectAccounts db []
  , query_ conn "SELECT count(*) FROM web_welcome_mail" `shouldReturn` [Only (1 :: Int)]
  ]
  where refresh state now = settleSubscription (billingProvider state 120) api db now "subscription"

checkExternal :: Revolut.Revolut -> Text.Text -> Database -> Connection -> FilePath -> Expectation
checkExternal api state db conn _ = sequence_
  [ paid db conn Standard 60 "session"
  , subscriptionsToCheck db `shouldReturn` Right ["subscription"]
  , refresh 80 `shouldReturn` Right (Just "active")
  , refresh 82 `shouldReturn` Right (Just "active")
  , expectAccounts db ["web-signup"]
  , expireServices db 120 `shouldReturn` Right ()
  , expectAccounts db []
  , query_ conn "SELECT count(*) FROM web_subscription_mail" `shouldReturn` [Only (1 :: Int)]
  ]
  where refresh now = settleSubscription (billingProvider state 120) api db now "subscription"

checkLatePayment :: Revolut.Revolut -> Database -> Connection -> FilePath -> Expectation
checkLatePayment api db _ _ = sequence_
  [ signUp db Standard 60 "session"
  , verifySignup db "session" 61 "awaiting_payment"
  , saveSubscription db "signup" "subscription" "order" 65 `shouldReturn` Right ()
  , reconcile "cancelled" `shouldReturn` Right (Just "awaiting_payment")
  , expectAccounts db []
  , reconcile "completed" `shouldReturn` Right (Just "active")
  , expectAccounts db ["web-signup"]
  , expireServices db 120 `shouldReturn` Right ()
  , expectAccounts db []
  ]
  where
    reconcile state = settleSubscription (cycleProvider state "cancelled" 120) api db 80 "subscription"

checkCheckout :: Database -> Connection -> Revolut.Revolut -> Expectation
checkCheckout db conn api = sequence_
  [ reserveCode db limits "text" "browser" mobile initial (Just (registration Standard)) `shouldReturn` Right ()
  , verifyCode db limits initial "session" >>= expectResult (const run) ]
  where
    checkoutWith send = fmap Revolut.checkoutStep <$> startCheckout send api db 110 (WebSession mobile 60 (pkceChallenge "session"))
    run = sequence_
      [ verifySignup db "session" 61 "awaiting_payment"
      , checkoutWith (provider creating) `shouldReturn` Left (failure "revolut_response_invalid")
      , query_ conn "SELECT count(*) FROM web_subscriptions" `shouldReturn` [Only (0 :: Int)]
      , saveSubscription db "signup" "sub" "order" 70 `shouldReturn` Right ()
      , checkoutWith (provider resuming) `shouldReturn` Right "pay" ]
    provider routes req = case lookup (Text.takeWhileEnd (/= '/') (requestUrl req)) routes of
      Just body -> pure (Right (Response 200 [] body))
      Nothing -> pure (Left (failure "unexpected_revolut_request"))
    creating = [("customers", "{\"id\":\"customer\"}"), ("subscriptions", subscription)]
    subscription = "{\"id\":\"sub\",\"state\":\"pending\",\"plan_id\":\"plan\",\"plan_variation_id\":\"variation\"}"
    resuming = [("sub", subscription), ("order", "{\"state\":\"pending\",\"token\":\"token\",\"amount\":125,\"currency\":\"GBP\"}")
      , ("plan", "{\"variations\":[{\"id\":\"variation\",\"phases\":[{\"amount\":125,\"currency\":\"GBP\",\"cycle_duration\":\"P1M\"}]}]}")]

checkProMail :: PortalConfig -> Expectation
checkProMail conf = check "pending_provisioning" True >> check "active" False
  where
    check status needsSetup = (subject, setupNeeded) `shouldBe` (True, needsSetup)
      where
        (template, _) = registrationTemplates (registration Pro) {registrationStatus = status} (portalEmails conf)
        draft = renderEmail "" template [("plan", "Pro"), ("name", "Alice")] "test@example.com"
        subject = "Bärbel Pro" `Text.isInfixOf` draftSubject draft
        setupNeeded = "needs setting up" `Text.isInfixOf` draftBody draft

registration :: Plan -> Registration
registration plan = Registration "signup" "Test user" mobile plan (Just "signup@example.com") "awaiting_verification" Nothing Nothing

-- A portal that refuses to close accounts it did not set up, before any payment call.
closingPortal :: Settings -> Database -> FilePath -> Wai.Application
closingPortal settings db files = application (testPortal (parsed settings) db files closingSite (\_ _ -> pure ()) noEmail)

-- Placeholders stand in for the installation's secrets; a test's own values take precedence.
parsed :: Settings -> PortalConfig
parsed config = required (parsePortal config {settingsValues = Map.union (settingsValues config) secrets})
  where
    secrets = Map.fromList
      [ ("AWS_ACCESS_KEY_ID", "test-access"), ("AWS_SECRET_ACCESS_KEY", "test-secret"), ("AWS_REGION", "eu-west-2")
      , ("BAERBEL_MAIL_FROM", "portal@example.com"), ("REVOLUT_SECRET_KEY", "sk_test"), ("REVOLUT_WEBHOOK_SECRET", "wsk_test")
      , ("PHONE_ASSISTANT_SMS_USERNAME", "+447700900000"), ("PHONE_ASSISTANT_SMS_PASSWORD", "test-password") ]

closingSite :: Text.Text
closingSite = "http://127.0.0.1:8080"

closing :: Text.Text -> RequestHeaders
closing token = [("Origin", Text.encodeUtf8 closingSite), ("Cookie", "baerbel-session=" <> Text.encodeUtf8 token)]

-- The signup verifies its email: a resend waits, a wrong code counts, the right one moves it on.
verifySignup :: Database -> Text.Text -> Int -> Text.Text -> Expectation
verifySignup db token now next = withSession db now token check
  where
    check session =
      let digest = codeDigest (sessionKey session) "654321"
      in sequence_
        [ reserveSignupEmailCode db limits session now "signup@example.com" digest `shouldReturn` Right "signup@example.com"
        , reserveSignupEmailCode db limits session (now + 1) "signup@example.com" digest `shouldReturn` Left (failure "verification_rate_limited")
        , verifySignupEmailCode db limits session (now + 2) "000000" `shouldReturn` Left (failure "verification_invalid")
        , verifySignupEmailCode db limits session (now + 3) "654321" `shouldReturn` Right next
        ]

signUp :: Database -> Plan -> Int -> Text.Text -> Expectation
signUp db plan now token = sequence_
  [ reserveCode db limits "text" "requester" mobile fresh (Just (registration plan)) `shouldReturn` Right ()
  , verifyCode db limits fresh token >>= expectResult (const (pure ()))
  ]
  where fresh = initial {attemptTime = now}

-- Revolut confirmed the first payment on the signup's subscription; tests about other things skip the email step.
paid :: Database -> Connection -> Plan -> Int -> Text.Text -> Expectation
paid db conn plan now token = sequence_
  [ signUp db plan now token
  , void (execute_ conn "UPDATE web_registrations SET status='awaiting_payment' WHERE id='signup' AND status='awaiting_email'")
  , saveSubscription db "signup" "subscription" "order" 60 `shouldReturn` Right ()
  , confirmSubscription db "subscription" (Billing "active" Nothing) 61 >>= expectResult (const (pure ()))
  ]

initial :: CodeAttempt
initial = attempt "browser" "123456"

attempt :: Text.Text -> Text.Text -> CodeAttempt
attempt browser code = CodeAttempt "signup" "registration" browser (codeDigest browser code) 60
