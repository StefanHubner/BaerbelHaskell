{-# LANGUAGE LambdaCase #-}
module CoreSpec (spec) where

import Baerbel.Core.Accounts hiding (accountConfig, noteTaker)
import Baerbel.Core.Pin (encodePinHash, parsePinHash, verifyPin)
import Baerbel.Runtime.Accounts (installedAccounts)
import Baerbel.Runtime.Application (checkAccounts)
import Baerbel.Runtime.Config
import Baerbel.Core.Config (Installation(..), releaseInstallation)
import Baerbel.Core.Error (Failure, failure)
import Baerbel.Core.OAuth (Credentials(..))
import Baerbel.Core.Profile (ProfileState(..), emptyProfile)
import Baerbel.Core.Store (StoreRules(..))
import Baerbel.Runtime.Ledger (accountLedger, durable)
import Baerbel.Runtime.Profile (ProfileStore(..))
import Baerbel.Runtime.Store.Database (AccountStore(..))
import Baerbel.Runtime.Store.Usage (apiReport, usageReport, recordUsage)
import Baerbel.Runtime.Usage (meterReport)
import Baerbel.Core.Logging (projectEvent)
import Baerbel.Core.Usage (ApiRow(..), Usage(..), UsageRow(..), destinationClass)
import Baerbel.Core.Routing (Permission(..), RouteSettings(..), selectRoute)
import Baerbel.Runtime.Store.Accounts (accountMemory, enableEnterprise, googleCredentials, outboundOwnerName, saveGoogleCredentials, readAccounts, updatePin)
import Baerbel.Runtime.Store.Mail (mailPrefix, taskContact)
import Baerbel.Runtime.SMS (accountSMS, SMSCredentials(..), SMSRules, Delivery(Sent, Skipped), Kind(Outcome), Receipt(..))
import Baerbel.Core.HTTP (Response(..))
import Control.Monad (forM_, void)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Database.PostgreSQL.Simple (Connection, Only(..), execute_, query_)
import TestDatabase (withTestDatabase)
import Baerbel.Core.JSON (camelOptions, decodeBytes)
import Baerbel.Core.Ledger (fingerprint)
import Data.Aeson (FromJSON (..), Value(..), genericParseJSON, object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import Test.Hspec
import TestSupport (withRule, withSection, withLocalSettings, withGlobal, examplesFrom)

data FingerprintCase = FingerprintCase
  { caseName :: Text, caseArguments :: Value, caseFingerprint :: Text }
  deriving (Show, Generic)
instance FromJSON FingerprintCase where
  parseJSON = genericParseJSON (camelOptions 4)

spec :: Spec
spec = sequence_
  [ describe "typed boundary" $ sequence_
      [ it "returns malformed JSON as an error value" $
          (decodeBytes "invalid" "{" :: Either Failure Text) `shouldBe` Left (failure "invalid")
      , it "loads the preserved global tool catalogue" $
          withLocalSettings $ \settings -> Map.size (globalTools (settingsGlobal settings)) `shouldBe` 18
      , it "checks the shipped configuration for installed accounts" $ withUserFixture $ \standard pro connection ->
          query_ connection "SELECT current_database()" >>= \case
            [Only name] ->
              let installation = Installation offline ("dbname=" <> name)
                  offline = Map.fromList
                    [ ("OPENAI_API_KEY", "offline-check-not-a-real-key"), ("PHONE_ASSISTANT_AMI_USERNAME", "baerbel")
                    , ("PHONE_ASSISTANT_AMI_PASSWORD", "offline-check-password"), ("PHONE_ASSISTANT_SMS_USERNAME", "+447700900000")
                    , ("PHONE_ASSISTANT_SMS_PASSWORD", "offline-check-password") ]
                  pin = "pbkdf2_sha256:600000:" <> Text.replicate 32 "0" <> ":" <> Text.replicate 64 "0"
              in sequence_
                [ updatePin standard pin `shouldReturn` Right ()
                , updatePin pro pin `shouldReturn` Right ()
                , withGlobal $ \global ->
                    let check (shared, database, accounts) = checkAccounts shared database accounts
                    in installedAccounts "config/global.yaml" global installation check `shouldReturn` Right ()
                ]
            _ -> expectationFailure "current_database did not return one name"
      , it "keeps installed values except the keys the release defaults now set" $
          let release = Global (Map.singleton "MODEL" "new") Map.empty Map.empty Nothing
              installed = Global Map.empty Map.empty Map.empty (Just (Installation (Map.fromList [("MODEL", "old"), ("KEY", "secret")]) "users.db"))
              merged = releaseInstallation release installed
          in sequence_
            [ fmap installationEnvironment merged `shouldBe` Right (Map.singleton "KEY" "secret")
            , fmap installationDatabase merged `shouldBe` Right "users.db"
            , fmap installationDatabase (releaseInstallation release release) `shouldBe` Left (failure "installation_required")
            ]
      ]
  , describe "account separation" $ sequence_
      [ it "stops calls, email and SMS at expiry, keeping accounts for recovery" $ withRule "sms" "transport" (withUserFixture . checkExpiry)
      , it "selects a phone account with private state and central model policy" $
          let selected = accountSettings accountGlobal Map.empty accountConfig
              result = fmap (fmap accountValues . (`accountForPhone` "+447700900123")) selected
          in result `shouldBe` Right (Just ("pilot", "false", "shared-model", "Hello Pilot"))
      , it "rejects malformed stored PIN hashes and retains usable hashes when configured" $
          let load value = accountSettings accountGlobal Map.empty (Map.singleton "pilot" account)
                where account = pilot {accountEnvironment = Map.insert "PHONE_ASSISTANT_PRIVATE_PIN_HASH" value (accountEnvironment pilot)}
              check value = fmap (fmap (`verifyPin` "7391") . loadedHash) (load value)
              loadedHash accounts = Map.lookup "pilot" accounts >>= pinHash . subscriberConfig
              encoded = encodePinHash "0123456789abcdef" "7391"
          in (check "" `shouldBe` Right Nothing) *> (check "broken" `shouldBe` Left (failure "invalid_private_pin_hash"))
             *> (check encoded `shouldBe` Right (Just True))
      , it "keeps Google grants, memory and receipt IDs bound to their user" $ withUserFixture $ \standard pro _ ->
          let credential = Credentials "client" "secret" "refresh" (Set.singleton "scope") Nothing "authorized_user"
              rules = StoreRules 4096
              current = ProfileState 1 (Map.singleton "home" "Bristol") (Just "2026-11-25T20:00:00Z")
              other = accountMemory rules standard
              owner = accountMemory rules pro
          in sequence_
            [ saveGoogleCredentials pro "gmail" credential `shouldReturn` Right ()
            , fmap (fmap (fmap refreshToken)) (googleCredentials standard "gmail") `shouldReturn` Right Nothing
            , fmap (fmap (fmap refreshToken)) (googleCredentials pro "gmail") `shouldReturn` Right Nothing
            , enableEnterprise (accountDatabase pro) (accountStoreId pro) `shouldReturn` Right ()
            , fmap (fmap (fmap refreshToken)) (googleCredentials pro "gmail") `shouldReturn` Right (Just "refresh")
            , profileUpdate owner (const (Right (Just current, Null))) `shouldReturn` Right Null
            , profileRead owner `shouldReturn` Right current
            , profileRead other `shouldReturn` Right emptyProfile
            , receipt pro "gmail" "owner" `shouldReturn` Right (String "owner")
            , receipt pro "gmail" "duplicate" `shouldReturn` Right (String "owner")
            , receipt pro "calendar" "calendar" `shouldReturn` Right (String "calendar")
            , receipt standard "gmail" "standard" `shouldReturn` Right (String "standard")
            , fmap (fmap Map.size) (readAccounts (accountDatabase pro)) `shouldReturn` Right 2
            ]
      , it "counts usage per account, day and kind without mixing accounts" $ withSection "account_log" $ \says -> withUserFixture $ \standard pro _ ->
          let logged = []
              closed = ["final_usage" .= object ["seconds" .= (82 :: Int)], "finalized" .= True]
              connected = ["destination" .= ("abroad" :: Text), "seconds" .= (300 :: Int)]
              quiet _ _ = pure ()
              measured row = (rowAccount row, rowKind row, rowCount row, rowSeconds row)
              owner = accountStoreId pro
              backend = object ["type" .= ("response.event" :: Text), "delegation_id" .= ("d1" :: Text), "event" .= object
                ["type" .= ("response.completed" :: Text), "response" .= object ["usage" .= object ["input_tokens" .= (1200 :: Int), "output_tokens" .= (80 :: Int)]]]]
              route = selectRoute Right (RouteSettings "44" True False True) Owner
              blocked = selectRoute Right (RouteSettings "44" True False False) Owner
              -- Abroad means a different country from the account’s own number.
              german = selectRoute Right (RouteSettings "49" True False False) Owner
          in sequence_
            [ meterReport says pro "owner" quiet "live_session_closed" closed
            , meterReport says pro "owner" quiet "live_session_closed" closed
            , meterReport says pro "owner" quiet "connected_call_finished" connected
            , meterReport says pro "owner" quiet "live_transcript" logged
            , recordUsage pro (Usage "owner" (Just "call-1") 250) `shouldReturn` Right ()
            , recordUsage pro (Usage "owner" (Just "call-2") 150) `shouldReturn` Right ()
            , recordUsage standard (Usage "task" Nothing 60) `shouldReturn` Right ()
            , fmap (map measured) <$> usageReport (accountDatabase pro) `shouldReturn` Right
                [(accountStoreId standard, "task", 1, 60), (owner, "assistant", 2, 164), (owner, "connected_abroad", 1, 300), (owner, "owner", 2, 400)]
            , forM_ (projectEvent True backend) (\(name, fields) -> meterReport says pro "owner" quiet name (("call_id" .= ("call-1" :: Text)) : fields))
            , meterReport says pro "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text), "tool" .= ("maps_find_place" :: Text), "status" .= ("ok" :: Text)]
            , meterReport says pro "owner" quiet "api_usage" ["service" .= ("google_maps" :: Text)]
            , meterReport says pro "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text), "tool" .= ("contacts_search" :: Text), "status" .= ("ok" :: Text)]
            , meterReport says pro "owner" quiet "live_web_search" ["call_id" .= ("call-1" :: Text), "status" .= ("completed" :: Text)]
            , meterReport says pro "task" quiet "api_usage" ["service" .= ("openai_task" :: Text), "input_tokens" .= (500 :: Int), "output_tokens" .= (40 :: Int)]
            , fmap (fmap (map (\row -> (apiRowService row, apiRowRequests row, apiRowInputTokens row, apiRowOutputTokens row)))) (apiReport (accountDatabase pro))
                `shouldReturn` Right [("google_maps", 1, 0, 0), ("openai_backend", 1, 1200, 80), ("openai_task", 1, 500, 40), ("openai_web_search", 1, 0, 0)]
            , fmap destinationClass (route "+447700900123") `shouldBe` Right "domestic"
            , fmap destinationClass (route "+4313750466") `shouldBe` Right "domestic"
            , fmap destinationClass (route "+33123456789") `shouldBe` Right "abroad"
            , fmap destinationClass (blocked "+4313750466") `shouldBe` Right "domestic"
            , blocked "+33123456789" `shouldBe` Left (failure "calls_abroad_not_in_plan")
            , fmap destinationClass (german "+493012345678") `shouldBe` Right "domestic"
            , german "+447400123456" `shouldBe` Left (failure "calls_abroad_not_in_plan")
            ]
      , it "rejects model and carrier settings in the wrong scope" $
          let shared = Map.singleton "AA_SIP_HOST" "pbx"
          in sequence_
            [ fmap Map.size (accountSettings accountGlobal shared accountConfig) `shouldBe` Left (failure "unsupported_account_settings:shared:AA_SIP_HOST")
            , scopedResult Standard "OPENAI_CHAT_MODEL" `shouldBe` Left (failure "unsupported_account_settings:pilot:OPENAI_CHAT_MODEL")
            ]
      , it "rejects settings fixed by the account plan" $ sequence_
          [ scopedResult Standard "INCOMING_SMS_ENABLED" `shouldBe` Left (failure "unsupported_account_settings:pilot:INCOMING_SMS_ENABLED")
          , scopedResult Pro "PHONE_ASSISTANT_DIRECT_CALLS" `shouldBe` Left (failure "unsupported_account_settings:pilot:PHONE_ASSISTANT_DIRECT_CALLS")
          , scopedResult Standard "PHONE_ASSISTANT_DIRECT_CALLS" `shouldBe` Right 1
          ]
      , it "applies each plan's configured switches over the account's own" $
          withGlobal $ \global ->
            let configured account = lookupPilot <$> accountSettings global Map.empty (Map.singleton "pilot" account)
                lookupPilot = fmap subscriberSettings . Map.lookup "pilot"
                key name = maybe "" (`setting` name)
                switches plan = flags <$> configured pilot {accountPlan = plan}
                flags settings = (key "PHONE_ASSISTANT_TASK_CALLS" settings, key "INCOMING_SCREENING_ENABLED" settings, key "PHONE_ASSISTANT_DIRECT_CALLS" settings)
                noteTaker enterprise = key "PHONE_ASSISTANT_NOTE_TAKER" <$> configured pilot {accountPlan = Pro, accountEnterprise = enterprise}
            in sequence_
              [ switches Standard `shouldBe` Right ("none", "false", "false")
              , switches Pro `shouldBe` Right ("signup", "true", "true")
              , noteTaker False `shouldBe` Right "false"
              , noteTaker True `shouldBe` Right "true"
              , planFeatures accountGlobal {globalRules = Map.empty} Pro `shouldBe` Left (failure "plan_features_unavailable")
              ]
      , it "rejects individual accounts in the global deployment section" $
          let bad = "{\"defaults\":{},\"rules\":{},\"tools\":{},\"installation\":{\"environment\":{},\"accounts\":{},\"database\":\"/private/users.sqlite3\"}}"
              decoded = decodeBytes "bad" bad :: Either Failure Global
          in void decoded `shouldBe` Left (failure "bad")
      , it "rejects shared caller identities across accounts" $
          let duplicated = Map.fromList [("pilot", pilot), ("other", pilot)]
          in fmap Map.size (accountSettings accountGlobal Map.empty duplicated) `shouldBe` Left (failure "invalid_accounts")
      , it "verifies the generated PIN hash with the existing verifier" $
          let encoded = encodePinHash "0123456789abcdef" "7391"
          in sequence_
            [ fmap (`verifyPin` "7391") (parsePinHash encoded) `shouldBe` Right True
            , fmap (`verifyPin` "1234") (parsePinHash encoded) `shouldBe` Right False
            ]
      ]
  , describe "durable compatibility" $
      it "matches Python's persisted request fingerprints" $
        examplesFrom "test/fixtures/ledger.json" verify
  ]
  where
  verify item = fingerprint (caseName item) (caseArguments item) `shouldBe` caseFingerprint item

accountGlobal :: Global
accountGlobal = Global defaults (Map.fromList [("plans", plans), ("phone_numbers", phones)]) Map.empty Nothing
  where
    -- The calling codes are all an account needs from the phone data.
    phones = Map.singleton "metadata" (object ["countries" .= object ["44" .= ([] :: [Value])]])
    -- The account's own switches are off unless set, as in global.yaml.
    switches = ["PHONE_ASSISTANT_WINDGURU", "PHONE_ASSISTANT_OWNER_NOTES", "PHONE_ASSISTANT_NOTE_TAKER"
      , "INCOMING_SCREENING_ENABLED", "INCOMING_MESSAGES_ENABLED", "INCOMING_SMS_ENABLED", "PHONE_ASSISTANT_DIRECT_CALLS"
      , "TELEMATICA_OUTBOUND_ENABLED", "HOME_PHONE_ENABLED", "PHONE_ASSISTANT_CALLS_ABROAD"]
    defaults = Map.fromList (("OPENAI_CHAT_MODEL", "shared-model") : ("PHONE_ASSISTANT_TASK_CALLS", "none") : [(key, "false") | key <- switches])
    plans = Map.fromList [("Standard", object ["INCOMING_SMS_ENABLED" .= ("false" :: Text), "INCOMING_SCREENING_ENABLED" .= False]), ("Pro", object ["PHONE_ASSISTANT_DIRECT_CALLS" .= True])]

accountConfig :: Map.Map Text Account
accountConfig = Map.singleton "pilot" pilot

pilot :: Account
pilot = Account Standard "Pilot" "+447700900123" values False "+441170000100"
  where
    values = Map.fromList
      [("PHONE_ASSISTANT_PRIVATE_PIN_HASH", pin), ("PHONE_ASSISTANT_GREETING", "Hello Pilot")]
    pin = "pbkdf2_sha256:600000:00000000000000000000000000000000:0000000000000000000000000000000000000000000000000000000000000000"

checkExpiry :: SMSRules -> AccountStore -> AccountStore -> Connection -> Expectation
checkExpiry rules _ pro connection = sequence_
  [ void (execute_ connection "INSERT INTO web_email_accounts (user_id, prefix) VALUES ('pro','owner')")
  , void (execute_ connection "INSERT INTO web_registrations (id,name,phone,plan,status,user_id,browser,created_at,verified_at) \
      \SELECT id, name, phone, user_type, 'expired', id, 'browser', 0, 1 FROM users")
  , fmap (>>= fmap Map.size . accountSettings accountGlobal Map.empty) accounts `shouldReturn` Right 0
  , outboundOwnerName pro `shouldReturn` Left (failure "outbound_identity_unavailable")
  , mailPrefix pro `shouldReturn` Left (failure "mail_address_unavailable")
  , taskContact pro `shouldReturn` Left (failure "task_owner_unavailable")
  , notify "missed" `shouldReturn` Receipt Skipped Nothing Nothing
  , void (execute_ connection "UPDATE web_registrations SET status='active' WHERE user_id='pro'")
  , fmap (fmap Map.keys) accounts `shouldReturn` Right ["pro"]
  , outboundOwnerName pro `shouldReturn` Right "Owner"
  , mailPrefix pro `shouldReturn` Right "owner"
  , notify "new" `shouldReturn` Receipt Sent Nothing Nothing
  ]
  where
    accounts = readAccounts (accountDatabase pro)
    notify ident = accountSMS rules credentials accept pro ident "Missed call" Outcome
    credentials = SMSCredentials "test" "test" "+447700900124"
    accept _ = pure (Right (Response 200 [] "OK: test"))

withUserFixture :: (AccountStore -> AccountStore -> Connection -> IO ()) -> IO ()
withUserFixture action = withTestDatabase $ \database connection -> sequence_
  [ void (execute_ connection "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('pilot','Standard','Pilot','+447700900123','hash')")
  , void (execute_ connection "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('pro','Pro','Owner','+447700900124','hash')")
  , -- Every account has its own number: the shared line, or the Pro number.
    void (execute_ connection "INSERT INTO sip_accounts VALUES ('+441170000100','shared','secret'),('+441170000200','pro','secret')")
  , void (execute_ connection "INSERT INTO shared_sip_accounts VALUES ('Standard','+441170000100')")
  , void (execute_ connection "INSERT INTO pro_sip_accounts VALUES ('pro','+441170000200')")
  , action (AccountStore database "pilot") (AccountStore database "pro") connection
  ]

receipt :: AccountStore -> Text -> Text -> IO (Either Failure Value)
receipt store service text = durable (accountLedger store service) "same-id" "send" Null (pure (Right (String text)))

scopedResult :: Plan -> Text -> Either Failure Int
scopedResult plan key = fmap Map.size (accountSettings accountGlobal Map.empty config)
  where
    values = Map.insert key "true" (accountEnvironment pilot)
    sub = pilot {accountPlan = plan, accountEnvironment = values}
    config = Map.singleton "pilot" sub

accountValues :: (Text, Subscriber) -> (Text, Text, Text, Text)
accountValues (ident, sub) = (ident, value "INCOMING_SCREENING_ENABLED", value "OPENAI_CHAT_MODEL", value "PHONE_ASSISTANT_GREETING")
  where value = setting (subscriberSettings sub)
