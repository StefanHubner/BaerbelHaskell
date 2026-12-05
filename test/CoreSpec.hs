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
import Baerbel.Runtime.Ledger (durable, withAccountLedger)
import Baerbel.Runtime.Profile (ProfileStore(..))
import Baerbel.Runtime.Storage (AccountStore(..))
import Baerbel.Runtime.Usage (apiReport, meterReport, monthlyUsage, recordUsage)
import Baerbel.Core.Logging (projectEvent)
import Baerbel.Core.Usage (ApiRow(..), Usage(..), UsageTotal(..), destinationClass)
import Baerbel.Core.Routing (Permission(..), RouteSettings(..), selectRoute)
import Baerbel.Runtime.UserDatabase (accountMemory, enableEnterprise, googleCredentials, initializeAccounts, saveGoogleCredentials, readAccounts)
import Control.Monad (forM_, void)
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Database.SQLite.Simple (Query(..), execute_, withConnection)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import Baerbel.Core.JSON (camelOptions, decodeBytes)
import Baerbel.Core.Ledger (fingerprint)
import Data.Aeson (FromJSON (..), Value(..), eitherDecodeFileStrict', genericParseJSON, object, (.=))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import GHC.Generics (Generic)
import Test.Hspec

data FingerprintCase = FingerprintCase
  { caseName :: Text, caseArguments :: Value, caseFingerprint :: Text }
  deriving (Show, Generic)
instance FromJSON FingerprintCase where
  parseJSON = genericParseJSON (camelOptions 4)

spec :: Spec
spec = do
  describe "typed boundary" $ do
    it "returns malformed JSON as an error value" $
      (decodeBytes "invalid" "{" :: Either Failure Text) `shouldBe` Left (failure "invalid")
    it "loads the preserved global tool catalogue" $ do
      result <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
      fmap (Map.size . globalTools . settingsGlobal) result `shouldBe` Right 18
    it "checks the shipped configuration for installed accounts" $ withUserFixture $ \standard _ -> do
      let database = accountStorePath standard
          installation = Installation offline database
          offline = Map.fromList
            [ ("OPENAI_API_KEY", "offline-check-not-a-real-key"), ("PHONE_ASSISTANT_AMI_USERNAME", "baerbel")
            , ("PHONE_ASSISTANT_AMI_PASSWORD", "offline-check-password"), ("PHONE_ASSISTANT_SMS_USERNAME", "+447700900000")
            , ("PHONE_ASSISTANT_SMS_PASSWORD", "offline-check-password") ]
          pin = "pbkdf2_sha256:600000:" <> replicate 32 '0' <> ":" <> replicate 64 '0'
      withConnection database (\connection -> execute_ connection (Query (Text.pack ("UPDATE users SET pin_hash='" <> pin <> "'"))))
      global <- loadGlobal "config/global.yaml"
      installed <- either (pure . Left) (\loaded -> installedAccounts "config/global.yaml" loaded installation) global
      checked <- either (pure . Left) (\(shared, _, accounts) -> checkAccounts shared database accounts) installed
      checked `shouldBe` Right ()
    it "keeps installed values except the keys the release defaults now set" $ do
      let release = Global (Map.singleton "MODEL" "new") Map.empty Map.empty Nothing
          installed = Global Map.empty Map.empty Map.empty (Just (Installation (Map.fromList [("MODEL", "old"), ("KEY", "secret")]) "users.db"))
          merged = releaseInstallation release installed
      fmap installationEnvironment merged `shouldBe` Right (Map.singleton "KEY" "secret")
      fmap installationDatabase merged `shouldBe` Right "users.db"
      fmap installationDatabase (releaseInstallation release release) `shouldBe` Left (failure "installation_required")
  describe "account separation" $ do
    it "selects a phone account with private state and central model policy" $ do
      let selected = accountSettings accountGlobal Map.empty accountConfig
          result = fmap (fmap accountValues . (`accountForPhone` "+447700900123")) selected
      result `shouldBe` Right (Just ("pilot", "false", "shared-model", "Hello Pilot"))
    it "keeps Google grants, memory and receipt IDs bound to their user" $ withUserFixture $ \standard pro -> do
      let credential = Credentials "client" "secret" "refresh" (Set.singleton "scope") Nothing "authorized_user"
          rules = StoreRules 4096 100000 1000
          current = ProfileState 1 (Map.singleton "home" "Bristol") (Just "2026-11-25T20:00:00Z")
          other = accountMemory rules standard
          owner = accountMemory rules pro
      saveGoogleCredentials pro "gmail" credential `shouldReturn` Right ()
      fmap (fmap (fmap refreshToken)) (googleCredentials standard "gmail") `shouldReturn` Right Nothing
      fmap (fmap (fmap refreshToken)) (googleCredentials pro "gmail") `shouldReturn` Right Nothing
      enableEnterprise (accountStorePath pro) (accountStoreId pro) `shouldReturn` Right ()
      fmap (fmap (fmap refreshToken)) (googleCredentials pro "gmail") `shouldReturn` Right (Just "refresh")
      profileUpdate owner (const (Right (current, Null))) `shouldReturn` Right Null
      profileRead owner `shouldReturn` Right current
      profileRead other `shouldReturn` Right emptyProfile
      receipt pro "gmail" "owner" `shouldReturn` Right (String "owner")
      receipt pro "gmail" "duplicate" `shouldReturn` Right (String "owner")
      receipt pro "calendar" "calendar" `shouldReturn` Right (String "calendar")
      receipt standard "gmail" "standard" `shouldReturn` Right (String "standard")
      fmap (fmap Map.size) (readAccounts (accountStorePath pro)) `shouldReturn` Right 2
    it "counts usage per account, day and kind without mixing accounts" $ withUserFixture $ \standard pro -> do
      let logged = []
          closed = ["final_usage" .= object ["seconds" .= (82 :: Int)], "finalized" .= True]
          connected = ["destination" .= ("abroad" :: Text), "seconds" .= (300 :: Int)]
          quiet _ _ = pure ()
      meterReport pro "owner" quiet "live_session_closed" closed
      meterReport pro "owner" quiet "live_session_closed" closed
      meterReport pro "owner" quiet "connected_call_finished" connected
      meterReport pro "owner" quiet "live_transcript" logged
      recordUsage pro (Usage "owner" (Just "call-1") 250) `shouldReturn` Right ()
      recordUsage pro (Usage "owner" (Just "call-2") 150) `shouldReturn` Right ()
      recordUsage standard (Usage "task" Nothing 60) `shouldReturn` Right ()
      monthlyUsage pro `shouldReturn` Right [UsageTotal "assistant" 2 164, UsageTotal "connected_abroad" 1 300, UsageTotal "owner" 2 400]
      monthlyUsage standard `shouldReturn` Right [UsageTotal "task" 1 60]
      let backend = object ["type" .= ("response.event" :: Text), "delegation_id" .= ("d1" :: Text), "event" .= object
            ["type" .= ("response.completed" :: Text), "response" .= object ["usage" .= object ["input_tokens" .= (1200 :: Int), "output_tokens" .= (80 :: Int)]]]]
      forM_ (projectEvent True backend) (\(name, fields) -> meterReport pro "owner" quiet name (("call_id" .= ("call-1" :: Text)) : fields))
      meterReport pro "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text), "tool" .= ("maps_find_place" :: Text), "status" .= ("ok" :: Text)]
      meterReport pro "owner" quiet "live_tool" ["call_id" .= ("call-1" :: Text), "tool" .= ("contacts_search" :: Text), "status" .= ("ok" :: Text)]
      meterReport pro "owner" quiet "live_web_search" ["call_id" .= ("call-1" :: Text), "status" .= ("completed" :: Text)]
      meterReport pro "task" quiet "api_usage" ["service" .= ("openai_task" :: Text), "input_tokens" .= (500 :: Int), "output_tokens" .= (40 :: Int)]
      fmap (fmap (map (\row -> (apiRowService row, apiRowRequests row, apiRowInputTokens row, apiRowOutputTokens row)))) (apiReport (accountStorePath pro))
        `shouldReturn` Right [("google_maps", 1, 0, 0), ("openai_backend", 1, 1200, 80), ("openai_task", 1, 500, 40), ("openai_web_search", 1, 0, 0)]
      let route = selectRoute Right (RouteSettings "44" True True False True) Owner
          blocked = selectRoute Right (RouteSettings "44" True True False False) Owner
      fmap destinationClass (route "+447700900123") `shouldBe` Right "domestic"
      fmap destinationClass (route "+4313750466") `shouldBe` Right "domestic"
      fmap destinationClass (route "+33123456789") `shouldBe` Right "abroad"
      fmap destinationClass (blocked "+4313750466") `shouldBe` Right "domestic"
      blocked "+33123456789" `shouldBe` Left (failure "calls_abroad_not_in_plan")
      -- Abroad means another country than the account's own number's.
      let german = selectRoute Right (RouteSettings "49" True True False False) Owner
      fmap destinationClass (german "+493012345678") `shouldBe` Right "domestic"
      german "+447400123456" `shouldBe` Left (failure "calls_abroad_not_in_plan")
    it "rejects model and carrier settings in the wrong scope" $ do
      let shared = Map.singleton "AA_SIP_HOST" "pbx"
      fmap Map.size (accountSettings accountGlobal shared accountConfig) `shouldBe` Left (failure "unsupported_account_settings:shared:AA_SIP_HOST")
      scopedResult Standard "OPENAI_CHAT_MODEL" `shouldBe` Left (failure "unsupported_account_settings:pilot:OPENAI_CHAT_MODEL")
    it "rejects settings fixed by the account plan" $ do
      scopedResult Standard "INCOMING_SMS_ENABLED" `shouldBe` Left (failure "unsupported_account_settings:pilot:INCOMING_SMS_ENABLED")
      scopedResult Pro "PHONE_ASSISTANT_DIRECT_CALLS" `shouldBe` Left (failure "unsupported_account_settings:pilot:PHONE_ASSISTANT_DIRECT_CALLS")
      scopedResult Standard "PHONE_ASSISTANT_DIRECT_CALLS" `shouldBe` Right 1
    it "applies each plan's configured switches over the account's own" $ do
      loaded <- loadGlobal "config/global.yaml"
      let switches global plan = do
            subscribers <- accountSettings global Map.empty (Map.singleton "pilot" pilot {accountPlan = plan})
            let values = maybe Map.empty (settingsValues . subscriberSettings) (Map.lookup "pilot" subscribers)
                key name = Map.findWithDefault "" name values
            Right (key "PHONE_ASSISTANT_TASK_CALLS", key "INCOMING_SCREENING_ENABLED", key "PHONE_ASSISTANT_DIRECT_CALLS")
      (loaded >>= (`switches` Standard)) `shouldBe` Right ("false", "false", "false")
      (loaded >>= (`switches` Pro)) `shouldBe` Right ("true", "true", "true")
      let noteTaker enterprise = do
            global <- loaded
            subscribers <- accountSettings global Map.empty (Map.singleton "pilot" pilot {accountPlan = Pro, accountEnterprise = enterprise})
            Right (maybe "" ((`setting` "PHONE_ASSISTANT_NOTE_TAKER") . subscriberSettings) (Map.lookup "pilot" subscribers))
      noteTaker False `shouldBe` Right "false"
      noteTaker True `shouldBe` Right "true"
      planFeatures accountGlobal {globalRules = Map.empty} Pro `shouldBe` Left (failure "plan_features_unavailable")
    it "rejects individual accounts in the global deployment section" $ do
      let bad = "{\"defaults\":{},\"rules\":{},\"tools\":{},\"installation\":{\"environment\":{},\"accounts\":{},\"database\":\"/private/users.sqlite3\"}}"
          decoded = decodeBytes "bad" bad :: Either Failure Global
      void decoded `shouldBe` Left (failure "bad")
    it "rejects shared caller identities across accounts" $ do
      let duplicated = Map.fromList [("pilot", pilot), ("other", pilot)]
      fmap Map.size (accountSettings accountGlobal Map.empty duplicated) `shouldBe` Left (failure "invalid_accounts")
    it "verifies the generated PIN hash with the existing verifier" $ do
      let encoded = encodePinHash "0123456789abcdef" "7391"
      fmap (`verifyPin` "7391") (parsePinHash encoded) `shouldBe` Right True
      fmap (`verifyPin` "1234") (parsePinHash encoded) `shouldBe` Right False
  describe "durable compatibility" $ do
    it "matches Python's persisted request fingerprints" $ do
      loaded <- eitherDecodeFileStrict' "test/fixtures/ledger.json" :: IO (Either String [FingerprintCase])
      case loaded of
        Left reason -> expectationFailure reason
        Right cases -> mapM_ verify cases
  where
  verify item = fingerprint (caseName item) (caseArguments item) `shouldBe` caseFingerprint item

accountGlobal :: Global
accountGlobal = Global defaults (Map.fromList [("plans", plans), ("phone_numbers", phones)]) Map.empty Nothing
  where
    -- The calling codes are all an account needs from the phone data.
    phones = Map.singleton "metadata" (object ["countries" .= object ["44" .= ([] :: [Value])]])
    -- The account's own switches are off unless set, as in global.yaml.
    switches = ["PHONE_ASSISTANT_WINDGURU", "PHONE_ASSISTANT_OWNER_NOTES", "PHONE_ASSISTANT_NOTE_TAKER", "PHONE_ASSISTANT_TASK_CALLS"
      , "INCOMING_SCREENING_ENABLED", "INCOMING_MESSAGES_ENABLED", "INCOMING_SMS_ENABLED", "PHONE_ASSISTANT_DIRECT_CALLS"
      , "TELEMATICA_OUTBOUND_ENABLED", "HOME_PHONE_ENABLED", "PHONE_ASSISTANT_CALLS_ABROAD"]
    defaults = Map.fromList (("OPENAI_CHAT_MODEL", "shared-model") : [(key, "false") | key <- switches])
    plans = Map.fromList [("Standard", object ["INCOMING_SMS_ENABLED" .= ("false" :: Text), "INCOMING_SCREENING_ENABLED" .= False]), ("Pro", object ["PHONE_ASSISTANT_DIRECT_CALLS" .= True])]

accountConfig :: Map.Map Text Account
accountConfig = Map.singleton "pilot" pilot

pilot :: Account
pilot = Account Standard "Pilot" "+447700900123" values False "+441170000100"
  where
    values = Map.fromList
      [("PHONE_ASSISTANT_PRIVATE_PIN_HASH", pin), ("PHONE_ASSISTANT_GREETING", "Hello Pilot")]
    pin = "pbkdf2_sha256:600000:00000000000000000000000000000000:0000000000000000000000000000000000000000000000000000000000000000"

withUserFixture :: (AccountStore -> AccountStore -> IO ()) -> IO ()
withUserFixture action = withSystemTempDirectory "baerbel-user-test" prepare
  where
    prepare directory = do
      let path = directory </> "users.sqlite3"
      schema <- Text.readFile "config/users.sql"
      withConnection path (\connection -> do
        let statements = filter (not . Text.null) (map Text.strip (Text.splitOn ";" schema))
        forM_ statements (execute_ connection . Query)
        execute_ connection "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('pilot','Standard','Pilot','+447700900123','hash')"
        execute_ connection "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES ('pro','Pro','Owner','+447700900124','hash')"
        -- Every account has its own number: the shared line, or the Pro number.
        execute_ connection "INSERT INTO sip_accounts VALUES ('+441170000100','shared','secret'),('+441170000200','pro','secret')"
        execute_ connection "INSERT INTO shared_sip_accounts VALUES ('Standard','+441170000100')"
        execute_ connection "INSERT INTO pro_sip_accounts VALUES ('pro','+441170000200')")
      setFileMode path 0o600
      initializeAccounts path `shouldReturn` Right ()
      action (AccountStore path "pilot") (AccountStore path "pro")

receipt :: AccountStore -> Text -> Text -> IO (Either Failure Value)
receipt store service text = withAccountLedger store service prepare
  where prepare ledger = durable ledger "same-id" "send" Null (pure (Right (String text)))

scopedResult :: Plan -> Text -> Either Failure Int
scopedResult plan key = fmap Map.size (accountSettings accountGlobal Map.empty config)
  where
    values = Map.insert key "true" (accountEnvironment pilot)
    sub = pilot {accountPlan = plan, accountEnvironment = values}
    config = Map.singleton "pilot" sub

accountValues :: (Text, Subscriber) -> (Text, Text, Text, Text)
accountValues (ident, sub) = (ident, value "INCOMING_SCREENING_ENABLED", value "OPENAI_CHAT_MODEL", value "PHONE_ASSISTANT_GREETING")
  where value = setting (subscriberSettings sub)
