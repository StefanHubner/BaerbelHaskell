{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module AuthSpec (spec) where

import Baerbel.Runtime.Authorize
import TestSupport (withSettings)
import Baerbel.Core.Services (google)
import qualified Baerbel.Core.Config as Config
import Baerbel.Core.Config (Global, User(..), resolveSettings, rule)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Runtime.Port.HTTP (Request(..), Response(..), Body(..), newClient, rawSend)
import Baerbel.Runtime.OAuth
import Baerbel.Runtime.Config (readGlobal)
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently, async, wait)
import Control.Concurrent.MVar (MVar, newMVar, readMVar, modifyMVar_, modifyMVar)
import Control.Monad (join, void)
import Data.Maybe (fromMaybe)
import Control.Exception (bracket)
import Data.Aeson (Value(..), object, (.=), eitherDecodeStrict', encode, toJSON)
import qualified Data.Aeson.Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime(..), fromGregorian)
import Network.HTTP.Types (status200, status400, parseQuery, renderQuery)
import System.Directory (getTemporaryDirectory, removeFile, createDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO (openTempFile, hClose)
import System.Posix.Files (setFileMode, getFileStatus, fileMode, accessModes)
import Data.Bits ((.&.))
import Test.Hspec

spec :: Spec
spec = sequence_
  [ describe "OAuth refresh boundary" refreshSpec
  , describe "Desktop OAuth consent boundary" authorizationSpec
  ]

withAuthRules :: (OAuthRules -> AuthorizationRules -> ScopeGroups -> Expectation) -> Expectation
withAuthRules check =
  readGlobal "config/global.yaml" >>= \case
    Left problem -> expectationFailure (show problem)
    Right global -> configure (global :: Global)
  where
    configure :: Global -> Expectation
    configure global = case rules global of
      Left problem -> expectationFailure (show problem)
      Right (refreshRules, authorizationRules, groups) -> check refreshRules authorizationRules groups
    rules :: Global -> Result (OAuthRules, AuthorizationRules, ScopeGroups)
    rules global = (,,) <$> rule settings "oauth" "refresh" <*> rule settings "oauth" "authorization" <*> groups
      where
        settings = resolveSettings global (User Map.empty)
        groups = Map.fromList <$> traverse scopes ["gmail", "calendar", "contacts"]
        scopes name = (,) name <$> rule settings "oauth" name

credentialDocument :: [Text] -> Value
credentialDocument scopes = object ["client_id" .= ("client" :: Text), "client_secret" .= ("secret" :: Text),
  "refresh_token" .= ("refresh" :: Text), "scopes" .= scopes]

field :: Data.Aeson.Key.Key -> Value -> Value -> Value
field key value (Object fields) = Object (KM.insert key value fields)
field _ _ value = value

invalidGoogleScopes :: Config.Settings -> [Text] -> Expectation
invalidGoogleScopes settings scopes = void (google settings {Config.settingsGlobal = updated}) `shouldBe` Left (failure "invalid_required_scopes_gmail")
  where
    global = Config.settingsGlobal settings
    updated = global {Config.globalRules = Map.adjust (Map.insert "gmail" (toJSON scopes)) "oauth" (Config.globalRules global)}

refreshSpec :: Spec
refreshSpec = sequence_
  [ it "rejects empty or disallowed installation scopes without loading any customer grant" $
      withSettings $ \settings -> mapM_ (invalidGoogleScopes settings) [[], ["other"]]
  , it "rejects a substituted credential endpoint, type, and oversized secret" $ withAuthRules $ \rules _ groups ->
      let required = Set.fromList (Map.findWithDefault [] "gmail" groups)
          allowed = Set.fromList (concat (Map.elems groups))
          original = credentialDocument (Set.toList required)
          changed = [field "token_uri" (String "https://other.invalid/token") original,
                     field "type" (String "service_account") original,
                     field "token_uri" Null original,
                     field "client_secret" (String (T.replicate 8193 "a")) original]
      in sequence_
        [ mapM_ (\document -> void (validateCredentials rules required allowed document) `shouldBe` Left (failure "invalid_credentials")) changed
        , void (validateCredentials rules required allowed original) `shouldBe` Right ()
        ]
  , it "preserves original expiry conversion and rejects bad tokens/scopes" $ withAuthRules $ \rules _ groups ->
      let required = Set.fromList (Map.findWithDefault [] "gmail" groups)
          allowed = Set.fromList (concat (Map.elems groups))
          token = object ["access_token" .= ("token" :: Text), "expires_in" .= ("3600" :: Text)]
      in sequence_
        [ validateTokenValue rules required allowed token `shouldBe` Right ("token", 3540)
        , validateTokenValue rules required allowed (field "expires_in" (Number 3600.9) token) `shouldBe` Right ("token", 3540)
        , validateTokenValue rules required allowed (field "expires_in" Null token) `shouldBe` Left (failure "invalid_token_expiry")
        , validateTokenValue rules required allowed (field "access_token" (String "bad token") token) `shouldBe` Left (failure "invalid_access_token")
        , validateTokenValue rules required allowed (field "scope" (String "other") token) `shouldBe` Left (failure "refresh_scopes_rejected")
        ]
  , it "serializes concurrent refresh and expires against the monotonic clock" $ withAuthRules $ \rules _ groups ->
      let required = Set.fromList (Map.findWithDefault [] "gmail" groups)
          allowed = Set.fromList (concat (Map.elems groups))
      in case validateCredentials rules required allowed (credentialDocument (Set.toList required)) of
        Left problem -> expectationFailure (show problem)
        Right credentials -> checkCache rules required allowed credentials
  ]

checkCache :: OAuthRules -> Set.Set Text -> Set.Set Text -> Credentials -> Expectation
checkCache rules required allowed credentials =
  ((,) <$> newMVar (0 :: Int) <*> newMVar (0 :: Double)) >>= \(calls, clock) ->
    let response = object ["access_token" .= ("token" :: Text), "expires_in" .= (3600 :: Int)]
        send _ = Right response <$ (modifyMVar_ calls (pure . (+ 1)) *> threadDelay 1000)
        check acquire =
          let at time expected = sequence_
                [ modifyMVar_ clock (const (pure time))
                , acquire `shouldReturn` Right "token"
                , readMVar calls `shouldReturn` expected
                ]
          in sequence_
            [ mapConcurrently (const acquire) [1..5 :: Int] `shouldReturn` replicate 5 (Right "token")
            , readMVar calls `shouldReturn` 1
            , at 3539 1
            , at 3540 2
            ]
    in tokenSourceWithClock send rules required allowed credentials (readMVar clock) >>= check

authorizationSpec :: Spec
authorizationSpec = sequence_
  [ it "uses SHA256 PKCE and rejects duplicate/invalid callback state" $ withAuthRules $ \_ rules _ ->
      let valid = [("state", Just "expected"), ("code", Just "code")]
          accepted = callbackResult rules "expected" "GET" "/" valid
      in sequence_
        [ pkceChallenge "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk" `shouldBe` "E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM"
        , callbackStatus accepted `shouldBe` status200
        , callbackDecision accepted `shouldBe` Just (Right "code")
        , callbackDecision (callbackResult rules "expected" "GET" "/" (("state", Just "expected"):valid)) `shouldBe` Nothing
        , callbackStatus (callbackResult rules "wrong" "GET" "/" valid) `shouldBe` status400
        , callbackDecision (callbackResult rules "expected" "GET" "/" [("state", Just "expected"),("error", Just "denied")]) `shouldBe` Just (Left (failure "authorization_declined"))
        ]
  , it "requires a selected integration and bounds external callback options" $ withAuthRules $ \_ rules groups ->
      let args = ["--client-secrets", "client.json", "--no-gmail"]
      in sequence_
        [ void (parseOptions rules (args ++ ["--port", "65536"])) `shouldBe` Left (failure "authorization_port_invalid")
        , case parseOptions rules args of
            Left problem -> expectationFailure (show problem)
            Right options -> selectedScopes groups options `shouldBe` Left (failure "authorization_select_integration")
        ]
  , it "completes loopback consent and writes private credentials using only mocked Google HTTP" $ withAuthRules $ \_ rules groups ->
      withClient rules (checkLoopback rules groups False)
  , it "retains existing credentials after declined loopback consent" $ withAuthRules $ \_ rules groups ->
      withClient rules (checkLoopback rules groups True)
  , it "builds an exchange request and validates selected scopes from the response" $ withAuthRules $ \_ rules groups ->
      let scopes = Map.findWithDefault [] "gmail" groups
      in withClient rules $ \client ->
        let response = object ["scope" .= T.unwords scopes, "token_type" .= ("Bearer" :: Text),
              "access_token" .= ("access" :: Text), "refresh_token" .= ("refresh" :: Text), "expires_in" .= (3600 :: Int)]
            now = UTCTime (fromGregorian 2026 1 1) 0
            wire value = Right (Response 200 [] (BL.toStrict (encode value)))
            result = exchangeCode rules client scopes now (wire response)
            request = codeRequest rules groups client scopes "code" "verifier" "http://127.0.0.1:8765/"
            mismatched = field "scope" (String (T.unwords scopes <> " extra")) response
        in sequence_
          [ fmap requestMethod request `shouldBe` Right "POST"
          , fmap (objectField "type") result `shouldBe` Right (String "authorized_user")
          , exchangeCode rules client scopes now (wire mismatched) `shouldBe` Left (failure "authorization_scopes_mismatch")
          ]
  ]

withClient :: AuthorizationRules -> (DesktopClient -> Expectation) -> Expectation
withClient rules check = case clientDocument rules document of
  Left problem -> expectationFailure (show problem)
  Right client -> check client
  where
    document :: Value
    document = object ["installed" .= object ["client_id" .= ("client" :: Text), "client_secret" .= ("secret" :: Text)]]

objectField :: Data.Aeson.Key.Key -> Value -> Value
objectField key (Object fields) = fromMaybe Null (KM.lookup key fields)
objectField _ _ = Null

checkLoopback :: AuthorizationRules -> ScopeGroups -> Bool -> DesktopClient -> Expectation
checkLoopback rules groups declined client = withPrivateDirectory $ \directory ->
  let path = directory </> "token.json"
      arguments = ["--client-secrets", "client.json", "--token-file", path, "--no-browser", "--port", "0", "--timeout", "2"]
  in sequence_
    [ BS.writeFile path "existing credentials"
    , case parseOptions rules arguments of
        Left problem -> expectationFailure (show problem)
        Right options -> runLoopback rules groups declined client path options
    ]

runLoopback :: AuthorizationRules -> ScopeGroups -> Bool -> DesktopClient -> FilePath -> AuthorizationOptions -> Expectation
runLoopback rules groups declined client path options =
  ((,,) <$> newMVar [] <*> newMVar (0 :: Int) <*> (rawSend <$> newClient)) >>= \(threads, calls, callback) ->
    let scopes = Map.findWithDefault [] "gmail" groups
        document = object ["scope" .= T.unwords scopes, "token_type" .= ("bearer" :: Text),
          "access_token" .= ("access" :: Text), "refresh_token" .= ("refresh" :: Text)]
        exchange _ = modifyMVar calls (\count -> pure (count + 1, Right (Response 200 [] (BL.toStrict (encode document)))))
        announce notice = case callbackURL declined notice of
          Nothing -> pure ()
          Just url ->
            let (base, query) = T.breakOn "?" url
                parameters = parseQuery (T.encodeUtf8 query)
            in async (callback (Request "GET" base [] parameters EmptyBody 65536 2)) >>= \task ->
              modifyMVar_ threads (pure . (task:))
        effects = AuthorizationEffects exchange announce (const (expectationFailure "browser must not open")) (pure (UTCTime (fromGregorian 2026 1 1) 0))
        finish result = (readMVar threads >>= mapM_ wait) *> case declined of
          True -> checkDeclined result calls
          False -> checkSaved result calls
    in authorize rules groups options client effects >>= finish
  where
    checkDeclined :: Result () -> MVar Int -> Expectation
    checkDeclined result calls = sequence_
      [ result `shouldBe` Left (failure "authorization_declined")
      , BS.readFile path `shouldReturn` "existing credentials"
      , readMVar calls `shouldReturn` 0
      ]
    checkSaved :: Result () -> MVar Int -> Expectation
    checkSaved result calls = sequence_
      [ result `shouldBe` Right ()
      , readMVar calls `shouldReturn` 1
      , fmap (objectField "type") . eitherDecodeStrict' <$> BS.readFile path `shouldReturn` Right (String "authorized_user")
      , permissions <$> getFileStatus path `shouldReturn` 0o600
      ]
    permissions metadata = fileMode metadata .&. accessModes

callbackURL :: Bool -> Text -> Maybe Text
callbackURL declined notice = case reverse (T.lines notice) of
  url:_ | "https://" `T.isPrefixOf` url ->
    let query = parseQuery (T.encodeUtf8 (snd (T.breakOn "?" url)))
        value key = join (lookup key query)
    in callback <$> value "redirect_uri" <*> value "state"
  _ -> Nothing
  where
    result
      | declined = ("error", Just "access_denied")
      | otherwise = ("code", Just "mock-code")
    callback redirect state = T.decodeUtf8 (redirect <> renderQuery True [("state", Just state), result])

withPrivateDirectory :: (FilePath -> Expectation) -> Expectation
withPrivateDirectory = bracket create removeDirectoryRecursive
  where
    create :: IO FilePath
    create = getTemporaryDirectory >>= (`openTempFile` "baerbel-oauth-") >>= prepare
    prepare (path, handle) = path <$ sequence_
      [ hClose handle
      , removeFile path
      , createDirectory path
      , setFileMode path 0o700
      ]
