module Baerbel.Runtime.PortalGoogle
  ( googleConfigured, desktopCallback, serviceStatuses, startGoogle, finishGoogle ) where

import Baerbel.Core.Authorize
import Baerbel.Core.PortalConfig (PortalConfig(..))
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.OAuth (checkCredentials, validateCredentials)
import Baerbel.Core.Services (Google(..), googleAccount, googleRequirements)
import Baerbel.Runtime.Effects (continue)
import Baerbel.Runtime.HTTP (RawSend)
import Baerbel.Runtime.Store.Portal
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Store.Accounts (googleClients, googleCredentials, saveGoogleCredentials)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import Data.Aeson (Value, object, (.=))
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Maybe (fromMaybe)
import Data.Time (getCurrentTime)
import Network.HTTP.Types (Query)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as T

services :: [Text]
services = ["gmail", "calendar", "contacts"]

serviceStatuses :: PortalConfig -> Database -> WebSession -> IO (Result Value)
serviceStatuses conf db session = enterpriseUserFor db session >>= continue render
  where
    render (ident, pin) = runExceptT (statuses (AccountStore db ident) pin)
    payload :: [(Text, Text)] -> Value
    payload states = object ["services" .= Map.fromList states]
    statuses store pin = payload <$> traverse (status store pin) services
    status store pin name = do
      (rules, required, allowed) <- except (googleRequirements (portalGoogle conf) <$> googleAccount name)
      credential <- ExceptT (googleCredentials store name)
      let label = case credential of
            Nothing -> "disconnected"
            Just value | Left _ <- checkCredentials rules required allowed value -> "reconnect_required"
            Just _ | name == "gmail" && T.null pin -> "pin_required"
            Just _ -> "connected"
      pure (name, label :: Text)

data PortalClient = PortalClient DesktopClient ByteString

portalClient :: PortalConfig -> Database -> Text -> IO (Result PortalClient)
portalClient conf db origin
  | T.null ident && T.null secret && loopback origin = do
      stored <- googleClients db
      pure (stored >>= select)
  | otherwise = pure (clientAt "/api/oauth/google/callback" (ident, secret))
  where
    ident = portalClientId conf
    secret = portalClientSecret conf
    select [client] = clientAt "/" client
    select [] = Left (failure "google_unconfigured")
    select _ = Left (failure "google_client_ambiguous")
    clientAt path (key, value)
      | T.null key || T.null value = Left (failure "google_unconfigured")
      | otherwise = Right (PortalClient (DesktopClient key value) path)

loopback :: Text -> Bool
loopback origin = case T.stripPrefix "http://127.0.0.1:" origin of
  Just port -> not (T.null port) && T.all isDigit port
  Nothing -> False

googleConfigured :: PortalConfig -> Database -> Text -> IO Bool
googleConfigured conf db origin = either (const False) (const True) <$> portalClient conf db origin

desktopCallback :: Text -> Query -> Bool
desktopCallback origin query = loopback origin && any ((== "state") . fst) query && any result query
  where result (key, _) = key == "code" || key == "error"

startGoogle :: PortalConfig -> Database -> Text -> WebSession -> Int -> Text -> Text -> Text -> IO (Result Text)
startGoogle conf db origin session now name state verifier = runExceptT $ do
  (user, _) <- ExceptT (enterpriseUserFor db session)
  PortalClient client path <- ExceptT (portalClient conf db origin)
  (_, required, _) <- except (googleRequirements oauth <$> googleAccount name)
  let callback = origin <> T.decodeUtf8 path
      scopes = Set.toList required
      challenge = pkceChallenge verifier
      url = authorizationURL authorization client scopes callback state challenge
  ExceptT (saveOAuth db state session user name verifier (now + floor (authDefaultTimeout authorization)))
  pure url
  where
    oauth = portalGoogle conf
    authorization = googleAuthorization oauth

finishGoogle :: IO RawSend -> PortalConfig -> Database -> Text -> WebSession -> Int -> ByteString -> Query -> IO (Result ())
finishGoogle sender conf db origin session now path query = runExceptT $ do
  (user, _) <- ExceptT (enterpriseUserFor db session)
  PortalClient client expectedPath <- ExceptT (portalClient conf db origin)
  _ <- except (if path == expectedPath then Right () else Left (failure "oauth_invalid_callback"))
  state <- except (callbackState query)
  let expected = T.encodeUtf8 state
      callback = callbackResult authorization expected "GET" "/" query
  (name, verifier) <- ExceptT (takeOAuth db state session user now)
  code <- except (fromMaybe (Left (failure "oauth_invalid_callback")) (callbackDecision callback))
  (rules, required, allowed) <- except (googleRequirements oauth <$> googleAccount name)
  let scopes = Set.toList required
      groups = Map.singleton name scopes
      redirect = origin <> T.decodeUtf8 expectedPath
  request <- except (codeRequest authorization groups client scopes code verifier redirect)
  result <- ExceptT (exchange client scopes request)
  credential <- except (validateCredentials rules required allowed result)
  ExceptT (saveGoogleCredentials (AccountStore db user) name credential)
  where
    oauth = portalGoogle conf
    authorization = googleAuthorization oauth
    exchange client scopes request = do
      send <- sender
      response <- send request
      clock <- getCurrentTime
      pure (exchangeCode authorization client scopes clock response)

callbackState :: Query -> Result Text
callbackState query = case [value | ("state", Just value) <- query] of
  [value] -> either (const invalid) Right (T.decodeUtf8' value)
  _ -> invalid
  where invalid = Left (failure "oauth_invalid_callback")
