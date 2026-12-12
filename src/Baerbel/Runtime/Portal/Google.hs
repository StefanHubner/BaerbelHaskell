module Baerbel.Runtime.Portal.Google
  ( googleConfigured, desktopCallback, serviceStatuses, startGoogle, finishGoogle ) where

import Baerbel.Core.Authorize
import Baerbel.Core.Portal.Config (PortalConfig(..))
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.OAuth (checkCredentials, validateCredentials)
import Baerbel.Core.Services (Google(..), googleAccount, googleRequirements)
import Baerbel.Runtime.Effects (Run)
import Baerbel.Runtime.Port.HTTP (RawSend)
import Baerbel.Runtime.Store.Portal
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Store.Accounts (googleClients, googleCredentials, saveGoogleCredentials)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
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
serviceStatuses conf db session = runExceptT $ ExceptT (enterpriseUserFor db session) >>= statuses
  where
    payload :: [(Text, Text)] -> Value
    payload states = object ["services" .= Map.fromList states]
    statuses (ident, pin) = payload <$> traverse (status (AccountStore db ident) pin) services
    status store pin name = label <$> except requirements <*> ExceptT (googleCredentials store name)
      where
        requirements = googleRequirements (portalGoogle conf) <$> googleAccount name
        label rules credential = (name, state name pin rules credential)
    state _ _ _ Nothing = "disconnected"
    state name pin (rules, required, allowed) (Just value)
      | Left _ <- checkCredentials rules required allowed value = "reconnect_required"
      | name == "gmail" && T.null pin = "pin_required"
      | otherwise = "connected"

data PortalClient = PortalClient DesktopClient ByteString

portalClient :: PortalConfig -> Database -> Text -> IO (Result PortalClient)
portalClient conf db origin
  | T.null ident && T.null secret && loopback origin = (>>= select) <$> googleClients db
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

withClient :: PortalConfig -> Database -> Text -> WebSession -> (Text -> PortalClient -> Run a) -> IO (Result a)
withClient conf db origin session action = runExceptT $ account >>= uncurry action
  where
    account = (,) . fst <$> ExceptT (enterpriseUserFor db session) <*> ExceptT (portalClient conf db origin)

startGoogle :: PortalConfig -> Database -> Text -> WebSession -> Int -> Text -> Text -> Text -> IO (Result Text)
startGoogle conf db origin session now name state verifier = withClient conf db origin session start
  where
    oauth = portalGoogle conf
    authorization = googleAuthorization oauth
    expires = now + floor (authDefaultTimeout authorization)
    start user (PortalClient client path) = url <$> except requirements <* ExceptT (saveOAuth db state session user name verifier expires)
      where
        requirements = googleRequirements oauth <$> googleAccount name
        callback = origin <> T.decodeUtf8 path
        challenge = pkceChallenge verifier
        url (_, required, _) = authorizationURL authorization client (Set.toList required) callback state challenge

finishGoogle :: RawSend -> PortalConfig -> Database -> Text -> WebSession -> Int -> ByteString -> Query -> IO (Result ())
finishGoogle send conf db origin session now path query = withClient conf db origin session finish
  where
    oauth = portalGoogle conf
    authorization = googleAuthorization oauth
    redirect = origin <> T.decodeUtf8 path
    finish user (PortalClient client expectedPath)
      | path /= expectedPath = except invalid
      | otherwise = except (callbackState query) >>= resume user client
    resume user client state = ExceptT (takeOAuth db state session user now) >>= authorize user client decision
      where
        callback = callbackResult authorization (T.encodeUtf8 state) "GET" "/" query
        decision = fromMaybe invalid (callbackDecision callback)
    invalid = Left (failure "oauth_invalid_callback")
    authorize user client decision (name, verifier) = except inputs >>= exchange (AccountStore db user) client name verifier
      where inputs = (,) <$> decision <*> (googleRequirements oauth <$> googleAccount name)
    exchange store client name verifier (code, (rules, required, allowed)) =
      token >>= ExceptT . saveGoogleCredentials store name
      where
        scopes = Set.toList required
        groups = Map.singleton name scopes
        request = codeRequest authorization groups client scopes code verifier redirect
        token = except request >>= ExceptT . exchangeToken
        exchangeToken body = credentials <$> send body <*> getCurrentTime
        credentials response nowAt = exchangeCode authorization client scopes nowAt response >>= validateCredentials rules required allowed

callbackState :: Query -> Result Text
callbackState query = case [value | ("state", Just value) <- query] of
  [value] -> either (const invalid) Right (T.decodeUtf8' value)
  _ -> invalid
  where invalid = Left (failure "oauth_invalid_callback")
