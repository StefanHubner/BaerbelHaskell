module Baerbel.Runtime.Accounts (loadInstallation, installedAccounts, AccountIngress(..), accountIngress, issuePin, issueAccountPin, randomDigits, connectGoogle) where

import Baerbel.Core.Accounts
import Baerbel.Core.Config (Global(..), Installation(..), Settings, User(..), resolveSettings, rule, setting)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.Pin (encodePinHash)
import Baerbel.Core.Telephony (TelephonyConfig(..), TelephonyRules(..))
import Baerbel.Runtime.AMI (AMI(..), connectAMI, field, incomingMatch, ownerMatch, variable)
import Baerbel.Runtime.Config (loadGlobal)
import Baerbel.Runtime.ConfigPaths (validatePaths)
import Baerbel.Runtime.Effects (continue, mapResult, withResult)
import Baerbel.Runtime.HTTP (newRawSender)
import Baerbel.Core.SMS (SMSCredentials(..), Delivery(Sent, Uncertain), classify, smsRequest)
import Baerbel.Runtime.OAuth (loadCredentials)
import Baerbel.Runtime.Storage (AccountStore(..))
import Baerbel.Runtime.UserDatabase (initializeAccounts, readAccounts, saveGoogleCredentials, updatePin)
import Baerbel.Core.Services (googleAccount, googleRequirements)

import Baerbel.Runtime.Telephony (agiCommand, agiSession, routeHome)
import Baerbel.Core.Routing (NumberValidator, homeEnabled)
import Baerbel.Core.Session (telephonyConfiguration)
import Baerbel.Core.Validation (validateSettings)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import Crypto.Random (getRandomBytes)
import qualified Data.ByteString as Bytes
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as Text
import Network.Socket (Socket)

loadInstallation :: FilePath -> IO (Result (Settings, FilePath, Map Text Subscriber))
loadInstallation path = loadGlobal path >>= continue configure
  where
    configure global = maybe missing (installedAccounts path (global {globalInstallation = Nothing})) (globalInstallation global)
    missing = pure (Left (failure "installation_required"))

-- The shared settings, the user database and every account's validated settings.
installedAccounts :: FilePath -> Global -> Installation -> IO (Result (Settings, FilePath, Map Text Subscriber))
installedAccounts path global installation = runExceptT $ do
  ExceptT (initializeAccounts database)
  accounts <- ExceptT (readAccounts database)
  subscribers <- except (accountSettings global values accounts)
  ready <- ExceptT (fmap sequenceA (traverse prepare subscribers))
  pure (resolveSettings global (User values), database, ready)
  where
    database = installationDatabase installation
    values = installationEnvironment installation
    validate settings = continue (validatePaths path path) (validateSettings settings)
    prepare sub = fmap (fmap (\settings -> sub {subscriberSettings = settings})) (validate (subscriberSettings sub))

data AccountIngress = AccountIngress
  { identifyAccount :: Bool -> Text -> IO (Result Text)
  , accountAGI :: Socket -> IO (Result ())
  }

accountIngress :: Settings -> Map Text Subscriber -> IO (Result (Map Text Subscriber)) -> NumberValidator -> Result AccountIngress
accountIngress shared accounts current validate = prepare <$> config
  where
    config = (,) <$> telephonyConfiguration shared <*> traverse (telephonyConfiguration . subscriberSettings) accounts
    prepare (native, natives) = AccountIngress (findAccount native) route
      where
      rules = telephonyRules native
      route socket = agiSession rules (nativeAGIMicros rules) socket (dispatch natives rules socket)
    dispatch natives rules socket headers = case Map.lookup "agi_network_script" headers of
      Just "account" -> do
        latest <- ExceptT current
        identifyCaller latest rules socket headers
      Just "home-dial" | [cfg] <- filter (homeEnabled . routeSettings) (Map.elems natives) ->
        routeHome cfg validate socket headers
      Just "home-dial" -> except (Left (failure "home_channel_required"))
      _ -> except (Left (failure "unknown_agi_route"))

findAccount :: TelephonyConfig -> Bool -> Text -> IO (Result Text)
findAccount native owner ident = withResult connect amiClose lookupCall
  where
    connect = connectAMI (amiRules native) (amiUsername native) (amiPassword native) (const (pure ()))
    fields = "PA_CALL_ID,PA_OWNER_AUTHORIZED,PA_PERMISSION,PA_INCOMING_MODE,PA_ACCOUNT"
    lookupCall ami = mapResult select (amiAction ami "Status" [("Variables", fields)] (Just "StatusComplete"))
    select events = case filter matches events of
      [event] | validId (variable "PA_ACCOUNT" event) -> Right (variable "PA_ACCOUNT" event)
      _ -> Left (failure "call_account_required")
    matches event
      | owner = ownerMatch ident event
      | otherwise = incomingMatch ident event || announcement event
    announcement event = field "Event" event == "Status" && field "Context" event == "phone-assistant-public-answered"
      && field "Application" event == "AudioSocket" && variable "PA_CALL_ID" event == ident
      && variable "PA_PERMISSION" event == "handoff" && variable "PA_OWNER_AUTHORIZED" event == "0"

identifyCaller :: Map Text Subscriber -> TelephonyRules -> Socket -> Map Text Text -> ExceptT Failure IO ()
identifyCaller accounts rules socket headers = do
  ident <- except (callerAccount accounts headers)
  let command = "SET VARIABLE PA_ACCOUNT " <> ident
  ExceptT (agiCommand rules socket command "200 result=1")

callerAccount :: Map Text Subscriber -> Map Text Text -> Result Text
callerAccount accounts headers = case Map.lookup "agi_context" headers of
  Just "baerbel-account-entry" -> maybe denied permitted candidate
  _ -> denied
  where
    phone = Map.findWithDefault "" "agi_arg_1" headers
    entry = Map.findWithDefault "" "agi_arg_2" headers
    candidate = accountForPhone accounts phone
    permitted (ident, sub)
      | entry == "shared" && accountPlan (subscriberAccount sub) == Standard = Right ident
      | entry == ident && accountPlan (subscriberAccount sub) == Pro = Right ident
      | otherwise = denied

denied :: Result a
denied = Left (failure "account_authentication_failed")

withAccount :: FilePath -> Text -> (AccountStore -> Subscriber -> IO (Result ())) -> IO (Result ())
withAccount globalPath ident action = do
  loaded <- loadInstallation globalPath
  continue (uncurry action) (loaded >>= selected)
  where
    selected (_, database, subscribers) = case Map.lookup ident subscribers of
      Just sub -> Right (AccountStore database ident, sub)
      Nothing -> Left (failure "unknown_account")

issuePin :: FilePath -> Text -> IO (Result ())
issuePin globalPath ident = withAccount globalPath ident issue
  where
    issue store sub = issueAccountPin store (subscriberSettings sub) (accountPhone (subscriberAccount sub))

issueAccountPin :: AccountStore -> Settings -> Text -> IO (Result ())
issueAccountPin store settings phone = do
  digits <- randomDigits 4
  salt <- getRandomBytes 16
  let encoded = encodePinHash salt digits
      save = updatePin store encoded
  sendPin save settings phone digits

connectGoogle :: FilePath -> Text -> Text -> FilePath -> IO (Result ())
connectGoogle globalPath ident service token = withAccount globalPath ident connect
  where
    connect store sub = continue load (googleAccount service >>= googleRequirements (subscriberSettings sub))
      where
        load (rules, required, allowed) = do
          credentials <- loadCredentials rules required allowed token
          continue (saveGoogleCredentials store service) credentials

randomDigits :: Int -> IO Bytes.ByteString
randomDigits count = do
  sample <- getRandomBytes count
  let uniform = Bytes.map (\byte -> 48 + byte `mod` 10) (Bytes.filter (< 250) sample)
      missing = count - Bytes.length uniform
  case missing of
    0 -> pure uniform
    _ -> (uniform <>) <$> randomDigits missing

sendPin :: IO (Result ()) -> Settings -> Text -> Bytes.ByteString -> IO (Result ())
sendPin save settings phone digits = continue deliver request
  where
    username = setting settings "PHONE_ASSISTANT_SMS_USERNAME"
    password = setting settings "PHONE_ASSISTANT_SMS_PASSWORD"
    credentials = SMSCredentials username password phone
    body = "Your Bärbel telephone PIN is " <> Text.decodeUtf8 digits <> ". Enter it using your keypad."
    request
      | T.null username || T.null password = Left (failure "pin_delivery_unconfigured")
      | not (T.isPrefixOf "+447" phone && T.length phone == 13) = Left (failure "pin_delivery_requires_uk_mobile")
      | otherwise = rule settings "sms" "transport"
    deliver rules = runExceptT $ do
      let message = smsRequest rules credentials body
      sender <- lift newRawSender
      result <- lift (sender message)
      ExceptT (delivery (either (const Uncertain) (classify rules) result))
    delivery result = case result of
      Sent -> save
      Uncertain -> pure (Left (Failure "pin_sms_uncertain" True))
      _ -> pure (Left (failure "pin_sms_failed"))
