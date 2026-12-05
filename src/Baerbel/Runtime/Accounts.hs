module Baerbel.Runtime.Accounts (loadInstallation, installedAccounts, AccountIngress(..), accountIngress, issuePin, issueAccountPin, randomDigits, connectGoogle) where

import Baerbel.Core.Accounts
import Baerbel.Core.Config (Global(..), Installation(..), Settings, User(..), resolveSettings)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.Pin (encodePinHash)
import Baerbel.Core.Telephony (TelephonyConfig(..), TelephonyRules(..))
import Baerbel.Runtime.AMI (AMI(..), connectAMI, field, incomingMatch, ownerMatch, variable)
import Baerbel.Runtime.Config (loadGlobal)
import Baerbel.Runtime.ConfigPaths (validatePaths)
import Baerbel.Runtime.Effects (continue, mapResult, withResult)
import Baerbel.Runtime.HTTP (newRawSender)
import Baerbel.Core.Protocol (applyInstructions)
import Baerbel.Core.SMS (Delivery(Sent, Uncertain), Gateway(..), PinSms(..), addressed, classify, pinSms, smsRequest)
import Baerbel.Runtime.OAuth (loadCredentials)
import Baerbel.Runtime.Store.Accounts (readAccounts, saveGoogleCredentials, updatePin)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, withDatabase)
import Baerbel.Core.Services (google, googleAccount, googleRequirements)

import Baerbel.Runtime.Telephony (agiCommand, agiSession, routeHome)
import Baerbel.Core.Call (CallRules(..), accountCall, callTelephony)
import Baerbel.Core.Routing (homeEnabled)
import Baerbel.Core.Validation (validateSettings)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import Crypto.Random (getRandomBytes)
import qualified Data.ByteString as Bytes
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Network.Socket (Socket)
import System.FilePath (replaceFileName)

type Installed = (Settings, Database, Map Text Subscriber)

loadInstallation :: FilePath -> (Installed -> IO (Result a)) -> IO (Result a)
loadInstallation path action = loadGlobal path >>= continue configure
  where
    configure global = maybe missing (\installation -> installedAccounts path (global {globalInstallation = Nothing}) installation action) (globalInstallation global)
    missing = pure (Left (failure "installation_required"))

-- The shared settings, the user database and every account's validated settings. The schema ships next to the
-- configuration.
installedAccounts :: FilePath -> Global -> Installation -> (Installed -> IO (Result a)) -> IO (Result a)
installedAccounts path global installation action = withDatabase (installationDatabase installation) schema load
  where
    schema = replaceFileName path "schema.sql"
    load database = runExceptT $ do
      accounts <- ExceptT (readAccounts database)
      subscribers <- except (accountSettings global values accounts)
      ready <- ExceptT (fmap sequenceA (traverse prepare subscribers))
      ExceptT (action (resolveSettings global (User values), database, ready))
    values = installationEnvironment installation
    validate settings = continue (validatePaths path path) (validateSettings settings)
    prepare sub = fmap (>>= subscriber (subscriberAccount sub)) (validate (subscriberSettings sub))

data AccountIngress = AccountIngress
  { identifyAccount :: Bool -> Text -> IO (Result Text)
  , accountAGI :: Socket -> IO (Result ())
  }

accountIngress :: CallRules -> Map Text Subscriber -> IO (Result (Map Text Subscriber)) -> AccountIngress
accountIngress calls accounts current = prepare (telephonyTemplate calls) (Map.map (callTelephony . accountCall calls . subscriberConfig) accounts)
  where
    validate = validator calls
    prepare native natives = AccountIngress (findAccount native) route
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
withAccount globalPath ident action = loadInstallation globalPath (continue (uncurry action) . selected)
  where
    selected (_, database, subscribers) = case Map.lookup ident subscribers of
      Just sub -> Right (AccountStore database ident, sub)
      Nothing -> Left (failure "unknown_account")

issuePin :: FilePath -> Text -> IO (Result ())
issuePin globalPath ident = withAccount globalPath ident issue
  where
    issue store sub = continue (\sms -> issueAccountPin store sms (accountPhone (subscriberAccount sub))) (pinSms (subscriberSettings sub))

issueAccountPin :: AccountStore -> PinSms -> Text -> IO (Result ())
issueAccountPin store sms phone = do
  digits <- randomDigits 4
  salt <- getRandomBytes 16
  let encoded = encodePinHash salt digits
      save = updatePin store encoded
  sendPin save sms phone digits

connectGoogle :: FilePath -> Text -> Text -> FilePath -> IO (Result ())
connectGoogle globalPath ident service token = withAccount globalPath ident connect
  where
    connect store sub = continue load (googleRequirements <$> google (subscriberSettings sub) <*> googleAccount service)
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

sendPin :: IO (Result ()) -> PinSms -> Text -> Bytes.ByteString -> IO (Result ())
sendPin save (PinSms sms wording) phone digits = deliver (gatewayRules sms)
  where
    body = applyInstructions wording [("{{pin}}", Text.decodeUtf8 digits)]
    deliver rules = runExceptT $ do
      let message = smsRequest rules (addressed sms phone) body
      sender <- lift newRawSender
      result <- lift (sender message)
      ExceptT (delivery (either (const Uncertain) (classify rules) result))
    delivery result = case result of
      Sent -> save
      Uncertain -> pure (Left (Failure "pin_sms_uncertain" True))
      _ -> pure (Left (failure "pin_sms_failed"))
