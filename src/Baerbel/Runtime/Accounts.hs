module Baerbel.Runtime.Accounts (loadInstallation, installedAccounts, AccountIngress(..), accountIngress, issuePin, issueAccountPin, connectGoogle) where

import Baerbel.Core.Accounts
import Baerbel.Core.Asterisk (accountEntryContext, publicAnsweredContext)
import Baerbel.Core.Config (Global(..), Installation(..), Settings, User(..), resolveSettings)
import Baerbel.Core.Error (failure, Failure(..), orFailure, Result)
import Baerbel.Core.Pin (encodePinHash)
import Baerbel.Core.Telephony (TelephonyConfig(..), TelephonyRules(..))
import Baerbel.Runtime.Port.AMI (AMI(..), connectAMI, field, incomingMatch, ownerMatch, variable)
import Baerbel.Runtime.Config (loadGlobal)
import Baerbel.Runtime.ConfigPaths (validatePaths)
import Baerbel.Runtime.Effects (Run, withResult)
import Baerbel.Runtime.Port.HTTP (RawSend, newClient, rawSend)
import Baerbel.Core.Protocol (applyInstructions)
import Baerbel.Core.SMS (Delivery(Sent, Uncertain), Gateway(..), PinSms(..), addressed, pinSms)
import Baerbel.Runtime.OAuth (loadCredentials)
import Baerbel.Runtime.Store.Accounts (readAccounts, saveGoogleCredentials, updatePin)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, withDatabase)
import Baerbel.Core.Services (google, googleAccount, googleRequirements)

import Baerbel.Runtime.Port.AGI (agiCommand, agiSession)
import Baerbel.Runtime.Telephony.Owner (routeHome)
import Baerbel.Core.Call (CallRules(..), accountCall, callTelephony)
import Baerbel.Core.Routing (homeEnabled)
import Baerbel.Core.Validation (validateSettings)
import Baerbel.Runtime.Random (randomBytes, randomDigits)
import Baerbel.Runtime.SMS (sendSms)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.ByteString as Bytes
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Network.Socket (Socket)
import System.FilePath (replaceFileName)

type Installed = (Settings, Database, Map Text Subscriber)

loadInstallation :: FilePath -> (Installed -> IO (Result a)) -> IO (Result a)
loadInstallation path action = runExceptT $ do
  global <- ExceptT (loadGlobal path)
  installation <- except (orFailure "installation_required" (globalInstallation global))
  ExceptT (installedAccounts path (global {globalInstallation = Nothing}) installation action)

-- The shared settings, the user database and every account's validated settings. The schema ships next to the
-- configuration.
installedAccounts :: FilePath -> Global -> Installation -> (Installed -> IO (Result a)) -> IO (Result a)
installedAccounts path global installation action = withDatabase (installationDatabase installation) schema load
  where
    schema = replaceFileName path "schema.sql"
    load database = runExceptT $ do
      accounts <- ExceptT (readAccounts database)
      subscribers <- except (accountSettings global values accounts)
      ready <- traverse prepare subscribers
      ExceptT (action (resolveSettings global (User values), database, ready))
    values = installationEnvironment installation
    prepare sub = do
      settings <- except (validateSettings (subscriberSettings sub))
      validated <- ExceptT (validatePaths path path settings)
      except (subscriber (subscriberAccount sub) validated)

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
    lookupCall ami = (>>= select) <$> amiAction ami "Status" [("Variables", fields)] (Just "StatusComplete")
    select events = case filter matches events of
      [event] | validId (variable "PA_ACCOUNT" event) -> Right (variable "PA_ACCOUNT" event)
      _ -> Left (failure "call_account_required")
    matches event
      | owner = ownerMatch ident event
      | otherwise = incomingMatch ident event || announcement event
    announcement event = field "Event" event == "Status" && field "Context" event == publicAnsweredContext
      && field "Application" event == "AudioSocket" && variable "PA_CALL_ID" event == ident
      && variable "PA_PERMISSION" event == "handoff" && variable "PA_OWNER_AUTHORIZED" event == "0"

identifyCaller :: Map Text Subscriber -> TelephonyRules -> Socket -> Map Text Text -> Run ()
identifyCaller accounts rules socket headers = do
  ident <- except (callerAccount accounts headers)
  let command = "SET VARIABLE PA_ACCOUNT " <> ident
  ExceptT (agiCommand rules socket command "200 result=1")

callerAccount :: Map Text Subscriber -> Map Text Text -> Result Text
callerAccount accounts headers
  | Map.lookup "agi_context" headers == Just accountEntryContext = maybe denied permitted candidate
  | otherwise = denied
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
withAccount globalPath ident action = loadInstallation globalPath select
  where
    select (_, database, subscribers) = maybe unknown (action (AccountStore database ident)) (Map.lookup ident subscribers)
    unknown = pure (Left (failure "unknown_account"))

issuePin :: FilePath -> Text -> IO (Result ())
issuePin globalPath ident = do
  client <- newClient
  let issue store sub = runExceptT $ do
        sms <- except (pinSms (subscriberSettings sub))
        ExceptT (issueAccountPin (rawSend client) store sms (accountPhone (subscriberAccount sub)))
  withAccount globalPath ident issue

issueAccountPin :: RawSend -> AccountStore -> PinSms -> Text -> IO (Result ())
issueAccountPin deliver store sms phone = do
  digits <- randomDigits 4
  salt <- randomBytes 16
  let encoded = encodePinHash salt digits
      save = updatePin store encoded
  sendPin deliver save sms phone digits

connectGoogle :: FilePath -> Text -> Text -> FilePath -> IO (Result ())
connectGoogle globalPath ident service token = withAccount globalPath ident connect
  where
    connect store sub = runExceptT $ do
      (rules, required, allowed) <- except (googleRequirements <$> google (subscriberSettings sub) <*> googleAccount service)
      credentials <- ExceptT (loadCredentials rules required allowed token)
      ExceptT (saveGoogleCredentials store service credentials)

sendPin :: RawSend -> IO (Result ()) -> PinSms -> Text -> Bytes.ByteString -> IO (Result ())
sendPin sender save (PinSms sms wording) phone digits = deliver (gatewayRules sms)
  where
    body = applyInstructions wording [("{{pin}}", Text.decodeUtf8 digits)]
    deliver rules = sendSms sender rules (addressed sms phone) body >>= delivery
    delivery result = case result of
      Sent -> save
      Uncertain -> pure (Left (Failure "pin_sms_uncertain" True))
      _ -> pure (Left (failure "pin_sms_failed"))
