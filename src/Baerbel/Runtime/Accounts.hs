module Baerbel.Runtime.Accounts (loadInstallation, installedAccounts, AccountIngress(..), accountIngress, issuePin, issueAccountPin, connectGoogle) where

import Baerbel.Core.Accounts
import Baerbel.Core.Config (Global(..), Installation(..), Settings, User(..), resolveSettings)
import Baerbel.Core.Error (failure, Failure(..), orFailure, Result)
import Baerbel.Core.Pin (encodePinHash)
import Baerbel.Core.Telephony (callAccount, TelephonyConfig(..), TelephonyRules(..))
import Baerbel.Runtime.Port.AMI (AMI(..), connectAMI)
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
loadInstallation path action = runExceptT (ExceptT (loadGlobal path) >>= open)
  where
    open global = except required >>= ExceptT . install
      where
        required = orFailure "installation_required" (globalInstallation global)
        install settings = installedAccounts path global {globalInstallation = Nothing} settings action

-- The shared settings, the user database and every account's validated settings. The schema ships next to the
-- configuration.
installedAccounts :: FilePath -> Global -> Installation -> (Installed -> IO (Result a)) -> IO (Result a)
installedAccounts path global installation action = withDatabase (installationDatabase installation) schema load
  where
    schema = replaceFileName path "schema.sql"
    load database = runExceptT (subscribers >>= traverse prepare >>= ExceptT . start)
      where
        subscribers = ExceptT (readAccounts database) >>= except . accountSettings global values
        start ready = action (shared, database, ready)
    values = installationEnvironment installation
    shared = resolveSettings global (User values)
    prepare sub = except settings >>= ExceptT . validatePaths path path >>= except . subscriber (subscriberAccount sub)
      where settings = validateSettings (subscriberSettings sub)

data AccountIngress = AccountIngress
  { identifyAccount :: Bool -> Text -> IO (Result Text)
  , accountAGI :: Socket -> IO (Result ())
  }

-- Both the handset and the account entry must use current service access.
accountIngress :: CallRules -> IO (Result (Map Text Subscriber)) -> AccountIngress
accountIngress calls current = AccountIngress (findAccount native) route
  where
    native = telephonyTemplate calls
    rules = telephonyRules native
    route socket = agiSession rules (nativeAGIMicros rules) socket (dispatch socket)
    dispatch socket headers = case Map.lookup "agi_network_script" headers of
      Just "account" -> ExceptT current >>= identifyCaller rules socket headers
      Just "home-dial" -> ExceptT current >>= home socket headers . handsets
      _ -> except (Left (failure "unknown_agi_route"))
    handsets = filter (homeEnabled . routes) . map subscriberConfig . Map.elems
    home socket headers [account] = routeHome config (validator calls) socket headers
      where config = callTelephony (accountCall calls account)
    home _ _ _ = except (Left (failure "home_channel_required"))

findAccount :: TelephonyConfig -> Bool -> Text -> IO (Result Text)
findAccount native owner ident = withResult connect amiClose lookupCall
  where
    connect = connectAMI (amiRules native) (amiUsername native) (amiPassword native) (const (pure ()))
    fields = "PA_CALL_ID,PA_OWNER_AUTHORIZED,PA_PERMISSION,PA_INCOMING_MODE,PA_ACCOUNT"
    lookupCall ami = (>>= callAccount owner ident) <$> amiAction ami "Status" [("Variables", fields)] (Just "StatusComplete")

identifyCaller :: TelephonyRules -> Socket -> Map Text Text -> Map Text Subscriber -> Run ()
identifyCaller rules socket headers accounts = except (callerAccount accounts headers) >>= setAccount
  where
    setAccount ident = ExceptT (agiCommand rules socket command "200 result=1")
      where command = "SET VARIABLE PA_ACCOUNT " <> ident

withAccount :: FilePath -> Text -> (AccountStore -> Subscriber -> IO (Result ())) -> IO (Result ())
withAccount globalPath ident action = loadInstallation globalPath select
  where
    select (_, database, subscribers) = maybe unknown (action (AccountStore database ident)) (Map.lookup ident subscribers)
    unknown = pure (Left (failure "unknown_account"))

issuePin :: FilePath -> Text -> IO (Result ())
issuePin globalPath ident = newClient >>= withAccount globalPath ident . issue
  where
    issue client store sub = runExceptT (except sms >>= ExceptT . deliver)
      where
        sms = pinSms (subscriberSettings sub)
        phone = accountPhone (subscriberAccount sub)
        deliver config = issueAccountPin (rawSend client) store config phone

issueAccountPin :: RawSend -> AccountStore -> PinSms -> Text -> IO (Result ())
issueAccountPin deliver store sms phone = ((,) <$> randomDigits 4 <*> randomBytes 16) >>= send
  where
    send (digits, salt) = sendPin deliver save sms phone digits
      where save = updatePin store (encodePinHash salt digits)

connectGoogle :: FilePath -> Text -> Text -> FilePath -> IO (Result ())
connectGoogle globalPath ident service token = withAccount globalPath ident connect
  where
    connect store sub = runExceptT (except requirements >>= ExceptT . load >>= ExceptT . saveGoogleCredentials store service)
      where requirements = googleRequirements <$> google (subscriberSettings sub) <*> googleAccount service
    load (rules, required, allowed) = loadCredentials rules required allowed token

sendPin :: RawSend -> IO (Result ()) -> PinSms -> Text -> Bytes.ByteString -> IO (Result ())
sendPin sender save (PinSms sms wording) phone digits = deliver (gatewayRules sms)
  where
    body = applyInstructions wording [("{{pin}}", Text.decodeUtf8 digits)]
    deliver rules = sendSms sender rules (addressed sms phone) body >>= delivery
    delivery result = case result of
      Sent -> save
      Uncertain -> pure (Left (Failure "pin_sms_uncertain" True))
      _ -> pure (Left (failure "pin_sms_failed"))
