module Baerbel.Runtime.Application (checkAccounts, runAccounts) where

import Baerbel.Core.Accounts (AccountConfig(pinHash, ownerNotes, incomingSms, eventsFile, mobile, screening), Subscriber(..), accountSettings, infrastructure)
import Baerbel.Core.Call (Call(..), CallRules(..), accountCall, parseCallRules)
import Baerbel.Core.Config (Settings(..))
import Baerbel.Runtime.Accounts (AccountIngress(..), accountIngress)
import Baerbel.Runtime.Config
    ( setting, rule, booleanSetting )
import Baerbel.Runtime.Error ( Failure(..), Result, failure )
import Baerbel.Runtime.Events ( withAccountEvents )
import Baerbel.Runtime.HTTP ( newRawSender )
import Baerbel.Runtime.IncomingSession
    ( IncomingServices(..), incomingSession )
import Baerbel.Runtime.Logging ( Report, withLogging )
import Baerbel.Runtime.Mail (Mail, withMail, ownerMailTools)
import Baerbel.Runtime.ManagedMedia ( newRegistry )
import Baerbel.Runtime.Messages ( Messages, withMessages )
import Baerbel.Runtime.OutboundCall (OutboundCalls, newOutboundCalls, claimOutbound, placeOutboundCall)
import Baerbel.Core.MailConfig ( mailConfig )
import Baerbel.Runtime.Pin ( parsePinHash )
import Baerbel.Core.Services ( ServiceRules, serviceRules )
import Baerbel.Core.SMS ( Gateway(..), addressed, gateway )
import Baerbel.Core.Wording ( Wording(..) )
import Baerbel.Runtime.SMS ( withAccountSMS )
import Baerbel.Runtime.Server
    ( ServerConfig(..), CallHandler, serve )
import Baerbel.Runtime.Services
    ( Services(..), withServices, checkServices, emailContactSearch )
import Baerbel.Runtime.Session ( ownerSession )
import Baerbel.Runtime.Storage (AccountStore(..))
import Baerbel.Runtime.UserDatabase (readAccounts)
import Baerbel.Runtime.Usage (meterReport, meteredCall)
import Baerbel.Runtime.Speech ( withResampler, resample )
import Baerbel.Runtime.Telephony
    ( newHandoffs,
      homeRouteHandler,
      dialTimeoutSeconds,
      telephonyRules )
import Baerbel.Runtime.VAD ( withVAD, isSpeech )
import Control.Concurrent.Async ( race )
import Control.Concurrent.STM
    ( atomically, newEmptyTMVarIO, takeTMVar, tryPutTMVar )
import Control.Exception ( bracket, finally )
import Control.Monad ( void )
import Data.Aeson ( (.=) )
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import System.Directory ( findExecutable )
import System.Posix.Signals
    ( Handler(..), installHandler, sigINT, sigTERM )
import qualified Data.ByteString as Bytes ( replicate )
import qualified Baerbel.Runtime.Effects as Effects ( continue, mapResult, runAll )
import qualified Data.Text as Text ( null, unpack )

checkConfigured :: AccountStore -> ServiceRules -> AccountConfig -> IO (Result ())
checkConfigured store rules account = do
  checked <- checkNative account
  Effects.continue (const (checkServices store rules account)) checked

checkNative :: AccountConfig -> IO (Result ())
checkNative account = case pinValid of
  Left err -> pure (Left err)
  Right () -> withVAD 2 (\vad -> isSpeech vad 8000 silence >>= checkResampling)
  where
  pin = pinHash account
  pinValid
    | Text.null pin = Right ()
    | otherwise = void (parsePinHash pin)
  silence = Bytes.replicate 320 0
  checkResampling = Effects.continue (const (withResampler 8000 24000 converted))
  converted resampler = do
    result <- resample resampler silence True
    Effects.continue (const (checkEncoder account)) result

checkEncoder :: AccountConfig -> IO (Result ())
checkEncoder account
  | not (ownerNotes account) = pure (Right ())
  | otherwise = do
      found <- findExecutable "ffmpeg"
      pure (maybe (Left (failure "note_encoder_unavailable")) (const (Right ())) found)

withNotifications :: Gateway -> AccountStore -> Call -> Report -> (Maybe Messages -> IO (Result a)) -> IO (Result a)
withNotifications smsGate store call output action
  | not (incomingSms account) = action Nothing
  | otherwise = do
    sender <- newRawSender
    let events messages = withAccountEvents (eventRules wording) output messages (Text.unpack (eventsFile account)) store (action (Just messages))
        messageService sms = withMessages (messageRules wording) output sms events
    withAccountSMS (gatewayRules smsGate) (addressed smsGate (mobile account)) sender store messageService
  where
  account = callAccount call
  wording = callWording call

type IncomingHandler = Call -> Services -> Maybe Messages -> CallHandler
type OwnerHandler = Call -> Services -> CallHandler

-- The report for each kind of call ("owner", "public"): per account it also meters usage.
withHandlers :: CallRules -> (Text -> Report) -> (IncomingHandler -> OwnerHandler -> IO (Result ())) -> IO (Result ())
withHandlers calling output action = do
  let native = telephonyTemplate calling
      pauseMicros = (dialTimeoutSeconds native + pauseSeconds calling) * 1000000
  ownerRegistry <- newRegistry (socketRules calling) pauseMicros
  publicRegistry <- newRegistry (socketRules calling) pauseMicros
  handoffs <- newHandoffs (telephonyRules native)
  let incoming latest services messages = incomingSession latest public (output "public") publicRegistry handoffs
        where public = IncomingServices (lookupPublicCaller services) messages
      owner latest services = ownerSession latest services (output "owner") ownerRegistry handoffs
  action incoming owner

checkAccounts :: Settings -> FilePath -> Map Text Subscriber -> IO (Result ())
checkAccounts shared database accounts = Effects.continue checkAll ((,) <$> serviceRules shared <*> parseCallRules shared)
  where
    checkAll (rules, _) = Effects.runAll (check rules) (Map.toList accounts)
    check rules (ident, sub) = checkConfigured (AccountStore database ident) rules (subscriberConfig sub)

data AccountCalls = AccountCalls {ownerCall :: CallHandler, publicCall :: Maybe CallHandler}

runAccounts :: Settings -> FilePath -> Map Text Subscriber -> IO (Result ())
runAccounts shared database accounts = withLogging logPath (withShutdown . start)
  where
    path = setting shared "PHONE_ASSISTANT_LOG_FILE"
    logPath | Text.null path = Nothing
            | otherwise = Just (Text.unpack path)
    configured = (,,,) <$> parseCallRules shared <*> mailConfig shared <*> serviceRules shared <*> gateway shared
    start output = Effects.continue (open output) configured
    open output (calling, mailing, rules, smsGate) = do
      calls <- newOutboundCalls
      let entry = accountIngress calling accounts current
          place = placeOutboundCall output calls
          serveAccounts = startAccounts shared database rules calling current output entry calls
          callFor ident = (>>= fmap (accountCall calling) . findSubscriber ident) <$> current
      withMail mailing database output place callFor (emailContactSearch rules) $ \mail ->
        withAccounts mail database rules calling smsGate current output (Map.toList accounts) Map.empty serveAccounts
    values = Map.restrictKeys (settingsValues shared) (Set.fromList infrastructure)
    current = Effects.mapResult (accountSettings (settingsGlobal shared) values) (readAccounts database)

type Subscribers = IO (Result (Map Text Subscriber))

withAccounts :: Maybe Mail -> FilePath -> ServiceRules -> CallRules -> Gateway -> Subscribers -> Report -> [(Text, Subscriber)] -> Map Text AccountCalls -> (Map Text AccountCalls -> IO (Result ())) -> IO (Result ())
withAccounts _ _ _ _ _ _ _ [] prepared action = action prepared
withAccounts mail database rules calling smsGate current output ((ident, sub) : rest) prepared action =
  withNotifications smsGate store (accountCall calling account) output handlers
  where
    account = subscriberConfig sub
    store = AccountStore database ident
    handlers messages = withHandlers calling (\kind -> meterReport store kind output) (register messages)
    timed kind = meteredCall store kind output
    register messages incoming owner = withAccounts mail database rules calling smsGate current output rest updated action
      where
      ownerWithMail latest services = owner latest services {ownerMail = fmap (`ownerMailTools` store) mail}
      calls = AccountCalls (timed "owner" (fresh ownerWithMail)) (timed "public" <$> publicHandler (fresh (\latest services -> incoming latest services messages)))
      updated = Map.insert ident calls prepared
    fresh use callId socket = do
      loaded <- current
      Effects.continue run (loaded >>= findSubscriber ident)
      where
        run latest = withServices store rules latest (\services -> use (accountCall calling latest) services callId socket)
    publicHandler incoming
      | screening account = Just incoming
      | otherwise = Nothing

findSubscriber :: Text -> Map Text Subscriber -> Result AccountConfig
findSubscriber ident accounts = maybe rejected (Right . subscriberConfig) (Map.lookup ident accounts)
  where rejected = Left (failure "account_call_not_permitted")

startAccounts :: Settings -> FilePath -> ServiceRules -> CallRules -> Subscribers -> Report -> AccountIngress -> OutboundCalls -> Map Text AccountCalls -> IO (Result ())
startAccounts shared database rules calling current output ingress calls accounts = Effects.continue (serveReported output) configured
  where
    owner ident socket = do
      outbound <- claimOutbound calls ident
      let handler = fromMaybe inboundOwner outbound
      handler ident socket
    inboundOwner = dispatchAccount ingress True (\ident -> maybe (Just (newCaller ident)) (Just . ownerCall) (Map.lookup ident accounts))
    incoming = dispatchAccount ingress False (\ident -> Map.lookup ident accounts >>= publicCall)
    newCaller ident = meteredCall store "owner" output $ \callId socket -> do
      loaded <- current
      let run account = withServices store rules account open
            where
              open services = withHandlers calling (\kind -> meterReport store kind output) (\_ answer -> answer (accountCall calling account) services callId socket)
      Effects.continue run (loaded >>= findSubscriber ident)
      where store = AccountStore database ident
    configured = do
      cfg <- serverConfiguration shared calling output incoming owner
      screenPort <- rule shared "runtime" "incoming_port"
      agi <- rule shared "runtime" "home_port"
      let public = any hasPublic (Map.elems accounts)
          port | public = Just screenPort
               | otherwise = Nothing
      pure cfg {incomingPort = port, homePort = Just agi, homeHandler = accountAGI ingress}
    hasPublic = isJust . publicCall

dispatchAccount :: AccountIngress -> Bool -> (Text -> Maybe CallHandler) -> CallHandler
dispatchAccount ingress owner select ident socket = do
  account <- identifyAccount ingress owner ident
  Effects.continue run (account >>= handler)
  where
    handler key = maybe rejected Right (select key)
    rejected = Left (failure "account_call_not_permitted")
    run call = call ident socket

serveReported :: Report -> ServerConfig -> IO (Result ())
serveReported output config = do
  output "server_started" []
  serve config `finally` output "server_stopped" []

serverConfiguration :: Settings -> CallRules -> Report -> CallHandler -> CallHandler -> Result ServerConfig
serverConfiguration settings calling output incoming owner = do
  host <- rule settings "runtime" "host"
  port <- rule settings "runtime" "owner_port"
  incomingPortValue <- enabledPort "INCOMING_SCREENING_ENABLED" "incoming_port"
  homePortValue <- enabledPort "HOME_PHONE_ENABLED" "home_port"
  limit <- rule settings "runtime" "max_connections"
  let home = homeRouteHandler (telephonyTemplate calling) (validator calling)
      sockets = socketRules calling
      report issue = output "call_failed" ["error" .= failureCode issue]
  pure (ServerConfig host port incomingPortValue homePortValue limit owner incoming home sockets report)
  where
  enabledPort flag key = do
    enabled <- booleanSetting settings flag
    optionalPort enabled key
  optionalPort False _ = Right Nothing
  optionalPort True key = Just <$> rule settings "runtime" key

withShutdown :: IO (Result ()) -> IO (Result ())
withShutdown action = do
  stopped <- newEmptyTMVarIO
  let handler = Catch (atomically (voidTry stopped))
      await = atomically (takeTMVar stopped) >> pure (Right ())
      run = fmap (either id id) (race action await)
  bracket (installHandler sigTERM handler Nothing) (\old -> installHandler sigTERM old Nothing) $ \_ ->
    bracket (installHandler sigINT handler Nothing) (\old -> installHandler sigINT old Nothing) (const run)
  where voidTry value = void (tryPutTMVar value ())
