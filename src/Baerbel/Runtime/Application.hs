module Baerbel.Runtime.Application (checkAccounts, runAccounts) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Accounts (AccountConfig(incomingSms, eventsFile, mobile, screening), Subscriber(..), accountSettings, infrastructure)
import Baerbel.Core.Call (Call(..), CallRules(..), accountCall, parseCallRules)
import Baerbel.Core.Config (Settings(..))
import Baerbel.Runtime.Accounts (AccountIngress(..), accountIngress)
import Baerbel.Runtime.Error (failure, Failure(..), orFailure, Result)
import Baerbel.Runtime.Events ( withAccountEvents )
import Baerbel.Runtime.Port.HTTP ( Client, newClient, rawSend )
import Baerbel.Runtime.IncomingSession
    ( IncomingServices(..), incomingSession )
import Baerbel.Runtime.Logging ( Report, withLogging )
import Baerbel.Runtime.Mail (Mail, withMail, ownerMailTools)
import Baerbel.Runtime.ManagedMedia ( newRegistry )
import Baerbel.Runtime.Messages ( Messages, withMessages )
import Baerbel.Runtime.OutboundCall (OutboundCalls, newOutboundCalls, claimOutbound, placeOutboundCall)
import Baerbel.Core.MailConfig ( mailConfig )
import Baerbel.Core.Server ( ServerRules(..), serverRules )
import Baerbel.Core.Services ( ServiceRules, serviceRules )
import Baerbel.Core.SMS ( Gateway(..), addressed, gateway )
import Baerbel.Core.Wording ( Wording(..) )
import Baerbel.Runtime.SMS ( accountSMS )
import Baerbel.Runtime.Server
    ( ServerConfig(..), CallHandler, serve )
import Baerbel.Runtime.Services
    ( Services(..), withServices, checkServices, emailContactSearch )
import Baerbel.Runtime.Session ( ownerSession )
import Baerbel.Runtime.Store.Accounts (readAccounts)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Store.Trace (saveTrace)
import Baerbel.Runtime.Trace (Reports(reportEvent), CallRole(..), callKind, observeCall, withTrace)
import Baerbel.Core.Usage (ApiUsage(..))
import Baerbel.Runtime.Usage (meterReport, meteredCall, recordApi)
import Baerbel.Runtime.Speech ( withResampler, resample )
import Baerbel.Core.Telephony (dialTimeoutSeconds, telephonyRules)
import Baerbel.Runtime.Telephony.Handoff (newHandoffs)
import Baerbel.Runtime.Concurrent (raceSame)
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
import System.Posix.Signals
    ( Handler(..), installHandler, sigINT, sigTERM )
import qualified Data.ByteString as Bytes ( replicate )
import qualified Baerbel.Runtime.Effects as Effects (runAll)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.Text as Text ( pack, unpack )

checkConfigured :: Client -> AccountStore -> ServiceRules -> AccountConfig -> IO (Result ())
checkConfigured client store rules account = runExceptT $
  ExceptT (withResampler 8000 24000 checkAudio) *> ExceptT (checkServices client store rules account)
  where
  silence = Bytes.replicate 320 0
  checkAudio resampler = fmap void (resample resampler silence True)

withNotifications :: Client -> Gateway -> AccountStore -> Call -> Report -> (Maybe Messages -> IO (Result a)) -> IO (Result a)
withNotifications client smsGate store call output action
  | not (incomingSms account) = action Nothing
  | otherwise = withMessages (messageRules wording) output sms events
  where
    account = callAccount call
    wording = callWording call
    path = Text.unpack (eventsFile account)
    sms = accountSMS (gatewayRules smsGate) (addressed smsGate (mobile account)) (rawSend client) store
    events messages = withAccountEvents (eventRules wording) output messages path store (action (Just messages))

type IncomingHandler = Call -> Services -> Maybe Messages -> CallHandler
type OwnerHandler = Call -> Services -> CallHandler

-- The report for each kind of call ("owner", "public"): per account it also meters usage.
withHandlers :: CallRules -> Maybe Mail -> AccountStore -> Reports -> (IncomingHandler -> OwnerHandler -> IO (Result ())) -> IO (Result ())
withHandlers calling mail store reports action = resources >>= run
  where
    output role = meterReport (logWording calling) store (callKind role) (reportEvent reports)
    native = telephonyTemplate calling
    pauseMicros = secondsToMicros (dialTimeoutSeconds native + pauseSeconds calling)
    registry = newRegistry (socketRules calling) pauseMicros
    resources = (,,) <$> registry <*> registry <*> newHandoffs (telephonyRules native)
    observe role = observeCall role reports (output role) (accountStoreId store)
    run (ownerRegistry, publicRegistry, handoffs) = action incoming owner
      where
        incoming latest services messages = incomingSession latest public (output ScreenedCall) publicRegistry handoffs
          where public = IncomingServices (lookupPublicCaller services) messages (observe ScreenedCall)
        owner latest services = ownerSession latest bound (observe OwnerCall) ownerRegistry handoffs
          where bound = services {ownerMail = (\service -> ownerMailTools service store latest) <$> mail}

checkAccounts :: Settings -> Database -> Map Text Subscriber -> IO (Result ())
checkAccounts shared database accounts = runExceptT (except configured >>= validate)
  where
    configured = serviceRules shared <* parseCallRules shared
    validate rules = lift newClient >>= ExceptT . checkAll rules
    checkAll rules client = Effects.runAll (check client rules) (Map.toList accounts)
    check client rules (ident, sub) = checkConfigured client (AccountStore database ident) rules (subscriberConfig sub)

data AccountCalls = AccountCalls {ownerCall :: CallHandler, publicCall :: Maybe CallHandler}

runAccounts :: Settings -> Database -> Map Text Subscriber -> IO (Result ())
runAccounts shared database accounts = runExceptT (except configured >>= ExceptT . start)
  where
    configured = (,,,,) <$> serverRules shared <*> parseCallRules shared <*> mailConfig shared <*> serviceRules shared <*> gateway shared
    start parsed@(server, _, _, _, _) = withLogging (logFile server) (\output -> withTrace (saveTrace database (traceDays server)) output (withShutdown . open parsed))
    open (server, calling, mailing, rules, smsGate) reports = ((,) <$> newOutboundCalls <*> newClient) >>= serveWith
      where
        output = reportEvent reports
        entry = accountIngress calling current
        callFor ident = fmap (accountCall calling) <$> currentAccount current ident
        address = Text.pack (listenHost server <> ":" <> ownerListen server)
        serveWith (calls, client) = withMail client mailing database output place callFor contacts (register calls client)
          where
            place = placeOutboundCall reports calls address
            contacts = emailContactSearch rules client
        register calls client mail = withAccounts client mail database calling smsGate reports handler (Map.toList accounts) Map.empty startServer
          where
            handler = accountCallHandler client rules calling current output
            startServer = startAccounts mail server database calling reports handler entry calls
    values = Map.restrictKeys (settingsValues shared) (Set.fromList infrastructure)
    current = (>>= accountSettings (settingsGlobal shared) values) <$> readAccounts database

type Subscribers = IO (Result (Map Text Subscriber))

type AccountHandler = AccountStore -> CallRole -> OwnerHandler -> CallHandler

-- Startup accounts retain their media registries. Every call opens services from the current account settings.
withAccounts :: Client -> Maybe Mail -> Database -> CallRules -> Gateway -> Reports -> AccountHandler -> [(Text, Subscriber)] -> Map Text AccountCalls -> (Map Text AccountCalls -> IO (Result ())) -> IO (Result ())
withAccounts _ _ _ _ _ _ _ [] prepared action = action prepared
withAccounts client mail database calling smsGate reports handler ((ident, sub) : rest) prepared action =
  withNotifications client smsGate store (accountCall calling account) (reportEvent reports) handlers
  where
    account = subscriberConfig sub
    store = AccountStore database ident
    handlers messages = withHandlers calling mail store reports (register messages)
    register messages incoming owner = withAccounts client mail database calling smsGate reports handler rest updated action
      where
        updated = Map.insert ident (AccountCalls (handler store OwnerCall owner) public) prepared
        public | screening account = Just (handler store ScreenedCall answer)
               | otherwise = Nothing
        answer latest services = incoming latest services messages

accountCallHandler :: Client -> ServiceRules -> CallRules -> Subscribers -> Report -> AccountHandler
accountCallHandler client rules calling current output store role answer = meteredCall (logWording calling) store (callKind role) output serveCall
  where
    serveCall ident socket = runExceptT (ExceptT account >>= ExceptT . open)
      where
        account = currentAccount current (accountStoreId store)
        meter service = recordApi output store (ApiUsage service (Just ident) 0 0)
        open latest = withServices client store meter rules latest (\services -> answer (accountCall calling latest) services ident socket)

currentAccount :: Subscribers -> Text -> IO (Result AccountConfig)
currentAccount current ident = (>>= find) <$> current
  where
    find accounts = maybe rejected (Right . subscriberConfig) (Map.lookup ident accounts)
    rejected = Left (failure "account_call_not_permitted")

startAccounts :: Maybe Mail -> ServerRules -> Database -> CallRules -> Reports -> AccountHandler -> AccountIngress -> OutboundCalls -> Map Text AccountCalls -> IO (Result ())
startAccounts mail server database calling reports handler ingress calls accounts = serveReported output configured
  where
    output = reportEvent reports
    owner ident socket = claimOutbound calls ident >>= \outbound -> fromMaybe inboundOwner outbound ident socket
    inboundOwner = dispatchAccount ingress True (Just . selectOwner)
    selectOwner ident = maybe (newCaller ident) ownerCall (Map.lookup ident accounts)
    incoming = dispatchAccount ingress False (\ident -> Map.lookup ident accounts >>= publicCall)
    newCaller ident = handler store OwnerCall answer
      where
        store = AccountStore database ident
        answer latest services callId socket = withHandlers calling mail store reports useOwner
          where useOwner _ answerCall = answerCall latest services callId socket
    -- The screening port opens only when some account screens its calls.
    screenPort | any (isJust . publicCall) (Map.elems accounts) = Just (incomingListen server)
               | otherwise = Nothing
    configured = ServerConfig (listenHost server) (ownerListen server) screenPort (Just (homeListen server))
      (connections server) owner incoming (accountAGI ingress) (socketRules calling) report
    report issue = output "call_failed" ["error" .= failureCode issue]

dispatchAccount :: AccountIngress -> Bool -> (Text -> Maybe CallHandler) -> CallHandler
dispatchAccount ingress owner select ident socket = runExceptT (identify >>= except . lookupCall >>= ExceptT . run)
  where
    identify = ExceptT (identifyAccount ingress owner ident)
    lookupCall = orFailure "account_call_not_permitted" . select
    run call = call ident socket

serveReported :: Report -> ServerConfig -> IO (Result ())
serveReported output config = output "server_started" [] *> finally (serve config) (output "server_stopped" [])

withShutdown :: IO (Result ()) -> IO (Result ())
withShutdown action = newEmptyTMVarIO >>= install
  where
    install stopped = withSignal sigTERM (withSignal sigINT (raceSame action await))
      where
        signal = Catch (atomically (void (tryPutTMVar stopped ())))
        await = Right <$> atomically (takeTMVar stopped)
        withSignal name run = bracket (installHandler name signal Nothing) (\old -> installHandler name old Nothing) (const run)
