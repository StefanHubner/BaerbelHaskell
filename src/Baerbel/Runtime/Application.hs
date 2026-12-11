module Baerbel.Runtime.Application (checkAccounts, runAccounts) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Accounts (AccountConfig(pinHash, ownerNotes, incomingSms, eventsFile, mobile, screening), Subscriber(..), accountSettings, infrastructure)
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
import Baerbel.Runtime.Pin ( parsePinHash )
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
import Baerbel.Runtime.Trace (withTrace)
import Baerbel.Runtime.Usage (meterReport, meteredCall)
import Baerbel.Runtime.Speech ( withResampler, resample )
import Baerbel.Core.Telephony (dialTimeoutSeconds, telephonyRules)
import Baerbel.Runtime.Telephony.Handoff (newHandoffs)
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
import qualified Baerbel.Runtime.Effects as Effects (runAll)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.Text as Text ( null, pack, unpack )

checkConfigured :: Client -> AccountStore -> ServiceRules -> AccountConfig -> IO (Result ())
checkConfigured client store rules account = runExceptT (ExceptT (checkNative account) >> ExceptT (checkServices client store rules account))

checkNative :: AccountConfig -> IO (Result ())
checkNative account = runExceptT (except pinValid >> ExceptT (withVAD 2 checkSpeech))
  where
  pin = pinHash account
  pinValid
    | Text.null pin = Right ()
    | otherwise = void (parsePinHash pin)
  silence = Bytes.replicate 320 0
  checkSpeech vad = runExceptT (ExceptT (isSpeech vad 8000 silence) >> ExceptT (withResampler 8000 24000 checkAudio))
  checkAudio resampler = runExceptT (ExceptT (resample resampler silence True) >> ExceptT (checkEncoder account))

checkEncoder :: AccountConfig -> IO (Result ())
checkEncoder account
  | not (ownerNotes account) = pure (Right ())
  | otherwise = do
      found <- findExecutable "ffmpeg"
      pure (maybe (Left (failure "note_encoder_unavailable")) (const (Right ())) found)

withNotifications :: Client -> Gateway -> AccountStore -> Call -> Report -> (Maybe Messages -> IO (Result a)) -> IO (Result a)
withNotifications client smsGate store call output action
  | not (incomingSms account) = action Nothing
  | otherwise = do
    let events messages = withAccountEvents (eventRules wording) output messages (Text.unpack (eventsFile account)) store (action (Just messages))
        messageService sms = withMessages (messageRules wording) output sms events
    messageService (accountSMS (gatewayRules smsGate) (addressed smsGate (mobile account)) (rawSend client) store)
  where
  account = callAccount call
  wording = callWording call

type IncomingHandler = Call -> Services -> Maybe Messages -> CallHandler
type OwnerHandler = Call -> Services -> CallHandler

-- The report for each kind of call ("owner", "public"): per account it also meters usage.
withHandlers :: CallRules -> (Text -> Report) -> (IncomingHandler -> OwnerHandler -> IO (Result ())) -> IO (Result ())
withHandlers calling output action = do
  let native = telephonyTemplate calling
      pauseMicros = secondsToMicros (dialTimeoutSeconds native + pauseSeconds calling)
  ownerRegistry <- newRegistry (socketRules calling) pauseMicros
  publicRegistry <- newRegistry (socketRules calling) pauseMicros
  handoffs <- newHandoffs (telephonyRules native)
  let incoming latest services messages = incomingSession latest public (output "public") publicRegistry handoffs
        where public = IncomingServices (lookupPublicCaller services) messages
      owner latest services = ownerSession latest services (output "owner") ownerRegistry handoffs
  action incoming owner

checkAccounts :: Settings -> Database -> Map Text Subscriber -> IO (Result ())
checkAccounts shared database accounts = runExceptT $ do
  rules <- except (serviceRules shared)
  _ <- except (parseCallRules shared)
  client <- lift newClient
  ExceptT (Effects.runAll (check client rules) (Map.toList accounts))
  where check client rules (ident, sub) = checkConfigured client (AccountStore database ident) rules (subscriberConfig sub)

data AccountCalls = AccountCalls {ownerCall :: CallHandler, publicCall :: Maybe CallHandler}

runAccounts :: Settings -> Database -> Map Text Subscriber -> IO (Result ())
runAccounts shared database accounts = runExceptT (except configured >>= ExceptT . start)
  where
    configured = (,,,,) <$> serverRules shared <*> parseCallRules shared <*> mailConfig shared <*> serviceRules shared <*> gateway shared
    start parsed@(server, _, _, _, _) = withLogging (logFile server) (\output -> withTrace database (traceDays server) output (withShutdown . open parsed))
    open (server, calling, mailing, rules, smsGate) output = do
      calls <- newOutboundCalls
      client <- newClient
      let entry = accountIngress calling accounts current
          place = placeOutboundCall output calls (Text.pack (listenHost server <> ":" <> ownerListen server))
          serveAccounts = startAccounts client server database rules calling current output entry calls
          callFor ident = fmap (accountCall calling) <$> currentAccount current ident
      withMail client mailing database output place callFor (emailContactSearch rules client) $ \mail ->
        withAccounts client mail database rules calling smsGate current output (Map.toList accounts) Map.empty serveAccounts
    values = Map.restrictKeys (settingsValues shared) (Set.fromList infrastructure)
    current = (>>= accountSettings (settingsGlobal shared) values) <$> readAccounts database

type Subscribers = IO (Result (Map Text Subscriber))

withAccounts :: Client -> Maybe Mail -> Database -> ServiceRules -> CallRules -> Gateway -> Subscribers -> Report -> [(Text, Subscriber)] -> Map Text AccountCalls -> (Map Text AccountCalls -> IO (Result ())) -> IO (Result ())
withAccounts _ _ _ _ _ _ _ _ [] prepared action = action prepared
withAccounts client mail database rules calling smsGate current output ((ident, sub) : rest) prepared action =
  withNotifications client smsGate store (accountCall calling account) output handlers
  where
    account = subscriberConfig sub
    store = AccountStore database ident
    handlers messages = withHandlers calling (\kind -> meterReport (logWording calling) store kind output) (register messages)
    timed kind = meteredCall (logWording calling) store kind output
    register messages incoming owner = withAccounts client mail database rules calling smsGate current output rest updated action
      where
      ownerWithMail latest services = owner latest services {ownerMail = fmap (`ownerMailTools` store) mail}
      calls = AccountCalls (timed "owner" (fresh ownerWithMail)) (timed "public" <$> publicHandler (fresh (\latest services -> incoming latest services messages)))
      updated = Map.insert ident calls prepared
    fresh use callId socket = runExceptT $ do
      latest <- ExceptT (currentAccount current ident)
      ExceptT (withServices client store rules latest (\services -> use (accountCall calling latest) services callId socket))
    publicHandler incoming
      | screening account = Just incoming
      | otherwise = Nothing

currentAccount :: Subscribers -> Text -> IO (Result AccountConfig)
currentAccount current ident = (>>= find) <$> current
  where
    find accounts = maybe rejected (Right . subscriberConfig) (Map.lookup ident accounts)
    rejected = Left (failure "account_call_not_permitted")

startAccounts :: Client -> ServerRules -> Database -> ServiceRules -> CallRules -> Subscribers -> Report -> AccountIngress -> OutboundCalls -> Map Text AccountCalls -> IO (Result ())
startAccounts client server database rules calling current output ingress calls accounts = serveReported output configured
  where
    owner ident socket = do
      outbound <- claimOutbound calls ident
      let handler = fromMaybe inboundOwner outbound
      handler ident socket
    inboundOwner = dispatchAccount ingress True (\ident -> maybe (Just (newCaller ident)) (Just . ownerCall) (Map.lookup ident accounts))
    incoming = dispatchAccount ingress False (\ident -> Map.lookup ident accounts >>= publicCall)
    newCaller ident = meteredCall (logWording calling) store "owner" output $ \callId socket -> runExceptT $ do
      account <- ExceptT (currentAccount current ident)
      let open services = withHandlers calling (\kind -> meterReport (logWording calling) store kind output) (\_ answer -> answer (accountCall calling account) services callId socket)
      ExceptT (withServices client store rules account open)
      where store = AccountStore database ident
    -- The screening port opens only when some account screens its calls.
    screenPort | any (isJust . publicCall) (Map.elems accounts) = Just (incomingListen server)
               | otherwise = Nothing
    configured = ServerConfig (listenHost server) (ownerListen server) screenPort (Just (homeListen server))
      (connections server) owner incoming (accountAGI ingress) (socketRules calling) report
    report issue = output "call_failed" ["error" .= failureCode issue]

dispatchAccount :: AccountIngress -> Bool -> (Text -> Maybe CallHandler) -> CallHandler
dispatchAccount ingress owner select ident socket = runExceptT $ do
  key <- ExceptT (identifyAccount ingress owner ident)
  call <- except (orFailure "account_call_not_permitted" (select key))
  ExceptT (call ident socket)

serveReported :: Report -> ServerConfig -> IO (Result ())
serveReported output config = do
  output "server_started" []
  serve config `finally` output "server_stopped" []

withShutdown :: IO (Result ()) -> IO (Result ())
withShutdown action = do
  stopped <- newEmptyTMVarIO
  let handler = Catch (atomically (voidTry stopped))
      await = atomically (takeTMVar stopped) >> pure (Right ())
      run = fmap (either id id) (race action await)
  bracket (installHandler sigTERM handler Nothing) (\old -> installHandler sigTERM old Nothing) $ \_ ->
    bracket (installHandler sigINT handler Nothing) (\old -> installHandler sigINT old Nothing) (const run)
  where voidTry value = void (tryPutTMVar value ())
