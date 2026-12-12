{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Server
  ( ServerConfig(..), CallHandler, serve, socketMedia, runListener
  ) where

import Baerbel.Core.AudioMetrics ( AudioDelivery(Delivered) )
import Baerbel.Runtime.Port.AudioSocket
    ( SocketRules(..),
      boundedWritePacket,
      Packet(..),
      PacketKind(..),
      readCallId,
      readPacket,
      readPacketOrEOF )
import Baerbel.Runtime.Concurrent ( raceWorkers )
import Baerbel.Runtime.Error ( Failure, Result, failure )
import Baerbel.Runtime.Port.Media (Media(..))
import Control.Concurrent
    ( ThreadId,
      forkIOWithUnmask,
      killThread,
      newEmptyMVar,
      putMVar,
      takeMVar )
import Control.Concurrent.STM
    ( atomically,
      check,
      TVar,
      newTVarIO,
      readTVar,
      readTVarIO,
      modifyTVar' )
import Control.Exception ( bracket, finally, mask )
import Data.Aeson ( Value )
import Data.ByteString ( ByteString )
import Data.Text ( Text )
import Network.Socket
    ( defaultHints,
      openSocket,
      withSocketsDo,
      setSocketOption,
      accept,
      bind,
      listen,
      close,
      AddrInfo(addrSocketType, addrAddress),
      getAddrInfo,
      HostName,
      ServiceName,
      SocketOption(ReuseAddr),
      Socket,
      SocketType(Stream) )
import qualified Baerbel.Runtime.Effects as Effects (attempt, within)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.Set as Set
    ( Set, delete, empty, insert, null, size )

type CallHandler = Text -> Socket -> IO (Result ())

data ServerConfig = ServerConfig
  { serverHost :: HostName, ownerPort :: ServiceName
  , incomingPort :: Maybe ServiceName, homePort :: Maybe ServiceName
  , connectionLimit :: Int, ownerHandler :: CallHandler
  , incomingHandler :: CallHandler, homeHandler :: Socket -> IO (Result ())
  , serverSocketRules :: SocketRules, reportFailure :: Failure -> IO ()
  }

serve :: ServerConfig -> IO (Result ())
serve cfg = withSocketsDo (raceWorkers listeners)
  where
    owner = runListener cfg (ownerPort cfg) (identified (serverSocketRules cfg) (ownerHandler cfg))
    incoming = maybe [] (\port -> [runListener cfg port (identified (serverSocketRules cfg) (incomingHandler cfg))]) (incomingPort cfg)
    home = maybe [] (\port -> [runListener cfg port (homeHandler cfg)]) (homePort cfg)
    listeners = owner : incoming ++ home

identified :: SocketRules -> CallHandler -> Socket -> IO (Result ())
identified rules handler client = runExceptT (ExceptT packet >>= except . readCallId >>= ExceptT . (`handler` client))
  where
    deadline = failure "audiosocket_identity_timeout"
    packet = Effects.within deadline (socketIdentityMicros rules) (readPacket client)

runListener :: ServerConfig -> ServiceName -> (Socket -> IO (Result ())) -> IO (Result ())
runListener cfg port handler = Effects.attempt "listener_failed" (openListener cfg port handler)

openListener :: ServerConfig -> ServiceName -> (Socket -> IO (Result ())) -> IO (Result ())
openListener cfg port handler = getAddrInfo (Just hints) (Just (serverHost cfg)) (Just port) >>= open
  where
    hints = defaultHints {addrSocketType = Stream}
    open [] = pure (Left (failure "listener_address_unavailable"))
    open (address : _) = bracket (openSocket address) close (runAccept cfg address handler)

runAccept :: ServerConfig -> AddrInfo -> (Socket -> IO (Result ())) -> Socket -> IO (Result ())
runAccept cfg address handler listener = setup *> newTVarIO Set.empty >>= serveChildren
  where
    setup = setSocketOption listener ReuseAddr 1 *> bind listener (addrAddress address) *> listen listener (connectionLimit cfg)
    serveChildren children = acceptLoop cfg handler listener children `finally` stopChildren children

stopChildren :: TVar (Set.Set ThreadId) -> IO ()
stopChildren children = (readTVarIO children >>= mapM_ killThread) *> atomically drained
  where drained = readTVar children >>= check . Set.null

acceptLoop :: ServerConfig -> (Socket -> IO (Result ())) -> Socket -> TVar (Set.Set ThreadId) -> IO (Result ())
acceptLoop cfg handler listener children = mask $ \restore ->
  (restore (accept listener) >>= admit . fst) *> restore (acceptLoop cfg handler listener children)
  where
    admit client = readTVarIO children >>= dispatch
      where
        dispatch active
          | Set.size active >= connectionLimit cfg = close client
          | otherwise = startChild cfg handler client children

startChild :: ServerConfig -> (Socket -> IO (Result ())) -> Socket -> TVar (Set.Set ThreadId) -> IO ()
startChild cfg handler client children = newEmptyMVar >>= start
  where
    start gate = forkIOWithUnmask (\unmask -> takeMVar gate >>= run (unmask action)) >>= register gate
    action = handleClient cfg handler client
    run work ident = finally (finally work (close client)) (update (Set.delete ident))
    register gate ident = update (Set.insert ident) *> putMVar gate ident
    update = atomically . modifyTVar' children

handleClient :: ServerConfig -> (Socket -> IO (Result ())) -> Socket -> IO ()
handleClient cfg handler client = Effects.attempt "call_transport_failed" (handler client) >>= either (reportFailure cfg) pure

socketMedia :: SocketRules -> Socket -> (Value -> IO ()) -> Media
socketMedia rules client observer = Media
  { receiveAudio = readAudio client
  , sendAudio = fmap (fmap (const Delivered)) . boundedWritePacket rules client . Packet Audio
  , finishCall = boundedWritePacket rules client (Packet Hangup mempty)
  , observeEvent = observer
  , muteInput = pure False
  , beforeTool = \_ _ -> pure (Right ())
  , installControls = const (pure ())
  , afterTool = \_ _ -> pure ()
  , mediaPaused = pure False
  , mediaEpoch = pure 0, progressSuppressed = pure False
  }

readAudio :: Socket -> IO (Result (Maybe ByteString))
readAudio client = readPacketOrEOF client >>= either (pure . Left) audio
  where
    audio Nothing = pure (Right Nothing)
    audio (Just (Packet Hangup _)) = pure (Right Nothing)
    audio (Just (Packet Audio bytes)) = pure (Right (Just bytes))
    audio (Just (Packet Dtmf _)) = readAudio client
    audio _ = pure (Left (failure "unexpected_audiosocket_packet"))
