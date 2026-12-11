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
identified rules handler client = runExceptT $ do
  packet <- ExceptT (Effects.within (failure "audiosocket_identity_timeout") (socketIdentityMicros rules) (readPacket client))
  identity <- except (readCallId packet)
  ExceptT (handler identity client)

runListener :: ServerConfig -> ServiceName -> (Socket -> IO (Result ())) -> IO (Result ())
runListener cfg port handler = Effects.attempt "listener_failed" (openListener cfg port handler)

openListener :: ServerConfig -> ServiceName -> (Socket -> IO (Result ())) -> IO (Result ())
openListener cfg port handler = do
  let hints = defaultHints { addrSocketType = Stream }
  addresses <- getAddrInfo (Just hints) (Just (serverHost cfg)) (Just port)
  case addresses of
    [] -> pure (Left (failure "listener_address_unavailable"))
    address : _ -> bracket (openSocket address) close (runAccept cfg address handler)

runAccept :: ServerConfig -> AddrInfo -> (Socket -> IO (Result ())) -> Socket -> IO (Result ())
runAccept cfg address handler listener = do
  setSocketOption listener ReuseAddr 1
  bind listener (addrAddress address)
  listen listener (connectionLimit cfg)
  children <- newTVarIO Set.empty
  finally (acceptLoop cfg handler listener children) (stopChildren children)

stopChildren :: TVar (Set.Set ThreadId) -> IO ()
stopChildren children = do
  active <- readTVarIO children
  mapM_ killThread active
  atomically (readTVar children >>= check . Set.null)

acceptLoop :: ServerConfig -> (Socket -> IO (Result ())) -> Socket -> TVar (Set.Set ThreadId) -> IO (Result ())
acceptLoop cfg handler listener children = mask $ \restore -> do
  (client, _) <- restore (accept listener)
  count <- Set.size <$> readTVarIO children
  admit count client
  restore (acceptLoop cfg handler listener children)
  where
    admit count client
      | count >= connectionLimit cfg = close client
      | otherwise = startChild cfg handler client children

startChild :: ServerConfig -> (Socket -> IO (Result ())) -> Socket -> TVar (Set.Set ThreadId) -> IO ()
startChild cfg handler client children = do
  gate <- newEmptyMVar
  tid <- forkIOWithUnmask $ \unmask -> do
    ident <- takeMVar gate
    let remove = atomically (modifyTVar' children (Set.delete ident))
    finally (finally (unmask (handleClient cfg handler client)) (close client)) remove
  atomically (modifyTVar' children (Set.insert tid))
  putMVar gate tid

handleClient :: ServerConfig -> (Socket -> IO (Result ())) -> Socket -> IO ()
handleClient cfg handler client = do
  result <- Effects.attempt "call_transport_failed" (handler client)
  either (reportFailure cfg) (const (pure ())) result

socketMedia :: SocketRules -> Socket -> (ByteString -> IO ()) -> (Value -> IO ()) -> Media
socketMedia rules client keypad observer = Media
  { receiveAudio = readAudio client keypad
  , sendAudio = fmap (fmap (const Delivered)) . boundedWritePacket rules client . Packet Audio
  , finishCall = boundedWritePacket rules client (Packet Hangup mempty)
  , observeEvent = observer
  , muteInput = pure False
  , beforeTool = \_ _ -> pure (Right ())
  , installControls = const (pure ())
  , observeInputAudio = const (pure ())
  , afterTool = \_ _ -> pure ()
  , mediaPaused = pure False
  , mediaEpoch = pure 0, progressSuppressed = pure False
  }

readAudio :: Socket -> (ByteString -> IO ()) -> IO (Result (Maybe ByteString))
readAudio client keypad = do
  packet <- readPacketOrEOF client
  case packet of
    Left err -> pure (Left err)
    Right Nothing -> pure (Right Nothing)
    Right (Just (Packet Hangup _)) -> pure (Right Nothing)
    Right (Just (Packet Audio bytes)) -> pure (Right (Just bytes))
    Right (Just (Packet Dtmf digit)) -> keypad digit >> readAudio client keypad
    Right _ -> pure (Left (failure "unexpected_audiosocket_packet"))
