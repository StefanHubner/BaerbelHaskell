{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Port.AMI
  ( module Core, AMI(..), connectAMI, startAMI, checkVariable, setVariables, redirect, getVariable, hangup ) where

import Baerbel.Core.Error ( Failure(..), Result, failure )
import Baerbel.Runtime.Concurrent ( stateMVar, updateMVar )
import Baerbel.Runtime.Effects (Run, attempt, within)
import Control.Monad (unless, void)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.ByteString ( ByteString )
import Data.Maybe (isNothing)
import Data.Text ( Text )
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Network.Socket.ByteString as N
import qualified Data.Text as T
import Baerbel.Runtime.Error ( ioResult )
import Control.Concurrent
    ( MVar, modifyMVar_, newEmptyMVar, newMVar, takeMVar, tryPutMVar )
import Control.Concurrent.Async ( Async, async, cancel )
import Control.Exception ( bracketOnError, finally, onException )
import Data.Map.Strict ( Map )
import Network.Socket
    ( Socket,
      Family(AF_INET),
      SocketType(Stream),
      SockAddr(SockAddrInet),
      close,
      connect,
      defaultProtocol,
      socket,
      tupleToHostAddress )
import Baerbel.Core.AMI as Core
    ( Channel(..),
      Message(..),
      AMIRules(..),
      field,
      variable,
      parseMessage,
      addLine,
      addVariable,
      validField,
      encodeAction,
      actionResponse,
      ownerChannel,
      ownerMatch,
      incomingChannel,
      incomingMatch,
      incomingName,
      selectChannel )

data AMI = AMI
  { amiAction :: Text -> [(Text, Text)] -> Maybe Text -> IO (Result [Message])
  , amiClose :: IO ()
  }

data Pending = Pending
  { pendingComplete :: Maybe Text
  , pendingEvents :: [Message]
  , pendingResult :: MVar (Result [Message])
  }

type Requests = MVar (Map Text Pending)

readDelimited :: Socket -> ByteString -> Int -> IO (Result ByteString)
readDelimited connection delimiter limit = readNext connection delimiter limit [] B.empty 0

readNext :: Socket -> ByteString -> Int -> [ByteString] -> ByteString -> Int -> IO (Result ByteString)
readNext connection delimiter limit chunks ending size
  | ending == delimiter = pure (Right (B.concat (reverse chunks)))
  | size >= limit = pure (Left (failure "ami_event_limit"))
  | otherwise = N.recv connection 1 >>= consume
  where
    consume byte
      | B.null byte = pure (Left (failure "ami_disconnected"))
      | otherwise = readNext connection delimiter limit (byte : chunks) next (size + 1)
      where next = B.takeEnd (B.length delimiter) (ending <> byte)

readMessage :: AMIRules -> Socket -> IO (Result Message)
readMessage rules connection = fmap parseMessage <$> attempt "ami_disconnected" readRaw
  where
    bound = amiMessageBytes rules + 4
    readRaw = readDelimited connection "\r\n\r\n" bound

data ActionProgress = ActionPending Pending | ActionFinished (Result [Message])

advance :: AMIRules -> Message -> Pending -> ActionProgress
advance rules message pending = case actionResponse rules (pendingComplete pending) (pendingEvents pending) message of
  Left problem -> ActionFinished (Left problem)
  Right (Just result) -> ActionFinished (Right result)
  Right Nothing -> ActionPending (appendEvent message pending)

appendEvent :: Message -> Pending -> Pending
appendEvent message pending
  | isNothing (pendingComplete pending) || T.null (field "Event" message) = pending
  | otherwise = pending { pendingEvents = message : pendingEvents pending }

finish :: Pending -> Result [Message] -> IO ()
finish pending result = void (tryPutMVar (pendingResult pending) result)

notify :: AMIRules -> Message -> Map Text Pending -> (Map Text Pending, Maybe (Pending, Result [Message]))
notify rules message pending = case M.lookup identifier pending of
  Nothing -> (pending, Nothing)
  Just requestValue -> case advance rules message requestValue of
    ActionPending value -> (M.insert identifier value pending, Nothing)
    ActionFinished result -> (M.delete identifier pending, Just (requestValue, result))
  where identifier = field "ActionID" message

disconnect :: Requests -> IO ()
disconnect requests = modifyMVar_ requests clear
  where
    clear :: Map Text Pending -> IO (Map Text Pending)
    clear pending = mapM_ failRequest (M.elems pending) >> pure M.empty
    failRequest :: Pending -> IO ()
    failRequest pending = finish pending (Left (failure "ami_disconnected"))

readEvents :: AMIRules -> Socket -> Requests -> (Message -> IO ()) -> IO ()
readEvents rules connection requests observe = loop `finally` closed
  where
    loop :: IO ()
    loop = readMessage rules connection >>= receive
    receive :: Result Message -> IO ()
    receive (Left _) = pure ()
    receive (Right message) = modifyMVar_ requests (update message) *> publish *> loop
      where publish = unless (T.null (field "Event" message)) (observe message)
    update :: Message -> Map Text Pending -> IO (Map Text Pending)
    update message pending = updated <$ mapM_ (uncurry finish) completed
      where (updated, completed) = notify rules message pending

    closed :: IO ()
    closed = disconnect requests >> observe (Message (M.singleton "Event" "AMIConnectionClosed") M.empty)

request :: AMIRules -> Socket -> Requests -> MVar Int -> Text -> [(Text, Text)] -> Maybe Text -> IO (Result [Message])
request rules connection requests sequenceId action fields complete = stateMVar sequenceId nextId >>= send
  where
    send identifier = either (pure . Left) transmit (encodeAction rules action identifier fields)
      where transmit = submit rules connection requests identifier complete

    nextId :: Int -> (Int, Text)
    nextId current = (current + 1, T.pack (show current))

submit :: AMIRules -> Socket -> Requests -> Text -> Maybe Text -> ByteString -> IO (Result [Message])
submit rules connection requests identifier complete payload = newEmptyMVar >>= register
  where
    register result = updateMVar requests (M.insert identifier entry) *> finally (sendWait result) remove
      where entry = Pending complete [] result
    uncertain = Failure "ami_action_outcome_unknown" True
    write = ioResult "ami_action_outcome_unknown" (N.sendAll connection payload)
    send = within uncertain (amiWriteMicros rules) write
    sendWait result = runExceptT (ExceptT send *> ExceptT (await result))
    await result = within uncertain (amiActionMicros rules) (takeMVar result)
    remove = updateMVar requests (M.delete identifier)

openSocket :: AMIRules -> IO Socket
openSocket rules = bracketOnError create close establish
  where
    create :: IO Socket
    create = socket AF_INET Stream defaultProtocol
    establish :: Socket -> IO Socket
    establish connection = connection <$ connect connection address
    address = SockAddrInet (fromIntegral (amiPort rules)) (tupleToHostAddress (127, 0, 0, 1))

closeAMI :: Socket -> Async () -> IO ()
closeAMI connection reader = cancel reader *> void (ioResult "ami_disconnected" (close connection))

startAMI :: AMIRules -> Socket -> Text -> Text -> (Message -> IO ()) -> IO (Result AMI)
startAMI rules connection username password observe = controls >>= uncurry start >>= login
  where
    controls = (,) <$> newMVar M.empty <*> newMVar 1
    start requests sequenceId = client <$> async (readEvents rules connection requests observe)
      where client reader = AMI (request rules connection requests sequenceId) (closeAMI connection reader)
    fields = [("Username", username), ("Secret", password), ("Events", "on")]
    login client = (amiAction client "Login" fields Nothing `onException` amiClose client) >>= signedIn
      where
        signedIn (Left problem) = Left problem <$ amiClose client
        signedIn (Right _) = pure (Right client)

connectAMI :: AMIRules -> Text -> Text -> (Message -> IO ()) -> IO (Result AMI)
connectAMI rules username password observe = within deadline (amiConnectMicros rules) open >>= either (pure . Left) verify
  where
    deadline = failure "ami_connection_timeout"
    open = ioResult "ami_disconnected" (openSocket rules)
    verify connection = (banner >>= accept) `onException` close connection
      where
        bound = amiMessageBytes rules + 1
        readBanner = attempt "ami_disconnected" (readDelimited connection "\n" bound)
        invalid = failure "ami_invalid_banner"
        banner = within invalid (amiBannerMicros rules) readBanner
        accept (Right bytes) | B.isPrefixOf "Asterisk Call Manager/" bytes = startAMI rules connection username password observe
        accept _ = Left invalid <$ close connection

checkVariable :: AMI -> Channel -> (Text, Text) -> Run ()
checkVariable ami channel (name, expected) = ExceptT (getVariable ami channel name) >>= verify
  where verify actual = unless (actual == expected) (except (Left (failure "owner_call_required")))

setVariables :: AMI -> Channel -> [(Text, Text)] -> IO (Result ())
setVariables ami channel variables = runExceptT (mapM_ set variables)
  where
    set :: (Text, Text) -> Run ()
    set (key, value) = void (ExceptT (amiAction ami "Setvar" [("Channel", channelName channel), ("Variable", key), ("Value", value)] Nothing))

redirect :: AMI -> Channel -> Text -> IO (Result ())
redirect ami channel context = fmap void action
  where
    action :: IO (Result [Message])
    action = amiAction ami "Redirect" [("Channel", channelName channel), ("Context", context), ("Exten", "s"), ("Priority", "1")] Nothing

getVariable :: AMI -> Channel -> Text -> IO (Result Text)
getVariable ami channel name = fmap (fmap readValue) action
  where
    action :: IO (Result [Message])
    action = amiAction ami "Getvar" [("Channel", channelName channel), ("Variable", name)] Nothing
    readValue :: [Message] -> Text
    readValue [] = ""
    readValue (message : _) = field "Value" message

hangup :: AMI -> Channel -> Text -> IO (Result ())
hangup ami channel cause = fmap void action
  where
    action :: IO (Result [Message])
    action = amiAction ami "Hangup" [("Channel", channelName channel), ("Cause", cause)] Nothing
