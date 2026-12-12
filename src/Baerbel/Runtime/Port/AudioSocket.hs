{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Port.AudioSocket
  ( module Core, boundedWritePacket, readPacket, readPacketOrEOF, readFrame, writePacket, readExact ) where

import Baerbel.Core.Error (failure, orFailure, Result)
import Baerbel.Runtime.Effects (attempt, within)
import Baerbel.Runtime.Error ( ioResult )
import Data.ByteString ( ByteString )
import Network.Socket ( Socket )
import Baerbel.Core.AudioSocket as Core
    ( Packet(..),
      PacketKind(..),
      SocketRules(..),
      frameBytes,
      frameMicros,
      kindByte,
      parseKind,
      validateSize,
      encodePacket,
      parseHeader,
      decodePacket,
      uuidText,
      renderUuid,
      readCallId )
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.ByteString as B ( concat, length, null )
import qualified Network.Socket.ByteString as N ( recv, sendAll )

readExact :: Socket -> Int -> IO (Result ByteString)
readExact = receiveBytes . N.recv

receiveBytes :: (Int -> IO ByteString) -> Int -> IO (Result ByteString)
receiveBytes receive size = go size []
  where
    go 0 chunks = pure (Right (B.concat (reverse chunks)))
    go remaining chunks = receive remaining >>= more
      where
        more chunk
          | B.null chunk = pure (Left (failure "audiosocket_incomplete_read"))
          | otherwise = go (remaining - B.length chunk) (chunk : chunks)

readPacket :: Socket -> IO (Result Packet)
readPacket socket = fmap (>>= requirePacket) (readPacketOrEOF socket)
  where requirePacket = orFailure "audiosocket_incomplete_read"

readPacketOrEOF :: Socket -> IO (Result (Maybe Packet))
readPacketOrEOF = readFrame . N.recv

readFrame :: (Int -> IO ByteString) -> IO (Result (Maybe Packet))
readFrame receive = attempt "audiosocket_connection_failed" (receive 3 >>= frame)
  where
    frame prefix
      | B.null prefix = pure (Right Nothing)
      | otherwise = runExceptT (header >>= payload)
      where
        remaining = 3 - B.length prefix
        header = ExceptT (receiveBytes receive remaining) >>= except . parseHeader . (prefix <>)
    payload (kind, size) = Just . Packet kind <$> ExceptT (receiveBytes receive size)

writePacket :: Socket -> Packet -> IO (Result ())
writePacket socket packet = runExceptT (except (encodePacket packet) >>= ExceptT . send)
  where send bytes = ioResult "audiosocket_connection_failed" (N.sendAll socket bytes)

boundedWritePacket :: SocketRules -> Socket -> Packet -> IO (Result ())
boundedWritePacket rules socket = within deadline (socketWriteMicros rules) . writePacket socket
  where deadline = failure "audiosocket_write_timeout"
