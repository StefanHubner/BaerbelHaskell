{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Port.AudioSocket
  ( module Core, boundedWritePacket, readPacket, readPacketOrEOF, writePacket, readExact ) where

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
import qualified Data.ByteString as B ( concat, length, null, uncons )
import qualified Network.Socket.ByteString as N ( recv, sendAll )

readExact :: Socket -> Int -> IO (Result ByteString)
readExact socket size = go size []
  where
    go :: Int -> [ByteString] -> IO (Result ByteString)
    go 0 chunks = pure (Right (B.concat (reverse chunks)))
    go remaining chunks = do
      chunk <- N.recv socket remaining
      let next = remaining - B.length chunk
      case B.uncons chunk of
        Nothing -> pure (Left (failure "audiosocket_incomplete_read"))
        Just _ -> go next (chunk : chunks)

readPacket :: Socket -> IO (Result Packet)
readPacket socket = fmap (>>= requirePacket) (readPacketOrEOF socket)
  where requirePacket = orFailure "audiosocket_incomplete_read"

readPacketOrEOF :: Socket -> IO (Result (Maybe Packet))
readPacketOrEOF socket = attempt "audiosocket_connection_failed" operation
  where
    operation :: IO (Result (Maybe Packet))
    operation = do
      prefix <- N.recv socket 3
      let remaining = 3 - B.length prefix
      if B.null prefix then pure (Right Nothing) else runExceptT $ do
        suffix <- ExceptT (readExact socket remaining)
        (kind, size) <- except (parseHeader (prefix <> suffix))
        Just . Packet kind <$> ExceptT (readExact socket size)

writePacket :: Socket -> Packet -> IO (Result ())
writePacket socket packet = runExceptT (except (encodePacket packet) >>= ExceptT . send)
  where send bytes = ioResult "audiosocket_connection_failed" (N.sendAll socket bytes)

boundedWritePacket :: SocketRules -> Socket -> Packet -> IO (Result ())
boundedWritePacket rules socket = within deadline (socketWriteMicros rules) . writePacket socket
  where deadline = failure "audiosocket_write_timeout"
