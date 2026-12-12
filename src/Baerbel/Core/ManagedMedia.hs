{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.ManagedMedia where

import Baerbel.Core.AudioSocket (Packet(..), PacketKind(..))
import Baerbel.Core.Error (Result, failure)
import Data.ByteString (ByteString)

data PacketAction = ReceiveNext | AwaitResume Int | DeliverAudio (Maybe ByteString) | DeliverDigit ByteString
  deriving (Eq, Show)

disconnected :: Result (Maybe Packet) -> Bool
disconnected (Left _) = True
disconnected (Right Nothing) = True
disconnected (Right (Just (Packet Hangup _))) = True
disconnected _ = False

handlePacket :: Result (Maybe Packet) -> Result PacketAction
handlePacket (Left problem) = Left problem
handlePacket (Right Nothing) = Right (DeliverAudio Nothing)
handlePacket (Right (Just (Packet Hangup _))) = Right (DeliverAudio Nothing)
handlePacket (Right (Just (Packet Audio pcm))) = Right (DeliverAudio (Just pcm))
handlePacket (Right (Just (Packet Dtmf digit))) = Right (DeliverDigit digit)
handlePacket (Right _) = Left (failure "audiosocket_unexpected_packet")
