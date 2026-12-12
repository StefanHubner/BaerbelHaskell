{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Port.AGI
  ( agiSession, agiCommand ) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Telephony
import Baerbel.Runtime.Effects (Run)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.ByteString ( ByteString )
import Data.Text ( Text )
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Network.Socket ( Socket )
import qualified Data.ByteString as B
import qualified Baerbel.Runtime.Effects as Effects
import qualified Data.Map.Strict as M
import qualified Network.Socket.ByteString as N
import qualified Data.Text as T

agiSession :: TelephonyRules -> Int -> Socket -> (M.Map Text Text -> Run ()) -> IO (Result ())
agiSession rules duration connection action = Effects.within (failure "agi_timeout") duration guarded
  where
    guarded = Effects.attempt "agi_connection_failed" (runExceptT receive)
    receive = ExceptT (readAgiHeaders rules connection 0 0 M.empty) >>= action

agiCommand :: TelephonyRules -> Socket -> Text -> Text -> IO (Result ())
agiCommand rules connection command expected = N.sendAll connection payload *> ((>>= verify) <$> readAgiLine rules connection)
  where
    payload = encodeUtf8 (command <> "\n")
    verify :: Text -> Result ()
    verify line
      | line == expected = Right ()
      | otherwise = Left (failure "agi_command_failed")

readAgiLine :: TelephonyRules -> Socket -> IO (Result Text)
readAgiLine rules connection = collect [] 0
  where
    collect :: [ByteString] -> Int -> IO (Result Text)
    collect parts size
      | size >= nativeAGILineBytes rules = pure (Left (failure "invalid_agi_line"))
      | otherwise = N.recv connection 1 >>= consume parts size
    consume :: [ByteString] -> Int -> ByteString -> IO (Result Text)
    consume parts size byte
      | B.null byte = pure (Left (failure "invalid_agi_line"))
      | byte == "\n" = pure (decodeLine (B.concat (reverse parts)))
      | otherwise = collect (byte : parts) (size + 1)
    decodeLine :: ByteString -> Result Text
    decodeLine bytes = either (const (Left (failure "invalid_agi_line"))) (Right . T.dropWhileEnd (== '\r')) (decodeUtf8' bytes)

readAgiHeaders :: TelephonyRules -> Socket -> Int -> Int -> M.Map Text Text -> IO (Result (M.Map Text Text))
readAgiHeaders rules connection count size headers
  | count >= nativeAGIHeaderCount rules || size > nativeAGIHeaderBytes rules = pure (Left (failure "agi_header_limit"))
  | otherwise = runExceptT (ExceptT (readAgiLine rules connection) >>= consume)
  where
    consume :: Text -> Run (M.Map Text Text)
    consume "" = pure headers
    consume line = except (header line) >>= next
      where
        next (key, value) = ExceptT (readAgiHeaders rules connection (count + 1) newSize (M.insert key value headers))
        newSize = size + T.length line
    header :: Text -> Result (Text, Text)
    header line
      | validKey key && not (T.null rest) && M.notMember key headers = Right (key, T.drop 2 rest)
      | otherwise = Left (failure "invalid_agi_headers")
      where (key, rest) = T.breakOn ": " line
    validKey :: Text -> Bool
    validKey key = T.isPrefixOf "agi_" key && T.length key > 4 && T.all (`elem` ("abcdefghijklmnopqrstuvwxyz_0123456789" :: String)) (T.drop 4 key)
