-- Random values, all from the system's secure generator.
module Baerbel.Runtime.Random (randomBytes, randomDigits, randomHex, randomBase64, randomUUID) where

import Crypto.Random ( getRandomBytes )
import Data.ByteArray.Encoding ( Base(Base16), convertToBase )
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Base64.URL as Base64 ( encodeUnpadded )
import Data.Text ( Text )
import qualified Data.Text.Encoding as Text ( decodeUtf8 )
import qualified Data.UUID as UUID ( toText )
import qualified Data.UUID.V4 as UUID ( nextRandom )

randomBytes :: Int -> IO Bytes.ByteString
randomBytes = getRandomBytes

-- ASCII digits, each equally likely: bytes from 250 up are drawn again.
randomDigits :: Int -> IO Bytes.ByteString
randomDigits count = randomBytes count >>= complete . digits
  where
    digits = Bytes.map (\byte -> 48 + byte `mod` 10) . Bytes.filter (< 250)
    complete uniform
      | missing == 0 = pure uniform
      | otherwise = (uniform <>) <$> randomDigits missing
      where missing = count - Bytes.length uniform

randomHex :: Int -> IO Text
randomHex count = Text.decodeUtf8 . convertToBase Base16 <$> randomBytes count

randomBase64 :: Int -> IO Text
randomBase64 count = Text.decodeUtf8 . Base64.encodeUnpadded <$> randomBytes count

randomUUID :: IO Text
randomUUID = UUID.toText <$> UUID.nextRandom
