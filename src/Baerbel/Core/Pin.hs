{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.Pin where

import Data.Bifunctor (first)
import Baerbel.Core.Error (Result, failure)
import Crypto.Hash (SHA256(..))
import Crypto.KDF.PBKDF2 (Parameters(..), generate, prfHMAC)
import Data.Aeson (Value)
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base(Base16), convertFromBase, convertToBase)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

data PinRules = PinRules
  { pinPrefixes :: [Text], pinWindowMicros :: Int, pinMinimumDigits :: Int, pinMaximumDigits :: Int }

data PinConfig = PinConfig
  { pinRules :: PinRules, pinPrompt :: Value, pinIncorrect :: Value, pinVerified :: Value, configuredHash :: PinHash }

data PinHash = PinHash Int BS.ByteString BS.ByteString

data PinState = PinState
  { pinDigits :: BS.ByteString, pinOverflow :: Bool, pinUnlocked :: Bool
  } deriving (Eq, Show)

emptyPinState :: PinState
emptyPinState = PinState BS.empty False False

parsePinHash :: Text -> Result PinHash
parsePinHash encoded = case T.splitOn ":" encoded of
  ["pbkdf2_sha256", "600000", saltText, expectedText]
    | T.length saltText == 32 && T.length expectedText == 64
      && T.all lowerHex (saltText <> expectedText) ->
      PinHash 600000 <$> decodeHex saltText <*> decodeHex expectedText
  _ -> Left (failure "invalid_private_pin_hash")
  where
    lowerHex char = char `elem` ("0123456789abcdef" :: String)

decodeHex :: Text -> Result BS.ByteString
decodeHex text = first (const (failure "invalid_private_pin_hash")) decoded
  where
    decoded = convertFromBase Base16 (TE.encodeUtf8 text)

encodePinHash :: BS.ByteString -> BS.ByteString -> Text
encodePinHash salt digits = T.intercalate ":" ["pbkdf2_sha256", "600000", hex salt, hex digest]
  where
    hex = TE.decodeUtf8 . convertToBase Base16
    digest = generate (prfHMAC SHA256) (Parameters 600000 32) digits salt :: BS.ByteString

verifyPin :: PinHash -> BS.ByteString -> Bool
verifyPin (PinHash rounds salt expected) digits = constEq actual expected
  where
    parameters = Parameters rounds 32
    actual = generate (prfHMAC SHA256) parameters digits salt :: BS.ByteString

keypadStep :: Int -> BS.ByteString -> PinState -> (PinState, Maybe BS.ByteString)
keypadStep limit digit state
  | pinUnlocked state = (state, Nothing)
  | digit == "*" = (emptyPinState, Nothing)
  | digit == "#" = (emptyPinState, Just submitted)
  | BS.length digit /= 1 || digit < "0" || digit > "9" = (state, Nothing)
  | BS.length (pinDigits state) >= limit = (state { pinOverflow = True }, Nothing)
  | otherwise = (state { pinDigits = pinDigits state <> digit }, Nothing)
  where
    submitted | pinOverflow state = BS.empty
              | otherwise = pinDigits state

verifiedState :: Integer -> Bool -> Bool -> (PinState, Integer)
verifiedState renewed verified stopped = (emptyPinState {pinUnlocked = verified && not stopped}, expires)
  where
    expires | verified || stopped = 0
            | otherwise = renewed

-- A submitted PIN unlocks when its length is allowed and it matches the stored hash.
pinAccepted :: PinConfig -> BS.ByteString -> Bool
pinAccepted cfg digits = validLength && verifyPin (configuredHash cfg) digits
  where
    rules = pinRules cfg
    validLength = BS.length digits >= pinMinimumDigits rules && BS.length digits <= pinMaximumDigits rules

-- A tool asks for the PIN when its name has a protected prefix and the call is still locked.
needsPin :: PinConfig -> PinState -> Text -> Bool
needsPin cfg current name = not (pinUnlocked current) && any (`T.isPrefixOf` name) (pinPrefixes (pinRules cfg))
