module Baerbel.Core.JSON
  ( field, textField, numberField, eventDelta, jsonOptions, camelOptions, argumentOptions, resultValue, decodeValue, decodeBytes, encodeBytes, encodeReference, decodeUnique ) where

import Data.Bifunctor (first)
import Baerbel.Core.Error ( Result, failure )
import Data.Aeson
    ( FromJSON,
      ToJSON(..),
      Value(..),
      Options(..),
      defaultOptions,
      genericToJSON,
      eitherDecodeStrict',
      encode,
      camelTo2 )
import Data.Aeson.Decoding.ByteString ( bsToTokens )
import Data.Aeson.Decoding.Tokens
    ( Tokens(..), TkArray(..), TkRecord(..) )
import Data.Aeson.Types ( parseEither, parseJSON )
import Data.ByteString ( ByteString )
import Data.Char ( toLower, ord )
import Data.Scientific ( toRealFloat )
import Data.Text ( Text )
import GHC.Generics ( Generic )
import Numeric ( showHex )
import qualified Data.Aeson.Key ( Key, fromText )
import qualified Data.Aeson.KeyMap as KM ( lookup )
import qualified Data.ByteString.Lazy as Lazy ( toStrict )
import qualified Data.Set as Set ( Set, member, empty, insert )
import qualified Data.Text as Text
    ( concatMap, justifyRight, pack, singleton )
import qualified Data.Text.Encoding as Text ( decodeUtf8 )

jsonOptions :: Int -> Options
jsonOptions count = defaultOptions
  { fieldLabelModifier = camelTo2 '_' . drop count }

argumentOptions :: Int -> Options
argumentOptions count = (jsonOptions count)
  { rejectUnknownFields = True, allowOmittedFields = False }

camelOptions :: Int -> Options
camelOptions count = defaultOptions
  { fieldLabelModifier = lowerFirst . drop count }

data ToolResult = ToolResult {resultStatus :: Text, resultResult :: Text} deriving (Generic)
instance ToJSON ToolResult where toJSON = genericToJSON (jsonOptions 6)

resultValue :: Text -> Value
resultValue outcome = toJSON (ToolResult "ok" outcome)

lowerFirst :: String -> String
lowerFirst [] = []
lowerFirst (char : rest) = toLower char : rest

decodeValue :: FromJSON a => Text -> Value -> Result a
decodeValue code = first (const (failure code)) . parseEither parseJSON

decodeBytes :: FromJSON a => Text -> ByteString -> Result a
decodeBytes code = first (const (failure code)) . eitherDecodeStrict'

encodeBytes :: ToJSON a => a -> ByteString
encodeBytes = Lazy.toStrict . encode

encodeReference :: ToJSON a => a -> Text
encodeReference = Text.concatMap escape . Text.decodeUtf8 . encodeBytes
  where
  escape char
    | code > 0xffff = unicode high <> unicode low
    | code > 127 || char `elem` ("<>&" :: String) = unicode code
    | otherwise = Text.singleton char
    where code = ord char; adjusted = code - 0x10000; high = 0xd800 + adjusted `div` 0x400; low = 0xdc00 + adjusted `mod` 0x400
  unicode code = "\\u" <> Text.justifyRight 4 '0' (Text.pack (showHex code ""))

decodeUnique :: FromJSON a => Text -> ByteString -> Result a
decodeUnique code bytes = either (const (Left (failure code))) (const (decodeBytes code bytes)) (uniqueTokens (bsToTokens bytes))

uniqueTokens :: Tokens k e -> Either () k
uniqueTokens (TkLit _ rest) = Right rest
uniqueTokens (TkText _ rest) = Right rest
uniqueTokens (TkNumber _ rest) = Right rest
uniqueTokens (TkArrayOpen items) = uniqueArray items
uniqueTokens (TkRecordOpen fields) = uniqueRecord Set.empty fields
uniqueTokens (TkErr _) = Left ()

uniqueArray :: TkArray k e -> Either () k
uniqueArray (TkArrayEnd rest) = Right rest
uniqueArray (TkItem item) = uniqueTokens item >>= uniqueArray
uniqueArray (TkArrayErr _) = Left ()

uniqueRecord :: Set.Set Data.Aeson.Key.Key -> TkRecord k e -> Either () k
uniqueRecord _ (TkRecordEnd rest) = Right rest
uniqueRecord seen (TkPair key value)
  | Set.member key seen = Left ()
  | otherwise = uniqueTokens value >>= uniqueRecord (Set.insert key seen)
uniqueRecord _ (TkRecordErr _) = Left ()

field :: Text -> Value -> Maybe Value
field key (Object fields) = KM.lookup (Data.Aeson.Key.fromText key) fields
field _ _ = Nothing

textField :: Text -> Value -> Maybe Text
textField key value = case field key value of
  Just (String text) -> Just text
  _ -> Nothing

numberField :: Text -> Value -> Maybe Double
numberField key value = case field key value of
  Just (Number number) -> Just (toRealFloat number)
  _ -> Nothing

eventDelta :: Text -> Value -> Maybe Text
eventDelta kind value
  | textField "type" value == Just kind = textField "delta" value
  | otherwise = Nothing
