module Baerbel.Core.HTTP where

import Baerbel.Core.Error ( Failure(..), Result, failure )
import Baerbel.Core.JSON ( decodeBytes, encodeBytes, jsonOptions )
import Crypto.Hash ( Digest, SHA256, hash )
import Crypto.MAC.HMAC ( HMAC, hmac )
import Data.Aeson ( FromJSON(..), Value(..), genericParseJSON )
import Data.ByteArray ( convert )
import Data.ByteArray.Encoding ( Base(Base16), convertToBase )
import Data.ByteString ( ByteString )
import qualified Data.ByteString.Char8 as B
import Data.List ( sortOn )
import Data.Text ( Text )
import qualified Data.Text as Text ( breakOn, drop, pack )
import qualified Data.Text.Encoding as Text ( encodeUtf8 )
import Data.Time ( UTCTime, defaultTimeLocale, formatTime )
import GHC.Generics ( Generic )

data Body = EmptyBody | JsonBody Value | FormBody [(ByteString, ByteString)]
  deriving (Eq, Show)

data Request = Request
  { requestMethod :: ByteString
  , requestUrl :: Text
  , requestHeaders :: [(ByteString, ByteString)]
  , requestQuery :: [(ByteString, Maybe ByteString)]
  , requestBody :: Body
  , requestLimit :: Int
  , requestTimeout :: Int
  } deriving (Eq, Show)

data Response = Response
  { responseStatus :: Int, responseHeaders :: [(ByteString, ByteString)]
  , responseBody :: ByteString } deriving (Eq, Show)

responseStatusResult :: (Int -> Bool) -> Int -> Result ()
responseStatusResult mutation status
  | status >= 200 && status < 300 = Right ()
  | otherwise = Left (Failure ("http_" <> Text.pack (show status)) uncertain)
  where uncertain = mutation status

decodeBody :: ByteString -> Result Value
decodeBody bytes = decodeBytes "invalid_response" bytes >>= jsonObject

jsonObject :: Value -> Result Value
jsonObject value@(Object _) = Right value
jsonObject _ = Left (failure "invalid_response")

data Credentials = Credentials ByteString ByteString (Maybe ByteString)

-- How a request shows who sends it. AWS signs the whole request for one region and service at one time.
data Auth = Bearer Text | KeyHeader ByteString Text | KeyQuery ByteString Text | Aws Text ByteString Credentials UTCTime

authorize :: Auth -> Request -> Request
authorize (Bearer token) request = withHeader "Authorization" ("Bearer " <> Text.encodeUtf8 token) request
authorize (KeyHeader name key) request = withHeader name (Text.encodeUtf8 key) request
authorize (KeyQuery name key) request = request {requestQuery = (name, Just (Text.encodeUtf8 key)) : requestQuery request}
authorize (Aws region service credentials now) request = awsSigned region service credentials now request

withHeader :: ByteString -> ByteString -> Request -> Request
withHeader name value request = request {requestHeaders = (name, value) : requestHeaders request}

-- AWS requests here use a fixed HTTPS origin and an already escaped path, with no query.
awsSigned :: Text -> ByteString -> Credentials -> UTCTime -> Request -> Request
awsSigned region service (Credentials access secret token) now request =
  request {requestHeaders = ("Authorization", authorization) : headers}
  where
    (host, path) = Text.breakOn "/" (Text.drop 8 (requestUrl request))
    datum = B.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
    day = B.take 8 datum
    payloadHash = sha256 (bodyBytes (requestBody request))
    headers = requestHeaders request <> [("x-amz-date", datum)]
      <> [("x-amz-content-sha256", payloadHash) | service == "s3"]
      <> [("x-amz-security-token", value) | Just value <- [token]]
    signed = sortOn fst (("host", Text.encodeUtf8 host) : headers)
    names = B.intercalate ";" (map fst signed)
    canonicalHeaders = B.unlines [key <> ":" <> value | (key, value) <- signed]
    canonical = B.intercalate "\n" [requestMethod request, Text.encodeUtf8 path, "", canonicalHeaders, names, payloadHash]
    scopeParts = [day, Text.encodeUtf8 region, service, "aws4_request"]
    scope = B.intercalate "/" scopeParts
    algorithm = "AWS4-HMAC-SHA256"
    toSign = B.intercalate "\n" [algorithm, datum, scope, sha256 canonical]
    signingKey = foldl sign ("AWS4" <> secret) scopeParts
    signature = convertToBase Base16 (sign signingKey toSign)
    authorization = algorithm <> " Credential=" <> access <> "/" <> scope
      <> ", SignedHeaders=" <> names <> ", Signature=" <> signature

bodyBytes :: Body -> ByteString
bodyBytes (JsonBody payload) = encodeBytes payload
bodyBytes _ = ""

sha256 :: ByteString -> ByteString
sha256 bytes = convertToBase Base16 (hash bytes :: Digest SHA256)

sign :: ByteString -> ByteString -> ByteString
sign key bytes = convert (hmac key bytes :: HMAC SHA256)

-- How large an answer may be and how long it may take, the same shape for every provider.
data HttpPolicy = HttpPolicy {httpResponseBytes :: Int, httpTimeoutSeconds :: Int} deriving (Eq, Show, Generic)
instance FromJSON HttpPolicy where parseJSON = genericParseJSON (jsonOptions 4)

httpRequest :: HttpPolicy -> ByteString -> Text -> Body -> Request
httpRequest policy method url body = Request method url [] [] body (httpResponseBytes policy) (httpTimeoutSeconds policy)
