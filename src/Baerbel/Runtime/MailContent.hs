module Baerbel.Runtime.MailContent
  ( module Core, decodeWords, decodeCharset ) where

import Baerbel.Core.Error ( Failure, Result )
import Baerbel.Runtime.Error ( ioResult )
import Control.Exception ( evaluate )
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.ByteString ( ByteString )
import Data.Either ( fromRight )
import Data.Text ( Text )
import System.IO ( mkTextEncoding )
import qualified Data.ByteString as Bytes ( useAsCStringLen )
import qualified GHC.Foreign as Foreign ( peekCStringLen )
import Baerbel.Core.MailContent as Core
import qualified Data.Text as Text ( concat, pack )

decodeCharset :: Text -> ByteString -> IO Text
decodeCharset charset bytes = fromRight fallback <$> runExceptT (decode choice)
  where
    choice = bodyDecoder charset bytes
    fallback = utf8Body bytes

decode :: Result Decoder -> ExceptT Failure IO Text
decode choice = except choice >>= convert
  where
    convert (Decoded value) = pure value
    convert (System name bytes) = ExceptT (ioResult "invalid_message_header" readText)
      where
        readText = mkTextEncoding name >>= readBytes
        readBytes codec = Bytes.useAsCStringLen bytes (Foreign.peekCStringLen codec) >>= evaluate . Text.pack

decodeWords :: Text -> IO (Result Text)
decodeWords input = runExceptT (except pieces >>= fmap Text.concat . traverse (decode . renderPiece))
  where pieces = parseWords input
