{-# LANGUAGE ForeignFunctionInterface #-}
module Baerbel.Runtime.InboundMime (Reader, TextPart(..), withMimeReader) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Runtime.Error (ioResult)
import Control.Exception (bracket)
import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Text.Encoding.Error (lenientDecode)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt(..), CSize(..))
import Foreign.Ptr (FunPtr, Ptr, nullPtr)
import System.Posix.DynamicLinker (DL, RTLDFlags(..), dlclose, dlopen, dlsym)

type Object = Ptr ()
data TextPart = PlainText | HTMLText
type Reader = TextPart -> ByteString -> IO (Result Text)

foreign import ccall "dynamic" initMime :: FunPtr (IO ()) -> IO ()
foreign import ccall "dynamic" newStream :: FunPtr (CString -> CSize -> IO Object) -> CString -> CSize -> IO Object
foreign import ccall "dynamic" newParser :: FunPtr (Object -> IO Object) -> Object -> IO Object
foreign import ccall "dynamic" readMessage :: FunPtr (Object -> Object -> IO Object) -> Object -> Object -> IO Object
foreign import ccall "dynamic" pointer :: FunPtr (Object -> IO Object) -> Object -> IO Object
foreign import ccall "dynamic" disposition :: FunPtr (Object -> IO CString) -> Object -> IO CString
foreign import ccall "dynamic" isType :: FunPtr (Object -> CString -> CString -> IO CInt) -> Object -> CString -> CString -> IO CInt
foreign import ccall "dynamic" parts :: FunPtr (Object -> IO CInt) -> Object -> IO CInt
foreign import ccall "dynamic" partAt :: FunPtr (Object -> CInt -> IO Object) -> Object -> CInt -> IO Object
foreign import ccall "dynamic" release :: FunPtr (Ptr a -> IO ()) -> Ptr a -> IO ()

data Mime = Mime
  { bodyPart :: Object -> IO Object, contentType :: Object -> IO Object
  , partDisposition :: Object -> IO CString, matches :: Object -> CString -> CString -> IO CInt
  , partCount :: Object -> IO CInt, getPart :: Object -> CInt -> IO Object
  , textPart :: Object -> IO CString, freeText :: CString -> IO ()
  }

withMimeReader :: (Result Reader -> IO a) -> IO a
withMimeReader action = bracket open close use
  where
    open = ioResult "mail_mime_library_unavailable" (dlopen "libgmime-3.0.so.0" [RTLD_NOW, RTLD_LOCAL])
    close = either (const (pure ())) dlclose
    use = either (action . Left) (\lib -> ioResult "mail_mime_library_unavailable" (mimeReader lib) >>= action)

mimeReader :: DL -> IO Reader
mimeReader lib = initialize *> (reader <$> stream <*> parser <*> message <*> unref <*> mime)
  where
    initialize = dlsym lib "g_mime_init" >>= initMime
    symbol wrap name = wrap <$> dlsym lib name
    stream = symbol newStream "g_mime_stream_mem_new_with_buffer"
    parser = symbol newParser "g_mime_parser_new_with_stream"
    message = symbol readMessage "g_mime_parser_construct_message"
    unref = symbol release "g_object_unref"
    mime = Mime <$> symbol pointer "g_mime_message_get_mime_part" <*> symbol pointer "g_mime_object_get_content_type"
      <*> symbol disposition "g_mime_object_get_disposition" <*> symbol isType "g_mime_content_type_is_type"
      <*> symbol parts "g_mime_multipart_get_count" <*> symbol partAt "g_mime_multipart_get_part"
      <*> symbol disposition "g_mime_text_part_get_text" <*> symbol release "g_free"
    reader openStream openParser construct free api kind bytes = B.useAsCStringLen bytes readBytes
      where
        readBytes (address, len) = owned free (openStream address (fromIntegral len)) parse
        parse source = owned free (openParser source) extract
        extract p = owned free (construct p nullPtr) (bodyPart api >=> readText api kind)

owned :: (Ptr a -> IO ()) -> IO (Ptr a) -> (Ptr a -> IO (Result Text)) -> IO (Result Text)
owned free open use = bracket open close readValue
  where
    close ptr | ptr == nullPtr = pure ()
              | otherwise = free ptr
    readValue ptr | ptr == nullPtr = unsupported
                  | otherwise = use ptr

readText :: Mime -> TextPart -> Object -> IO (Result Text)
readText mime kind part
  | part == nullPtr = unsupported
  | otherwise = partDisposition mime part >>= dispositionName >>= inspect
  where
    dispositionName ptr | ptr == nullPtr = pure ""
                        | otherwise = peekCString ptr
    inspect name | T.toLower (T.pack name) == "attachment" = unsupported
                 | otherwise = contentType mime part >>= select
    select ct = ((,) <$> is ct "text" subtype <*> is ct "multipart" "*") >>= readPart
    readPart (True, _) = owned (freeText mime) (textPart mime part) decoded
    readPart (_, True) = partCount mime part >>= firstText 0
    readPart _ = unsupported
    subtype = case kind of
      PlainText -> "plain"
      HTMLText -> "html"
    is ct major minor = withCString major $ \m -> withCString minor (fmap (/= 0) . matches mime ct m)
    firstText i count
      | i >= count = unsupported
      | otherwise = getPart mime part i >>= readText mime kind >>= either next (pure . Right)
      where next _ = firstText (i + 1) count
    decoded ptr = B.packCString ptr >>= nonempty . T.take 8000 . T.strip . T.decodeUtf8With lenientDecode
    nonempty text | T.null text = unsupported
                  | otherwise = pure (Right text)

unsupported :: IO (Result a)
unsupported = pure (Left (failure "mail_plain_text_unavailable"))
