{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Speech
  ( module Core, Resampler, withResampler, resample, resetResampler ) where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Runtime.Effects (attempt, withResult)
import Control.Exception ( bracketOnError )
import Control.Monad ( join )
import Data.IORef ( IORef, newIORef, readIORef, writeIORef )
import Data.Int ( Int16 )
import Foreign
    ( FunPtr,
      Ptr,
      alloca,
      allocaArray,
      nullPtr,
      peek,
      peekArray,
      withArray )
import Foreign.C.String ( CString )
import Foreign.C.Types
    ( CDouble(..), CFloat(..), CSize(..), CUInt(..) )
import System.Posix.DynamicLinker
    ( DL, RTLDFlags(RTLD_NOW), dlopen, dlclose, dlsym )
import Baerbel.Core.Speech as Core
    ( preparePCM,
      clipSample,
      decodePCM,
      decodeSamples,
      encodePCM,
      splitFrames,
      audiblePCM )
import qualified Data.ByteString as BS ( ByteString, empty )

type Create = CDouble -> CDouble -> CUInt -> Ptr CString -> Ptr () -> Ptr () -> Ptr () -> IO (Ptr ())
type Process = Ptr () -> Ptr CFloat -> CSize -> Ptr CSize -> Ptr CFloat -> CSize -> Ptr CSize -> IO CString
type Delete = Ptr () -> IO ()
type Clear = Ptr () -> IO CString
foreign import ccall "dynamic" makeCreate :: FunPtr Create -> Create
foreign import ccall "dynamic" makeProcess :: FunPtr Process -> Process
foreign import ccall "dynamic" makeDelete :: FunPtr Delete -> Delete
foreign import ccall "dynamic" makeClear :: FunPtr Clear -> Clear

data Resampler = Resampler
  { library :: DL, handle :: Ptr (), process :: Process, destroy :: Delete
  , clear :: Clear, ratio :: Double, remainder :: IORef BS.ByteString, finished :: IORef Bool
  }

-- libsoxr's defaults are float32 mono I/O and HQ filtering, matching Python.
withResampler :: Int -> Int -> (Resampler -> IO (Result a)) -> IO (Result a)
withResampler inputRate outputRate action
  | inputRate <= 0 || outputRate <= 0 = pure (Left (failure "invalid_sample_rate"))
  | otherwise = attempt "audio_resampler_unavailable" run
  where
    acquire = openResampler inputRate outputRate
    run = withResult acquire closeResampler action

openResampler :: Int -> Int -> IO (Result Resampler)
openResampler inputRate outputRate = bracketOnError open dlclose load
  where
    open = dlopen "libsoxr.so.0" [RTLD_NOW]
    load lib = loadResampler lib inputRate outputRate

loadResampler :: DL -> Int -> Int -> IO (Result Resampler)
loadResampler lib inputRate outputRate = join setup
  where
    input = fromIntegral inputRate
    output = fromIntegral outputRate
    rate = fromIntegral outputRate / fromIntegral inputRate
    setup = create <$> dlsym lib "soxr_create" <*> dlsym lib "soxr_process"
      <*> dlsym lib "soxr_delete" <*> dlsym lib "soxr_clear" <*> newIORef BS.empty <*> newIORef False
    create new run free reset pending done =
      makeCreate new input output 1 nullPtr nullPtr nullPtr nullPtr >>= loaded
      where
        loaded ptr
          | ptr == nullPtr = Left (failure "audio_resampler_failed") <$ dlclose lib
          | otherwise = pure (Right (Resampler lib ptr (makeProcess run) (makeDelete free) (makeClear reset) rate pending done))

closeResampler :: Resampler -> IO ()
closeResampler converter = destroy converter (handle converter) >> dlclose (library converter)

resample :: Resampler -> BS.ByteString -> Bool -> IO (Result BS.ByteString)
resample converter bytes final = prepared >>= either (pure . Left) (uncurry (processChunk converter final))
  where
    prepared = prepare <$> readIORef (finished converter) <*> readIORef (remainder converter)
    prepare done pending = preparePCM done final pending bytes

processChunk :: Resampler -> Bool -> [Int16] -> BS.ByteString -> IO (Result BS.ByteString)
processChunk converter final samples rest =
  writeIORef (remainder converter) rest *> (combine <$> first <*> flush) <* writeIORef (finished converter) final
  where
    first | null samples = pure (Right BS.empty)
          | otherwise = processBuffer converter samples False
    flush | final = processBuffer converter [] True
          | otherwise = pure (Right BS.empty)
    combine = liftA2 (<>)

processBuffer :: Resampler -> [Int16] -> Bool -> IO (Result BS.ByteString)
processBuffer converter samples final = withArray floats processInput
  where
    floats = map fromIntegral samples
    count = length samples
    capacity = ceiling (fromIntegral count * ratio converter) + 8192
    processInput input = allocaArray capacity (\output -> processSamples converter input output count capacity final)

processSamples :: Resampler -> Ptr CFloat -> Ptr CFloat -> Int -> Int -> Bool -> IO (Result BS.ByteString)
processSamples converter input output count capacity final = alloca (alloca . convert)
  where
    convert used written = processAllocated inputCount <$> run <*> peek used <*> samples
      where
        run = process converter (handle converter) source inputCount used output outputCount written
        samples = peek written >>= (`peekArray` output) . fromIntegral

    source | final && count == 0 = nullPtr
           | otherwise = input
    inputCount = fromIntegral count
    outputCount = fromIntegral capacity

processAllocated :: CSize -> CString -> CSize -> [CFloat] -> Result BS.ByteString
processAllocated inputCount err consumed samples
  | err /= nullPtr || consumed /= inputCount = Left (failure "audio_resampler_failed")
  | otherwise = Right pcm
  where pcm = encodePCM (map clipSample samples)

resetResampler :: Resampler -> IO (Result ())
resetResampler converter = result <$> clear converter (handle converter) <* reset
  where
    reset = writeIORef (remainder converter) BS.empty *> writeIORef (finished converter) False
    result err
      | err == nullPtr = Right ()
      | otherwise = Left (failure "audio_resampler_failed")
