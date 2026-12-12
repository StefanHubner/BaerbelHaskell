{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Logging
  ( Report, withLogging, eventRecord, reportMetadata, projectEvent
  ) where

import Baerbel.Core.JSON ( encodeBytes )
import Baerbel.Core.Logging ( eventRecord, projectEvent )
import Baerbel.Runtime.Error
    ( Failure(..), Result, failure, ioResult )
import Control.Concurrent.MVar
    ( MVar, newMVar, modifyMVar_, readMVar )
import Control.Exception
    ( IOException, bracket, bracketOnError, try )
import Control.Monad ( void )
import Data.Aeson ( Value, KeyValue((.=)) )
import Data.Aeson.Types ( Pair )
import Data.Text ( Text )
import Data.Time ( getCurrentTime )
import System.IO ( Handle, hClose, hFlush, stdout, stderr )
import System.IO.Error ( isDoesNotExistError )
import System.Posix.Files
    ( getFdStatus, getFileStatus, deviceID, fileID, FileStatus )
import System.Posix.IO
    ( OpenMode(WriteOnly),
      OpenFileFlags(..),
      defaultFileFlags,
      openFd,
      closeFd,
      fdToHandle )
import System.Posix.Types ( DeviceID, FileID, Fd )
import qualified Data.ByteString as BS ( ByteString, hPut )
import qualified Data.Text.IO as Text ( hPutStrLn )

type Report = Text -> [Pair] -> IO ()
type Identity = (DeviceID, FileID)
data Watched = Watched {watchedHandle :: Handle, watchedIdentity :: Identity}

withLogging :: Maybe FilePath -> (Report -> IO (Result a)) -> IO (Result a)
withLogging path action = traverse openLog path >>= either (pure . Left) run . sequenceA
  where run watched = bracket (newMVar watched) closeLog (action . report path)

openLog :: FilePath -> IO (Result Watched)
openLog path = ioResult "log_file_unavailable" (openWatched path)

openWatched :: FilePath -> IO Watched
openWatched path = bracketOnError (openFd path WriteOnly flags) closeFd convert
  where
    flags :: OpenFileFlags
    flags = defaultFileFlags {append = True, creat = Just 0o666, cloexec = True}
    convert :: Fd -> IO Watched
    convert descriptor = watch <$> getFdStatus descriptor <*> fdToHandle descriptor
    watch metadata handle = Watched handle (identity metadata)

identity :: FileStatus -> Identity
identity metadata = (deviceID metadata, fileID metadata)

closeLog :: MVar (Maybe Watched) -> IO ()
closeLog state = readMVar state >>= mapM_ closeWatched

closeWatched :: Watched -> IO ()
closeWatched watched = void (ioResult "log_close_failed" (hClose (watchedHandle watched)))

report :: Maybe FilePath -> MVar (Maybe Watched) -> Report
report path state name fields = modifyMVar_ state emit
  where
    emit :: Maybe Watched -> IO (Maybe Watched)
    emit watched = getCurrentTime >>= write watched
    write watched now = writeLog stdout bytes *> writeWatched path watched bytes
      where bytes = encodeBytes (eventRecord now name fields) <> "\n"

writeLog :: Handle -> BS.ByteString -> IO ()
writeLog handle bytes = ioResult "log_write_failed" flush >>= either reportFailure pure
  where flush = BS.hPut handle bytes *> hFlush handle

reportFailure :: Failure -> IO ()
reportFailure problem = void (ioResult "log_diagnostic_failed" (Text.hPutStrLn stderr (failureCode problem)))

writeWatched :: Maybe FilePath -> Maybe Watched -> BS.ByteString -> IO (Maybe Watched)
writeWatched Nothing watched _ = pure watched
writeWatched (Just path) watched bytes = refreshFile path watched >>= either failed write
  where
    failed problem = watched <$ reportFailure problem
    write current = Just current <$ writeLog (watchedHandle current) bytes

refreshFile :: FilePath -> Maybe Watched -> IO (Result Watched)
refreshFile path Nothing = openLog path
refreshFile path (Just watched) = try (getFileStatus path) >>= either (pure . Left) refresh . observedIdentity
  where
    refresh (Just same) | same == watchedIdentity watched = pure (Right watched)
    refresh _ = openLog path >>= traverse replace
    replace current = current <$ closeWatched watched

observedIdentity :: Either IOException FileStatus -> Result (Maybe Identity)
observedIdentity (Right metadata) = Right (Just (identity metadata))
observedIdentity (Left problem)
  | isDoesNotExistError problem = Right Nothing
  | otherwise = Left (failure "log_file_unavailable")

reportMetadata :: Bool -> Report -> Text -> Value -> IO ()
reportMetadata owner output identifier event = mapM_ emit (projectEvent owner event)
  where
    emit :: (Text, [Pair]) -> IO ()
    emit (name, fields) = output name (("call_id" .= identifier) : fields)
