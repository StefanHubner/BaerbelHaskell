module Baerbel.Runtime.Storage (privateFile, atomicWrite) where

import Baerbel.Runtime.Error
    ( Failure(..), Result, failure, ioResult )
import Control.Exception ( bracket, finally )
import Control.Monad ( unless )
import System.Directory
    ( createDirectoryIfMissing,
      doesDirectoryExist,
      renameFile,
      removeFile )
import System.FilePath ( takeDirectory )
import System.IO ( hClose, hFlush, openBinaryTempFile )
import System.Posix.Files
    ( fileOwner,
      linkCount,
      isRegularFile,
      getFdStatus,
      setFdMode,
      setFileMode )
import System.Posix.IO
    ( OpenMode(..),
      OpenFileFlags(..),
      defaultFileFlags,
      openFd,
      closeFd,
      handleToFd )
import System.Posix.Unistd ( fileSynchronise )
import System.Posix.User ( getEffectiveUserID )
import qualified Data.ByteString as Bytes ( ByteString, hPut )
import qualified Baerbel.Runtime.Effects as Effects (attempt)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)

privateFile :: FilePath -> IO (Result ())
privateFile path = Effects.attempt "private_file_unavailable" prepare
  where
  flags = defaultFileFlags {creat = Just 0o600, nofollow = True, cloexec = True}
  prepare = privateDirectory (takeDirectory path) >> bracket (openFd path ReadWrite flags) closeFd inspect
  inspect descriptor = do
    metadata <- getFdStatus descriptor
    owner <- getEffectiveUserID
    let valid = isRegularFile metadata && fileOwner metadata == owner && linkCount metadata == 1
    secure descriptor valid
  secure descriptor True = setFdMode descriptor 0o600 >> pure (Right ())
  secure _ False = pure (Left (failure "private_file_invalid"))

privateDirectory :: FilePath -> IO ()
privateDirectory path = do
  exists <- doesDirectoryExist path
  unless exists (createDirectoryIfMissing True path >> setFileMode path 0o700)

atomicWrite :: FilePath -> Bytes.ByteString -> IO (Result ())
atomicWrite path content = runExceptT (ExceptT create >>= ExceptT . write)
  where
  create = ioResult "storage_unavailable" (openBinaryTempFile parent ".baerbel-")
  parent = takeDirectory path
  write (temporary, handle) = finally (prepare temporary handle) (cleanup temporary handle)
  cleanup temporary handle = do
    _ <- ioResult "cleanup_failed" (hClose handle)
    _ <- ioResult "cleanup_failed" (removeFile temporary)
    pure ()
  prepare temporary handle = runExceptT $ do
    ExceptT (ioResult "storage_unavailable" (flush temporary handle))
    ExceptT (commit temporary)
  flush temporary handle = do
    setFileMode temporary 0o600
    Bytes.hPut handle content
    hFlush handle
    descriptor <- handleToFd handle
    bracket (pure descriptor) closeFd fileSynchronise
  commit temporary = do
    result <- ioResult "storage_commit_failed" (renameFile temporary path >> syncDirectory parent)
    pure (either (\issue -> Left issue {failureUncertain = True}) Right result)

syncDirectory :: FilePath -> IO ()
syncDirectory path = bracket (openFd path ReadOnly flags) closeFd fileSynchronise
  where flags = defaultFileFlags {directory = True, nofollow = True, cloexec = True}
