module Baerbel.Runtime.Events (EventRules(..), Event(..), parseEvent, withAccountEvents, pollEvents) where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.Events
import Baerbel.Runtime.Logging ( Report )
import Baerbel.Runtime.Messages ( Messages(..) )
import Baerbel.Runtime.SMS ( Receipt(..) )
import Baerbel.Runtime.Error ( ioResult )
import Baerbel.Runtime.Store.Database ( AccountStore )
import Baerbel.Runtime.Store.Receipts ( loadCursor, saveCursor )
import Control.Concurrent ( threadDelay )
import Control.Concurrent.Async ( withAsync )
import Control.Exception ( bracket )
import Control.Monad ( forever )
import Data.Text ( Text )
import System.Directory ( doesFileExist )
import System.IO ( Handle, SeekMode(..), hSeek, hTell, hClose )
import System.IO.Error ( isDoesNotExistError, tryIOError )
import System.Posix.Files
    ( getFdStatus, isRegularFile, deviceID, fileID, fileSize )
import System.Posix.IO
    ( OpenMode(..),
      OpenFileFlags(..),
      defaultFileFlags,
      openFd,
      closeFd,
      fdToHandle )
import qualified System.Posix.Files
import qualified System.Posix.IO
import qualified System.Posix.Types
import qualified Data.ByteString as Bytes
import qualified Baerbel.Runtime.Effects as Effects
import qualified Data.Text as Text

withAccountEvents :: EventRules -> Report -> Messages -> FilePath -> AccountStore -> IO (Result a) -> IO (Result a)
withAccountEvents rules output messages source store action = withAsync (forever (poll >> threadDelay (eventPollMicros rules))) (const action)
  where
    poll = do
      result <- pollEvents rules output messages source store
      either (const (output "incoming_events_unavailable" [])) (const (pure ())) result

pollEvents :: EventRules -> Report -> Messages -> FilePath -> AccountStore -> IO (Result Int)
pollEvents rules output messages source store = Effects.mapResult id (ioResult "incoming_events_unavailable" (visit 0 paths))
  where
  paths = [source ++ "." ++ show number | number <- [eventRotations rules, eventRotations rules - 1 .. 1]] ++ [source]
  visit count [] = pure (Right count)
  visit count (path : rest) = do
    exists <- doesFileExist path
    let readPresent | exists = readBatch rules store path
                    | otherwise = pure (Right [])
    batch <- readPresent
    Effects.continue (consumeBatch count rest) batch
  consumeBatch count remaining rows = do
    result <- consumeRows output messages store count rows
    case result of
      Left err -> pure (Left err)
      Right (done, True) -> visit done remaining
      Right (done, False) -> pure (Right done)

readBatch :: EventRules -> AccountStore -> FilePath -> IO (Result [Row])
readBatch rules store path = either unavailable id <$> tryIOError opened
  where
  unavailable err
    | isDoesNotExistError err = Right []
    | otherwise = Left (failure "incoming_events_unavailable")
  flags = defaultFileFlags {nofollow = True, nonBlock = True, cloexec = True}
  opened = bracket (openFd path ReadOnly flags) closeFd inspect
  inspect descriptor = getFdStatus descriptor >>= readRegular descriptor
  readRegular descriptor metadata
    | isRegularFile metadata = readSource rules store descriptor metadata
    | otherwise = pure (Left (failure "incoming_events_invalid_source"))

readSource :: EventRules -> AccountStore -> System.Posix.Types.Fd -> System.Posix.Files.FileStatus -> IO (Result [Row])
readSource rules store descriptor metadata = loadCursor store key >>= Effects.continue resume
  where
  resume rows = do
    copied <- System.Posix.IO.dup descriptor
    bracket (fdToHandle copied) hClose (readFrom rows)
  key = Text.pack (show (deviceID metadata)) <> ":" <> Text.pack (show (fileID metadata))
  readFrom rows handle = do
    let size = fromIntegral (fileSize metadata)
    position <- readPosition handle size rows
    hSeek handle AbsoluteSeek position
    readRows rules key handle (eventMaximumBatch rules) []

readPosition :: Handle -> Integer -> [(Integer, Int, Text)] -> IO Integer
readPosition handle size ((position, count, saved) : _) = do
  prefixBytes <- Bytes.hGet handle count
  let actual = digest prefixBytes
  pure (resumePosition size position saved actual)
readPosition _ _ [] = pure 0

readRows :: EventRules -> Text -> Handle -> Int -> [Row] -> IO (Result [Row])
readRows _ _ _ 0 rows = pure (Right (reverse rows))
readRows rules key handle remaining rows = do
  start <- hTell handle
  let maximumRead = eventMaximumLine rules + 1
  bytes <- Bytes.hGet handle maximumRead
  case Bytes.elemIndex 10 bytes of
    Just offset -> do
      let width = offset + 1
          raw = Bytes.take width bytes
          next = start + fromIntegral width
          count = fromIntegral (min next (fromIntegral (eventAnchorBytes rules)))
      hSeek handle AbsoluteSeek 0
      anchor <- Bytes.hGet handle count
      hSeek handle AbsoluteSeek next
      let row = recordRow rules key next count raw anchor
          rest = remaining - 1
      readRows rules key handle rest (row : rows)
    Nothing | Bytes.length bytes <= eventMaximumLine rules -> pure (Right (reverse rows))
    _ -> pure (Left (failure "incoming_event_record_too_large"))

consumeRows :: Report -> Messages -> AccountStore -> Int -> [Row] -> IO (Result (Int, Bool))
consumeRows _ _ _ count [] = pure (Right (count, True))
consumeRows output messages store count (Row event cursor : rows) = do
  receipt <- maybe invalid (fmap Just . deliver) event
  case receipt >>= receiptRetryable of
    Just True -> pure (Right (count, False))
    _ -> advance
  where
  invalid = output "incoming_event_invalid" [] >> pure Nothing
  deliver value = deliverOutcome messages (eventIdentifier value) (eventReason value) (eventCallback value) (eventAnswered value)
  advance = do
    saved <- saveCursor store cursor
    let next = count + maybe 0 (const 1) event
    Effects.continue (const (consumeRows output messages store next rows)) saved
