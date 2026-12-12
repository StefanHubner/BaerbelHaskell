module Baerbel.Runtime.Events (EventRules(..), Event(..), parseEvent, withAccountEvents, pollEvents) where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.Events
import Baerbel.Runtime.Logging ( Report )
import Baerbel.Runtime.Messages ( Messages(..) )
import Baerbel.Runtime.SMS ( Receipt(..) )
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
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import qualified Data.Text as Text

withAccountEvents :: EventRules -> Report -> Messages -> FilePath -> AccountStore -> IO (Result a) -> IO (Result a)
withAccountEvents rules output messages source store action = withAsync (forever (poll >> threadDelay (eventPollMicros rules))) (const action)
  where
    poll = pollEvents rules output messages source store >>= either unavailable (const (pure ()))
    unavailable _ = output "incoming_events_unavailable" []

pollEvents :: EventRules -> Report -> Messages -> FilePath -> AccountStore -> IO (Result Int)
pollEvents rules output messages source store = Effects.attempt "incoming_events_unavailable" (runExceptT (visit 0 paths))
  where
  paths = [source ++ "." ++ show number | number <- [eventRotations rules, eventRotations rules - 1 .. 1]] ++ [source]
  visit count [] = pure count
  visit count (path : rest) = batch >>= ExceptT . consumeRows output messages store count >>= advance
    where
      batch = lift (doesFileExist path) >>= readPresent
      readPresent True = ExceptT (readBatch rules store path)
      readPresent False = pure []
      advance (total, True) = visit total rest
      advance (total, False) = pure total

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
readSource rules store descriptor metadata = runExceptT (ExceptT (loadCursor store key) >>= ExceptT . resume)
  where
  resume rows = bracket (System.Posix.IO.dup descriptor >>= fdToHandle) hClose (readFrom rows)
  key = Text.pack (show (deviceID metadata)) <> ":" <> Text.pack (show (fileID metadata))
  size = fromIntegral (fileSize metadata)
  readFrom rows handle = (readPosition handle size rows >>= hSeek handle AbsoluteSeek) *> readRecords
    where readRecords = readRows rules key handle (eventMaximumBatch rules) []

readPosition :: Handle -> Integer -> [(Integer, Int, Text)] -> IO Integer
readPosition handle size ((position, count, saved) : _) =
  resumePosition size position saved . digest <$> Bytes.hGet handle count

readPosition _ _ [] = pure 0

readRows :: EventRules -> Text -> Handle -> Int -> [Row] -> IO (Result [Row])
readRows _ _ _ 0 rows = pure (Right (reverse rows))
readRows rules key handle remaining rows = ((,) <$> hTell handle <*> chunk) >>= parse
  where
    chunk = Bytes.hGet handle (eventMaximumLine rules + 1)
    parse (start, bytes) = case Bytes.elemIndex 10 bytes of
      Just offset -> advance start bytes (offset + 1)
      Nothing | Bytes.length bytes <= eventMaximumLine rules -> pure (Right (reverse rows))
      _ -> pure (Left (failure "incoming_event_record_too_large"))
    advance start bytes width = anchor >>= continue
      where
        raw = Bytes.take width bytes
        next = start + fromIntegral width
        count = fromIntegral (min next (fromIntegral (eventAnchorBytes rules)))
        anchor = hSeek handle AbsoluteSeek 0 *> Bytes.hGet handle count <* hSeek handle AbsoluteSeek next
        continue prefix = readRows rules key handle (remaining - 1) (recordRow rules key next count raw prefix : rows)

consumeRows :: Report -> Messages -> AccountStore -> Int -> [Row] -> IO (Result (Int, Bool))
consumeRows _ _ _ count [] = pure (Right (count, True))
consumeRows output messages store count (Row event cursor : rows) = receipt >>= advance
  where
    receipt = maybe invalid (fmap receiptRetryable . deliver) event
    invalid = Nothing <$ output "incoming_event_invalid" []
    deliver value = deliverOutcome messages (eventIdentifier value) (eventReason value) (eventCallback value) (eventAnswered value)
    advance (Just True) = pure (Right (count, False))
    advance _ = runExceptT (ExceptT (saveCursor store cursor) *> ExceptT rest)
    next = count + maybe 0 (const 1) event
    rest = consumeRows output messages store next rows
