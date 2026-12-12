{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Pin
  ( PinConfig(..), PinRules(..), PinState(..), PinGate(..), emptyPinState, keypadStep
  , parsePinHash, verifyPin, newPinGate
  ) where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.Pin
import Control.Concurrent.Async ( Async, async, cancel )
import Control.Concurrent.MVar ( MVar, newMVar, modifyMVar_ )
import Control.Concurrent.STM
    ( atomically,
      check,
      STM,
      TVar,
      newTVarIO,
      readTVar,
      readTVarIO,
      writeTVar,
      modifyTVar',
      stateTVar )
import Control.Exception ( evaluate, mask, finally )
import Control.Monad ( when, unless )
import Data.Aeson ( Value )
import Data.Text ( Text )
import GHC.Clock ( getMonotonicTimeNSec )
import System.Timeout ( timeout )
import qualified Data.ByteString as BS
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)

type PinTask = MVar (Maybe (Async ()))

data PinGate = PinGate
  { feedDigit :: BS.ByteString -> IO ()
  , collecting :: IO Bool
  , prepareTool :: (Value -> IO (Result ())) -> Text -> IO (Result ())
  , closePin :: IO ()
  }

newPinGate :: Maybe PinConfig -> IO PinGate
newPinGate Nothing = pure (PinGate (const (pure ())) (pure False) (\_ _ -> pure (Right ())) (pure ()))
newPinGate (Just cfg) = gate <$> newTVarIO emptyPinState <*> newTVarIO 0 <*> newTVarIO False
  <*> newTVarIO Nothing <*> newTVarIO False <*> newMVar Nothing
  where
    gate state deadline closed notifier checking task = PinGate feed active protect close
      where
        active = isCollecting state deadline closed
        feed = handleDigit cfg state deadline closed notifier checking task
        protect send name = atomically (writeTVar notifier (Just send)) *> protectTool cfg state deadline closed send name
        close = atomically (writeTVar closed True *> writeTVar state emptyPinState *> writeTVar deadline 0)
          *> modifyMVar_ task (fmap (const Nothing) . mapM_ cancel)

nowMicros :: IO Integer
nowMicros = micros <$> getMonotonicTimeNSec
  where micros nanos = fromIntegral nanos `div` 1000

isCollecting :: TVar PinState -> TVar Integer -> TVar Bool -> IO Bool
isCollecting state deadline closed =
  active <$> nowMicros <*> readTVarIO state <*> readTVarIO deadline <*> readTVarIO closed
  where active now current expires stopped = not stopped && not (pinUnlocked current) && now < expires

handleDigit :: PinConfig -> TVar PinState -> TVar Integer -> TVar Bool -> TVar (Maybe (Value -> IO (Result ()))) -> TVar Bool -> PinTask -> BS.ByteString -> IO ()
handleDigit cfg state deadline closed notifier checking task digit = allowed >>= flip when submit
  where
    allowed = (&&) <$> isCollecting state deadline closed <*> (not <$> readTVarIO checking)
    submit = atomically (applyDigit limit state digit) >>= mapM_ verify
    limit = pinMaximumDigits (pinRules cfg)
    verify = launchCheck closed checking task . checkSubmission cfg state deadline closed notifier

launchCheck :: TVar Bool -> TVar Bool -> PinTask -> IO () -> IO ()
launchCheck closed checking task action = mask $ \restore ->
  modifyMVar_ task (startCheck closed checking (restore action))

startCheck :: TVar Bool -> TVar Bool -> IO () -> Maybe (Async ()) -> IO (Maybe (Async ()))
startCheck closed checking action previous = atomically (claimCheck closed checking) >>= start
  where
    start False = pure previous
    start True = Just <$> async (finally action cleanup)
    cleanup = atomically (writeTVar checking False)

claimCheck :: TVar Bool -> TVar Bool -> STM Bool
claimCheck closed checking = readTVar closed >>= claim
  where
    claim True = pure False
    claim False = readTVar checking >>= acquire
    acquire True = pure False
    acquire False = True <$ writeTVar checking True

applyDigit :: Int -> TVar PinState -> BS.ByteString -> STM (Maybe BS.ByteString)
applyDigit limit state digit = stateTVar state apply
  where
    apply current = let (updated, submission) = keypadStep limit digit current
                    in (submission, updated)

checkSubmission :: PinConfig -> TVar PinState -> TVar Integer -> TVar Bool -> TVar (Maybe (Value -> IO (Result ()))) -> BS.ByteString -> IO ()
checkSubmission cfg state deadline closed notifier digits = nowMicros >>= publish
  where
    publish now = evaluate (pinAccepted cfg digits) >>= complete (now + fromIntegral (pinWindowMicros (pinRules cfg)))
    complete expires valid = (notify valid >>= atomically . update expires valid)
      *> unless valid (notifyIncorrect cfg state deadline closed notifier)
    notify True = notifyPin closed notifier (pinVerified cfg)
    notify False = pure (Right ())
    update expires valid outcome = readTVar closed >>= save
      where
        save stopped = writeTVar closed unavailable *> writeTVar state next *> writeTVar deadline expiry
          where
            unavailable = stopped || outcome /= Right ()
            (next, expiry) = verifiedState expires valid unavailable

notifyIncorrect :: PinConfig -> TVar PinState -> TVar Integer -> TVar Bool -> TVar (Maybe (Value -> IO (Result ()))) -> IO ()
notifyIncorrect cfg state deadline closed notifier = notifyPin closed notifier (pinIncorrect cfg) >>= reset
  where
    reset (Right ()) = pure ()
    reset (Left _) = atomically (writeTVar state emptyPinState *> writeTVar deadline 0)

notifyPin :: TVar Bool -> TVar (Maybe (Value -> IO (Result ()))) -> Value -> IO (Result ())
notifyPin closed notifier event = ((,) <$> readTVarIO notifier <*> readTVarIO closed) >>= notify
  where
    notify (_, True) = pure (Right ())
    notify (Nothing, _) = pure (Left (failure "pin_unavailable"))
    notify (Just send, _) = send event

protectTool :: PinConfig -> TVar PinState -> TVar Integer -> TVar Bool -> (Value -> IO (Result ())) -> Text -> IO (Result ())
protectTool cfg state deadline closed send name = ((,) <$> readTVarIO state <*> readTVarIO closed) >>= protect
  where
    protect (_, True) = pure (Left (failure "pin_unavailable"))
    protect (current, _)
      | needsPin cfg current name = requestPin cfg state deadline closed send
      | otherwise = pure (Right ())

requestPin :: PinConfig -> TVar PinState -> TVar Integer -> TVar Bool -> (Value -> IO (Result ())) -> IO (Result ())
requestPin cfg state deadline closed send = (nowMicros >>= open) *> runExceptT (prompt *> verified)
  where
    open now = atomically (writeTVar state emptyPinState *> writeTVar deadline expires)
      where expires = now + fromIntegral (pinWindowMicros (pinRules cfg))
    prompt = ExceptT (send (pinPrompt cfg))
    verified = ExceptT (waitVerified state deadline closed)

waitVerified :: TVar PinState -> TVar Integer -> TVar Bool -> IO (Result ())
waitVerified state deadline closed = remaining >>= wait >>= maybe expired pure
  where
    remaining = duration <$> nowMicros <*> readTVarIO deadline
    duration now expires = max 1 (fromIntegral (expires - now))
    wait micros = timeout micros (atomically (awaitPin state closed))
    expired = isCollecting state deadline closed >>= finish
    finish True = waitVerified state deadline closed
    finish False = Left (failure "pin_entry_expired") <$ atomically (modifyTVar' state clear)
    clear current = current {pinDigits = BS.empty}

awaitPin :: TVar PinState -> TVar Bool -> STM (Result ())
awaitPin state closed = readTVar closed >>= await
  where
    await True = pure (Left (failure "pin_unavailable"))
    await False = Right () <$ (readTVar state >>= check . pinUnlocked)
