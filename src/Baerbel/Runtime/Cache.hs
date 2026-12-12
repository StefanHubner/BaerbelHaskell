module Baerbel.Runtime.Cache (memoize, onceSuccess, insertBounded) where

import Baerbel.Core.Cache
    ( Cache, lookupEntry, insertEntry, insertBounded )
import Baerbel.Runtime.Concurrent ( stateMVar )
import Baerbel.Runtime.Error ( Result )
import Control.Concurrent.MVar ( MVar, modifyMVar, newMVar )
import qualified Baerbel.Runtime.Effects as Effects (monotonicSeconds)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import qualified Data.Map.Strict as Map ( empty )

memoize :: Ord key => Int -> Double -> (query -> key) -> (query -> IO (Result a)) -> IO (query -> IO (Result a))
memoize capacity ttl keyOf operation = bind <$> newMVar Map.empty
  where bind state = cachedRequest state capacity ttl keyOf operation

cachedRequest :: Ord key => MVar (Cache key a) -> Int -> Double -> (query -> key) -> (query -> IO (Result a)) -> query -> IO (Result a)
cachedRequest state capacity ttl keyOf operation query = Effects.monotonicSeconds >>= lookupNow >>= maybe load (pure . Right)
  where
    key = keyOf query
    lookupNow now = stateMVar state (lookupEntry now ttl key)
    load = loadEntry state capacity key (operation query)

loadEntry :: Ord key => MVar (Cache key a) -> Int -> key -> IO (Result a) -> IO (Result a)
loadEntry state capacity key operation = runExceptT (ExceptT operation >>= lift . remember)
  where
    remember value = Effects.monotonicSeconds >>= stateMVar state . update value
    update value now cache = (insertEntry capacity now key value cache, value)

onceSuccess :: IO (Result a) -> IO (IO (Result a))
onceSuccess operation = (`modifyMVar` resolve) <$> newMVar Nothing
  where

    resolve (Just value) = pure (Just value, Right value)
    resolve Nothing = fmap retain operation
    retain result = (either (const Nothing) Just result, result)
