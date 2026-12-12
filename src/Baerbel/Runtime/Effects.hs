module Baerbel.Runtime.Effects
  ( Run, attempt, within, runAll, withResult, monotonicSeconds ) where

import Baerbel.Runtime.Error ( Failure, Result, ioResult )
import Control.Exception ( bracket )
import Control.Monad ( join )
import Control.Monad.Trans.Except ( ExceptT(..), runExceptT )
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
import GHC.Clock ( getMonotonicTimeNSec )
import System.Timeout ( timeout )

-- Steps that stop at the first failure. A module runs them at its boundary and returns IO (Result a).
type Run = ExceptT Failure IO

attempt :: Text -> IO (Result a) -> IO (Result a)
attempt code action = join <$> ioResult code action

within :: Failure -> Int -> IO (Result a) -> IO (Result a)
within issue duration action = fromMaybe (Left issue) <$> timeout duration action

runAll :: (a -> IO (Result ())) -> [a] -> IO (Result ())
runAll action = runExceptT . mapM_ (ExceptT . action)

withResult :: IO (Result a) -> (a -> IO ()) -> (a -> IO (Result b)) -> IO (Result b)
withResult acquire release use = bracket acquire (mapM_ release) (either (pure . Left) use)

monotonicSeconds :: IO Double
monotonicSeconds = fmap ((/ 1000000000) . fromIntegral) getMonotonicTimeNSec
