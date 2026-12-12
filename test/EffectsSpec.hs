module EffectsSpec (spec) where

import Baerbel.Runtime.Effects (attempt, runAll, withResult, within)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Control.Concurrent.Async (withAsync, cancel, waitCatch)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.Either (isLeft)
import Data.IORef (newIORef, modifyIORef', readIORef)
import Test.Hspec

spec :: Spec
spec = describe "shared execution boundaries" $ sequence_
  [ it "stops a sequence before later effects and retains uncertainty" $
      newIORef [] >>= \calls ->
        let issue = Failure "unconfirmed_delivery" True
            operation n = outcome n <$ modifyIORef' calls (<> [n])
            outcome :: Int -> Result ()
            outcome 2 = Left issue
            outcome _ = Right ()
        in sequence_
          [ runAll operation [1, 2, 3] `shouldReturn` Left issue
          , readIORef calls `shouldReturn` [1, 2]
          ]
  , it "does not use or release a failed acquisition" $
      checkResource (Left (failure "unavailable")) (Right ()) (Left (failure "unavailable")) []
  , it "releases once when an acquired operation returns a failure" $
      checkResource (Right ()) (Left (failure "failed")) (Left (failure "failed")) ["use", "release"]
  , it "preserves cancellation through the exception boundary and releases once" cancellation
  , it "retains the configured uncertainty on timeout" $
      newEmptyMVar >>= \blocked ->
        let issue = Failure "delivery_timeout" True
            action = attempt "io_failed" (takeMVar blocked) :: IO (Result ())
        in within issue 1000 action `shouldReturn` Left issue
  ]

checkResource :: Result () -> Result () -> Result () -> [String] -> Expectation
checkResource acquired result expected order = newIORef [] >>= verify
  where
    verify calls = (withResult (pure acquired) release use `shouldReturn` expected) *> (readIORef calls `shouldReturn` order)
      where
        release () = record "release"
        use () = result <$ record "use"
        record name = modifyIORef' calls (<> [name])

cancellation :: Expectation
cancellation =
  ((,,) <$> newEmptyMVar <*> newEmptyMVar <*> newIORef (0 :: Int)) >>= \(started, blocked, released) ->
    let acquire = pure (Right ())
        release () = modifyIORef' released (+ 1)
        use () = putMVar started () >> takeMVar blocked :: IO (Result ())
        operation = attempt "io_failed" (withResult acquire release use)
    in sequence_
      [ withAsync operation $ \worker -> sequence_
          [ takeMVar started
          , cancel worker
          , waitCatch worker >>= (`shouldSatisfy` isLeft)
          ]
      , readIORef released `shouldReturn` 1
      ]
