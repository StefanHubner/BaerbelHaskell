module PinVerificationSpec (spec) where

import Baerbel.Core.Error (failure)
import Baerbel.Runtime.Pin (PinConfig(..), PinGate(..), PinRules(..), newPinGate, parsePinHash)
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Data.Aeson (Value(..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, expectationFailure, shouldReturn)
import qualified Data.ByteString as Bytes

spec :: Spec
spec = describe "verified PIN handoff" $ sequence_
  [ it "publishes verification before releasing the pending tool, once per call" ordering
  , it "keeps the gate closed when the verified-state notification fails" failedNotification
  , it "cancels a blocked verification notification without releasing the tool" cancelledNotification
  ]

withGate :: IO a -> (PinGate -> a -> IO ()) -> IO ()
withGate setup action = either (expectationFailure . show) open (parsePinHash encoded)
  where
    open hash = bracket (newPinGate (Just (config hash))) closePin run
    run gate = setup >>= action gate
    config = PinConfig (PinRules ["gmail_"] 60000000 4 8) (String "prompt") (String "incorrect") (String "verified")

encoded :: Text
encoded = "pbkdf2_sha256:600000:abababababababababababababababab:fc1b8ef76285a4b6ff59805b7fcaee34702d5054376d15a96e02105daaef3ee1"

submit :: PinGate -> IO ()
submit gate = mapM_ (feedDigit gate . Bytes.singleton) (Bytes.unpack "5678#")

ordering :: IO ()
ordering = withGate signals exercise
  where
    signals = (,,,) <$> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar <*> newIORef []
    exercise gate (prompted, verifying, release, notices) =
      let notify event = modifyIORef' notices (<> [event]) >> deliver event
          deliver (String "prompt") = Right () <$ putMVar prompted ()
          deliver _ = Right () <$ (putMVar verifying () *> takeMVar release)
          guard = prepareTool gate notify "gmail_search"
      in withAsync guard $ \pending -> sequence_
        [ takeMVar prompted >> submit gate >> takeMVar verifying
        , timeout 20000 (wait pending) `shouldReturn` Nothing
        , collecting gate `shouldReturn` True
        , putMVar release ()
        , wait pending `shouldReturn` Right ()
        , prepareTool gate notify "gmail_read" `shouldReturn` Right ()
        , readIORef notices `shouldReturn` [String "prompt", String "verified"]
        ]

failedNotification :: IO ()
failedNotification = withGate signals exercise
  where
    signals = newEmptyMVar
    exercise gate prompted =
      let notify (String "prompt") = Right () <$ putMVar prompted ()
          notify _ = pure (Left (failure "synthetic_notification_failed"))
      in withAsync (prepareTool gate notify "gmail_search") $ \pending -> sequence_
        [ takeMVar prompted >> submit gate
        , timeout 5000000 (wait pending) `shouldReturn` Just (Left (failure "pin_unavailable"))
        , collecting gate `shouldReturn` False
        , prepareTool gate notify "gmail_read" `shouldReturn` Left (failure "pin_unavailable")
        ]

cancelledNotification :: IO ()
cancelledNotification = withGate signals exercise
  where
    signals = (,,) <$> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar
    exercise gate (prompted, verifying, block) =
      let notify (String "prompt") = Right () <$ putMVar prompted ()
          notify _ = putMVar verifying () >> takeMVar block
      in withAsync (prepareTool gate notify "gmail_search") $ \pending -> sequence_
        [ takeMVar prompted >> submit gate >> takeMVar verifying
        , timeout 500000 (closePin gate) `shouldReturn` Just ()
        , wait pending `shouldReturn` Left (failure "pin_unavailable")
        , collecting gate `shouldReturn` False
        ]
