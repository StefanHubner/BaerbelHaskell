{-# LANGUAGE LambdaCase #-}
module LiveCloseSpec (spec) where

import Baerbel.Core.Config (User(..), resolveSettings)
import Baerbel.Core.Error (failure)
import Baerbel.Core.Live (LiveConfig(..), closedStatus)
import Baerbel.Core.Protocol (closeCommand)
import Baerbel.Core.Session (announcementConfig)
import Baerbel.Runtime.Live (closeSession)
import Control.Concurrent.Async (AsyncCancelled, cancel, link, waitCatch, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, fromException)
import Control.Monad (void)
import Data.Aeson (Value, decodeStrict', encode, object, (.=))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Network.Socket (Family(AF_UNIX), SocketType(Stream), close, defaultProtocol, socketPair)
import System.Timeout (timeout)
import Test.Hspec
import qualified Data.ByteString as Bytes
import qualified Data.Map.Strict as Map
import qualified Network.WebSockets as WS
import TestSupport (settingsCall, withGlobal)

spec :: Spec
spec = describe "Live provider finalization" $ sequence_
  [ it "uses configured close budgets capped by the provider timeout" $ withGlobal $ \global ->
      let settings = resolveSettings global (User (Map.singleton "OPENAI_TIMEOUT_SECONDS" "2"))
          budgets cfg = (liveCloseMicros cfg, liveStartupCloseMicros cfg)
      in fmap (budgets . (`announcementConfig` "")) (settingsCall settings) `shouldBe` Right (2000000, 100000)
  , it "keeps both speakers’ final transcript deltas while waiting for final usage" $ withConfig closeWithUsage
  , it "times out without inventing provider finalization" $ withConfig closeTimeout
  , it "only sends close after failed startup without waiting for an acknowledgement" $ withConfig startupClose
  , it "does not send another close after an already finalized session" $ withConfig alreadyClosed
  , it "returns operational peer closure as a value" $ withConfig $ \cfg ->
      let server conn = void (readCommand conn) >> WS.sendClose conn ("finished" :: Text)
          client conn = closeSession cfg True False conn discard `shouldReturn` Left (failure "websocket_transport_failed")
      in withPeer server client
  , it "preserves cancellation while waiting for final usage" $ withConfig cancellation
  ]

closeWithUsage :: LiveConfig -> Expectation
closeWithUsage cfg = ((,) <$> newEmptyMVar <*> newIORef []) >>= exercise
  where
    exercise (received, events) =
      let server conn = readCommand conn >>= putMVar received >> sendAcknowledgement conn
          client conn = sequence_
            [ closeSession cfg True False conn (\event -> modifyIORef' events (event :)) `shouldReturn` Right (Just acknowledgement)
            , takeMVar received `shouldReturn` Just closeCommand
            , readIORef events `shouldReturn` [finalSpeech, finalReply]
            ]
      in sequence_
        [ withPeer server client
        , closedStatus acknowledgement `shouldBe` (True, Just usage)
        ]

closeTimeout :: LiveConfig -> Expectation
closeTimeout cfg = newEmptyMVar >>= exercise
  where
    exercise blocked =
      let server conn = void (readCommand conn) >> takeMVar blocked
          client conn = closeSession cfg True False conn discard `shouldReturn` Left (failure "live_close_timeout")
      in withPeer server client

startupClose :: LiveConfig -> Expectation
startupClose cfg = newEmptyMVar >>= exercise
  where
    exercise received =
      let server conn = readCommand conn >>= putMVar received
          client conn = sequence_
            [ closeSession cfg False False conn discard `shouldReturn` Right Nothing
            , takeMVar received `shouldReturn` Just closeCommand
            ]
      in withPeer server client

alreadyClosed :: LiveConfig -> Expectation
alreadyClosed cfg = newEmptyMVar >>= exercise
  where
    exercise received =
      let server conn = timeout 20000 (readCommand conn) >>= putMVar received
          client conn = sequence_
            [ closeSession cfg True True conn discard `shouldReturn` Right Nothing
            , takeMVar received `shouldReturn` Nothing
            ]
      in withPeer server client

acknowledgement :: Value
acknowledgement = object ["type" .= ("session.closed" :: Text), "usage" .= usage]

usage :: Value
usage = object ["total_tokens" .= (7 :: Int)]

finalSpeech :: Value
finalSpeech = object ["type" .= ("session.input_transcript.delta" :: Text), "delta" .= ("until four" :: Text)]

finalReply :: Value
finalReply = object ["type" .= ("session.output_transcript.delta" :: Text), "delta" .= ("finished" :: Text)]

discard :: Value -> IO ()
discard _ = pure ()

sendAcknowledgement :: WS.Connection -> IO ()
sendAcknowledgement conn =
  let unrelated = object ["type" .= ("session.output_audio.delta" :: Text), "delta" .= ("AA==" :: Text)]
  in mapM_ (WS.sendTextData conn . encode) [unrelated, finalReply, finalSpeech, acknowledgement]

cancellation :: LiveConfig -> Expectation
cancellation cfg =
  ((,) <$> newEmptyMVar <*> newEmptyMVar) >>= \(received, blocked) ->
    let server conn = void (readCommand conn) >> putMVar received () >> takeMVar blocked
        client conn = withAsync (closeSession cfg {liveCloseMicros = 2000000} True False conn discard) (cancelAfter received)
    in withPeer server client
  where
    cancelAfter received worker = sequence_
      [ void (takeMVar received)
      , cancel worker
      , waitCatch worker >>= \case
          Left issue -> isJust (fromException issue :: Maybe AsyncCancelled) `shouldBe` True
          Right _ -> expectationFailure "Provider-close cancellation was swallowed"
      ]

withConfig :: (LiveConfig -> Expectation) -> Expectation
withConfig action = withGlobal $ \global ->
  let settings = resolveSettings global (User Map.empty)
      configured = (`announcementConfig` "") <$> settingsCall settings
      bounded cfg = cfg {liveCloseMicros = 50000, liveStartupCloseMicros = 20000}
  in either (expectationFailure . show) (action . bounded) configured

withPeer :: (WS.Connection -> IO ()) -> (WS.Connection -> Expectation) -> Expectation
withPeer server client = bracket create release run
  where
    create = socketPair AF_UNIX Stream defaultProtocol
    release (first, second) = close first >> close second
    run (first, second) = withAsync (serve first) $ \worker -> sequence_
      [ link worker
      , WS.runClientWithSocket second "localhost" "/" WS.defaultConnectionOptions [] client
      ]
    serve socket = WS.makePendingConnection socket WS.defaultConnectionOptions >>= WS.acceptRequest >>= server

readCommand :: WS.Connection -> IO (Maybe Value)
readCommand conn = decodeStrict' <$> (WS.receiveData conn :: IO Bytes.ByteString)
