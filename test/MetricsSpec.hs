module MetricsSpec (spec) where

import Baerbel.Core.AudioMetrics
import Baerbel.Runtime.Port.AudioSocket (SocketRules(..), readPacket, Packet(..), PacketKind(Audio))
import Baerbel.Core.Error (failure)
import Baerbel.Runtime.Config (rule)
import TestSupport (withLocalSettings, expectResult)
import Baerbel.Runtime.Port.Media (Media(..))
import Baerbel.Runtime.ManagedMedia (newRegistry, withManaged, ManagedCall(..))
import Baerbel.Runtime.Ringback (withRingback)
import Baerbel.Runtime.Server (socketMedia)
import Control.Exception (bracket)
import Data.Aeson (object, (.=))
import qualified Data.ByteString as BS
import Data.Text (Text)
import Network.Socket (Socket, socketPair, Family(AF_UNIX), SocketType(Stream), defaultProtocol, close, setSocketOption, SocketOption(SendBuffer))
import Test.Hspec

spec :: Spec
spec =
  describe "Delivered telephone audio metrics" $ sequence_
    [ it "ignores paused/ringback suppression and deferred preview frames" $
        let initial = emptyMetrics 1000000000
        in sequence_
          [ recordDelivery 1020000000 Suppressed True initial `shouldBe` (initial, [])
          , recordDelivery 1020000000 Deferred True initial `shouldBe` (initial, [])
          ]
    , it "distinguishes first delivered silence from first audible speech once" $
        let initial = emptyMetrics 1000000000
            (silent, first) = recordDelivery 1012345678 Delivered False initial
            (speech, second) = recordDelivery 1045678901 Delivered True silent
            (later, repeated) = recordDelivery 1050000000 Delivered True speech
        in sequence_
          [ first `shouldBe` [AudioStarted 12.35]
          , second `shouldBe` [SpeechStarted 45.68]
          , repeated `shouldBe` []
          , metricsOutputFrames later `shouldBe` 3
          , metricsFirstAudioMS later `shouldBe` Just 12.35
          , metricsFirstSpeechMS later `shouldBe` Just 45.68
          ]
    , it "reports the original frame-clock and queue high-water units" $
        let initial = emptyMetrics 0
            input = foldr ($) initial (replicate 3 recordInputFrame)
            queued = recordQueueDepth 1 (recordQueueDepth 5 input)
            (played, _) = recordDelivery 20000000 Delivered True queued
            expected = object ["type" .= ("phone.call_summary" :: Text), "input_audio_ms" .= (60 :: Int),
              "output_audio_ms" .= (20 :: Int), "max_output_queue_ms" .= (100 :: Int),
              "first_audio_ms" .= (20 :: Int), "first_non_silent_audio_ms" .= (20 :: Int)]
        in summaryValue 20000 played `shouldBe` expected
    , it "marks a completed AudioSocket write as delivered and a paused write as suppressed" $ withPair $ \client peer ->
        let pcm = BS.replicate 320 0
        in checkMedia (SocketRules 5000000 5000000) "call" client $ \managed -> sequence_
          [ sendAudio (managedMedia managed) pcm `shouldReturn` Right Delivered
          , readPacket peer `shouldReturn` Right (Packet Audio pcm)
          , pauseManaged managed
          , sendAudio (managedMedia managed) pcm `shouldReturn` Right Suppressed
          ]
    , it "bounds a blocked managed telephone write by the configured transport deadline" $ withPair $ \client _ ->
        let limits = SocketRules 5000000 20000
            pcm = BS.replicate 64000 1
        in setSocketOption client SendBuffer 1024 *> checkMedia limits "blocked" client (\managed ->
          sendAudio (managedMedia managed) pcm `shouldReturn` Left (failure "audiosocket_write_timeout"))
    , it "suppresses model silence while startup ringback is still active" $ withPair $ \client _ ->
        withLocalSettings $ \settings ->
          let transport = socketMedia (SocketRules 5000000 5000000) client (const (pure ()))
              silence = BS.replicate 320 0
              check rules = withRingback rules transport (`sendAudio` silence) `shouldReturn` Right Suppressed
          in expectResult check (rule settings "startup_ringback" "playback")
    ]

checkMedia :: SocketRules -> Text -> Socket -> (ManagedCall -> Expectation) -> Expectation
checkMedia limits key client check = newRegistry limits 30000000 >>= \registry ->
  withManaged registry key client (fmap Right . check) `shouldReturn` Right ()

withPair :: (Socket -> Socket -> IO ()) -> IO ()
withPair action = bracket create finish (uncurry action)
  where
    create :: IO (Socket, Socket)
    create = socketPair AF_UNIX Stream defaultProtocol
    finish :: (Socket, Socket) -> IO ()
    finish (client, peer) = close client >> close peer
