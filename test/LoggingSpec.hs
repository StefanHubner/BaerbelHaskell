{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module LoggingSpec (spec) where

import Baerbel.Core.Logging (projectSpeech)
import Baerbel.Runtime.Logging
import Control.Exception (bracket)
import Data.Aeson (Value(..), object, (.=), eitherDecodeStrict')
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import System.Directory (getTemporaryDirectory, removeFile, renameFile)
import System.IO (openTempFile, hClose)
import Test.Hspec

spec :: Spec
spec = sequence_
  [ it "logs rejected owner-note metadata without recording content or exposing it publicly" $
      let event = object ["type" .= ("phone.note_rejected" :: Text), "action" .= ("send" :: Text),
            "state" .= ("active" :: Text), "error" .= ("notes_pending" :: Text), "text" .= ("private note" :: Text)]
          expected = [("owner_note_rejected", ["action" .= ("send" :: Text), "state" .= ("active" :: Text), "error" .= ("notes_pending" :: Text)])]
      in sequence_
        [ projectEvent True event `shouldBe` expected
        , projectEvent False event `shouldBe` []
        ]
  , it "projects spoken text separately from metadata and omits tool arguments and results" $
      let transcript = object ["type" .= ("session.input_transcript.delta" :: Text), "delta" .= ("private transcript" :: Text)]
          tool = object ["type" .= ("phone.tool" :: Text), "tool" .= ("gmail_send" :: Text),
            "status" .= ("ok" :: Text), "arguments" .= ("private draft" :: Text), "result" .= ("private receipt" :: Text)]
      in sequence_
        [ projectEvent False transcript `shouldBe` []
        , projectEvent True transcript `shouldBe` []
        , fmap fst (projectSpeech transcript) `shouldBe` Just "live_transcript"
        , case projectEvent True tool of
            [(name, fields)] -> sequence_
              [ name `shouldBe` "live_tool"
              , lookup "arguments" fields `shouldBe` Nothing
              , lookup "result" fields `shouldBe` Nothing
              ]
            events -> expectationFailure (show events)
        ]
  , it "retains tool failure codes without logging private arguments or results" $
      let event = object ["type" .= ("phone.tool" :: Text), "tool" .= ("windguru_forecast" :: Text),
            "status" .= ("error" :: Text), "error" .= ("windguru_forecast_unavailable" :: Text),
            "arguments" .= ("private request" :: Text), "result" .= ("private response" :: Text)]
      in case projectEvent True event of
        [(_, fields)] -> sequence_
          [ lookup "error" fields `shouldBe` Just (String "windguru_forecast_unavailable")
          , lookup "arguments" fields `shouldBe` Nothing
          , lookup "result" fields `shouldBe` Nothing
          ]
        events -> expectationFailure (show events)
  , it "keeps backend lifecycle metadata but excludes public source citations" $
      let event = object ["type" .= ("response.event" :: Text), "delegation_id" .= ("delegation" :: Text),
            "event" .= object ["type" .= ("response.output_text.annotation.added" :: Text),
              "annotation" .= object ["type" .= ("url_citation" :: Text), "url" .= ("https://example.test" :: Text), "title" .= ("Source" :: Text)]]]
      in sequence_
        [ projectEvent False event `shouldBe` []
        , map fst (projectEvent True event) `shouldBe` ["live_source"]
        ]
  , it "reopens an externally rotated append log and preserves each event once" $ bracket create cleanup $ \path ->
      let rotate report = Right () <$ sequence_
            [ report "before_rotation" []
            , renameFile path (path ++ ".old")
            , report "after_rotation" []
            ]
      in sequence_
        [ withLogging (Just path) rotate `shouldReturn` Right ()
        , eventsFrom (path ++ ".old") `shouldReturn` [Right (String "before_rotation")]
        , eventsFrom path `shouldReturn` [Right (String "after_rotation")]
        ]
  ]
  where
    create :: IO FilePath
    create = getTemporaryDirectory >>= (`openTempFile` "baerbel-logging-") >>= finish
    finish (path, handle) = path <$ hClose handle
    cleanup :: FilePath -> IO ()
    cleanup path = removeFile path >> removeFile (path ++ ".old")

eventsFrom :: FilePath -> IO [Either String Value]
eventsFrom path = map decodeEvent . BSC.lines <$> BS.readFile path
  where
    decodeEvent :: BS.ByteString -> Either String Value
    decodeEvent bytes =
      eitherDecodeStrict' bytes >>= \case
        Object fields -> Right (fromMaybe Null (KM.lookup "event" fields))
        _ -> Left "Expected event object"
