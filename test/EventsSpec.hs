{-# LANGUAGE TupleSections #-}
module EventsSpec (spec) where

import Baerbel.Runtime.Events
import Baerbel.Core.Error (Result, failure)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Messages (Messages(..))
import Baerbel.Core.SMS (Receipt(..), Delivery(..))
import Data.ByteString (ByteString)
import qualified Data.ByteString as Bytes
import Data.IORef
import Data.Text (Text)
import System.Directory (renameFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import TestDatabase (withTestAccount)
import TestSupport (withRule)

spec :: Spec
spec = describe "durable PBX event replay" $ sequence_
  [ it "leaves an incomplete final record for the next poll" $ withReader $ \source poll seen -> sequence_
      [ Bytes.writeFile source (record "42.1" <> "incoming-v1,42.2,1730000000")
      , poll `shouldReturn` Right 1
      , Bytes.appendFile source ",allowed,+447700900123,SCREENING,0\n"
      , poll `shouldReturn` Right 1
      , seen `shouldReturn` ["42.1", "42.2"]
      ]
  , it "follows inode identity through rename/create rotation" $ checkReplacement rotate
  , it "detects rewritten contents even when the same inode is still long enough" $ checkReplacement (const (pure ()))
  , it "checkpoints malformed complete records and emits only a fixed diagnostic" $ newIORef [] >>= checkDiagnostic
  , it "does not checkpoint an event when durable reservation requests retry" $ newIORef True >>= checkRetry
  , it "rejects an oversized unterminated record without advancing the cursor" $ withEvents oversized
  ]
  where
    rotate source = renameFile source (source <> ".1")
    checkReplacement prepare = withReader $ \source poll seen -> sequence_
      [ Bytes.writeFile source (record "42.1")
      , poll `shouldReturn` Right 1
      , prepare source
      , Bytes.writeFile source (record "42.2")
      , poll `shouldReturn` Right 1
      , seen `shouldReturn` ["42.1", "42.2"]
      ]
    checkDiagnostic events = withEvents $ \_ source poll seen ->
      let report name fields = modifyIORef' events (<> [(name, fields)])
          readNext = poll report (recorder seen)
      in sequence_
        [ Bytes.writeFile source ("bad,private,record\n" <> record "42.1")
        , readNext `shouldReturn` Right 1
        , readNext `shouldReturn` Right 0
        , readIORef events `shouldReturn` [("incoming_event_invalid", [])]
        , readIORef seen `shouldReturn` ["42.1"]
        ]
    checkRetry first = withEvents $ \_ source poll seen ->
      let messages = (recorder seen) {deliverOutcome = retryOnce first seen}
      in sequence_
        [ Bytes.writeFile source (record "42.1" <> record "42.2")
        , poll quiet messages `shouldReturn` Right 0
        , poll quiet messages `shouldReturn` Right 2
        , readIORef seen `shouldReturn` ["42.1", "42.1", "42.2"]
        ]
    oversized rules source poll seen =
      let bytes = Bytes.replicate (eventMaximumLine rules + 1) 65
          readNext = poll quiet (recorder seen)
      in sequence_
        [ Bytes.writeFile source bytes
        , readNext `shouldReturn` Left (failure "incoming_event_record_too_large")
        , Bytes.writeFile source (record "42.1")
        , readNext `shouldReturn` Right 1
        ]

withReader :: (FilePath -> IO (Result Int) -> IO [Text] -> Expectation) -> Expectation
withReader check = withEvents $ \_ source poll seen -> check source (poll quiet (recorder seen)) (readIORef seen)

withEvents :: (EventRules -> FilePath -> (Report -> Messages -> IO (Result Int)) -> IORef [Text] -> Expectation) -> Expectation
withEvents check = withRule "incoming_events" "reader" fixture
  where
    fixture rules = withSystemTempDirectory "baerbel-events" $ \dir -> withTestAccount (run rules (dir </> "events.csv"))
    run rules source store _ = newIORef [] >>= check rules source poll
      where poll report messages = pollEvents rules report messages source store

record :: ByteString -> ByteString
record ident = "incoming-v1," <> ident <> ",1730000000,allowed,+447700900123,SCREENING,0\n"

quiet :: Report
quiet _ _ = pure ()

recorder :: IORef [Text] -> Messages
recorder seen = Messages (const (pure Nothing)) (const (pure ()))
  (\_ _ -> pure ()) (\_ _ -> pure ()) (\_ _ -> pure ())
  (\_ _ _ _ _ -> pure accepted) outcome
  where outcome ident _ _ _ = accepted <$ modifyIORef' seen (<> [ident])

accepted :: Receipt
accepted = Receipt Sent Nothing Nothing

retryOnce :: IORef Bool -> IORef [Text] -> Text -> Text -> Maybe Text -> Bool -> IO Receipt
retryOnce first seen ident _ _ _ =
  atomicModifyIORef' first (False,) >>= \retry ->
    let receipt | retry = Receipt Failed Nothing (Just True)
                | otherwise = accepted
    in receipt <$ modifyIORef' seen (<> [ident])
