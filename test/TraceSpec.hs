module TraceSpec (spec) where

import Baerbel.Runtime.Store.Database (AccountStore(..))
import Baerbel.Runtime.Trace (withTrace)
import Data.Aeson ((.=))
import Data.Text (Text)
import Database.PostgreSQL.Simple (execute_, query_)
import TestDatabase (withTestAccount)
import Test.Hspec

spec :: Spec
spec = describe "call trace" $
  it "keeps an account's events in order, drops old ones and leaves out the service's own" $ withTestAccount $ \store connection -> do
    _ <- execute_ connection "INSERT INTO call_trace (user_id,at,event,fields) VALUES ('test',now()-interval '15 days','old','{}'),('test',now()-interval '13 days','recent','{}')"
    let spoken report = mapM_ (\word -> report "live_transcript" ["account" .= test, "call_id" .= call, "delta" .= word]) (["Grüß", " dich"] :: [Text])
        test = "test" :: Text
        call = "call-1" :: Text
    withTrace (accountDatabase store) 14 (\_ _ -> pure ()) (\report -> report "server_started" [] >> spoken report)
    rows <- query_ connection "SELECT event, call_id, fields::text FROM call_trace ORDER BY id"
    rows `shouldBe`
      ([ ("recent", Nothing, "{}"), ("live_transcript", Just call, "{\"delta\": \"Grüß\"}")
       , ("live_transcript", Just call, "{\"delta\": \" dich\"}") ] :: [(Text, Maybe Text, Text)])
