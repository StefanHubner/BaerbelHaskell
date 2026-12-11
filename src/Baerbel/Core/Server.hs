module Baerbel.Core.Server (ServerRules(..), serverRules) where

import Baerbel.Core.Config (Settings, rule, setting)
import Baerbel.Core.Error (Result)
import Data.Aeson (FromJSON)
import Data.Text (Text)
import qualified Data.Text as Text

-- Where the phone service listens and logs, read once at startup.
data ServerRules = ServerRules
  { listenHost :: String, ownerListen :: String, incomingListen :: String, homeListen :: String
  , connections :: Int, traceDays :: Int, logFile :: Maybe FilePath }

serverRules :: Settings -> Result ServerRules
serverRules settings = ServerRules <$> runtime "host" <*> runtime "owner_port" <*> runtime "incoming_port"
  <*> runtime "home_port" <*> runtime "max_connections" <*> runtime "trace_days" <*> pure logged
  where
    runtime :: FromJSON a => Text -> Result a
    runtime = rule settings "runtime"
    path = setting settings "PHONE_ASSISTANT_LOG_FILE"
    logged | Text.null path = Nothing
           | otherwise = Just (Text.unpack path)
