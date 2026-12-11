-- The call's audio and controls as a live session sees them, whichever telephony carries the call.
module Baerbel.Runtime.Port.Media (Media(..), LiveControls(..)) where

import Baerbel.Core.AudioMetrics (AudioDelivery)
import Baerbel.Core.Error (Result)
import Baerbel.Core.Live (LiveConfig)
import Data.Aeson (Value)
import qualified Data.ByteString as BS
import Data.Text (Text)

data Media = Media
  { receiveAudio :: IO (Result (Maybe BS.ByteString))
  , sendAudio :: BS.ByteString -> IO (Result AudioDelivery)
  , finishCall :: IO (Result ())
  , observeEvent :: Value -> IO ()
  , muteInput :: IO Bool
  , beforeTool :: (Value -> IO (Result ())) -> Text -> IO (Result ())
  , installControls :: LiveControls -> IO ()
  , observeInputAudio :: BS.ByteString -> IO ()
  , afterTool :: Text -> Value -> IO ()
  , mediaPaused :: IO Bool
  , mediaEpoch :: IO Int, progressSuppressed :: IO Bool
  }

data LiveControls = LiveControls
  { playAnnouncement :: LiveConfig -> Text -> Int -> Bool -> IO (Result Bool)
  , hasPendingTools :: Text -> IO Bool
  , stopSession :: IO ()
  }
