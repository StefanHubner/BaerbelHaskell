{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.EndCall
  ( EndConfig(..), EndContext(..), EndEffects(..), EndReason(..)
  , parseEndReason, checkEndRequest, executeEndCall
  ) where

import Baerbel.Core.EndCall
import Baerbel.Core.Error ( Result )
import Baerbel.Core.JSON ( resultValue )
import Data.Aeson ( Value )
import Data.Text ( Text )
import System.Timeout ( timeout )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)

data EndEffects = EndEffects
  { announceFarewell :: Text -> Text -> IO (Result Bool)
  , terminateCall :: IO (Result ())
  , markEnded :: IO ()
  }

executeEndCall :: EndConfig -> IO EndContext -> EndEffects -> EndReason -> IO (Result Value)
executeEndCall cfg snapshot effects reason = runExceptT $ do
  context <- lift snapshot
  _ <- except (checkEndRequest context reason)
  ExceptT (completeCall cfg effects)

completeCall :: EndConfig -> EndEffects -> IO (Result Value)
completeCall cfg effects = do
  let farewell = announceFarewell effects (endFarewellText cfg) (endCompletionText cfg)
  spoken <- timeout (endTimeoutMicros cfg) farewell
  case spoken of
    Just (Right False) -> pure (Right (resultValue "caller_interrupted_continue_conversation"))
    _ -> do
      _ <- terminateCall effects
      markEnded effects
      pure (Right (resultValue "call_ending"))
