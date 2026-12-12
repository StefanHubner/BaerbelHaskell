{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.EndCall
  ( EndConfig(..), EndContext(..), EndEffects(..), EndReason(..)
  , parseEndReason, checkEndRequest, executeEndCall, requestEndCall
  ) where

import Baerbel.Core.EndCall
import Baerbel.Core.Error ( Result, orFailure )
import Baerbel.Runtime.Port.Media (LiveControls)
import Baerbel.Core.JSON ( resultValue )
import Data.Aeson ( Value )
import Data.Text ( Text )
import System.Timeout ( timeout )

data EndEffects = EndEffects
  { announceFarewell :: Text -> Text -> IO (Result Bool)
  , terminateCall :: IO (Result ())
  , markEnded :: IO ()
  }

requestEndCall :: IO (Maybe LiveControls) -> Value -> (LiveControls -> EndReason -> IO (Result Value)) -> IO (Result Value)
requestEndCall controls args execute = controls >>= either (pure . Left) (uncurry execute) . request
  where request installed = (,) <$> orFailure "end_call_unavailable" installed <*> parseEndReason args

executeEndCall :: EndConfig -> IO EndContext -> EndEffects -> EndReason -> IO (Result Value)
executeEndCall cfg snapshot effects reason = snapshot >>= either (pure . Left) finish . check
  where
    check context = checkEndRequest context reason
    finish _ = timeout (endTimeoutMicros cfg) farewell >>= complete
    farewell = announceFarewell effects (endFarewellText cfg) (endCompletionText cfg)
    complete (Just (Right False)) = pure (Right (resultValue "caller_interrupted_continue_conversation"))
    complete _ = Right (resultValue "call_ending") <$ (terminateCall effects *> markEnded effects)
