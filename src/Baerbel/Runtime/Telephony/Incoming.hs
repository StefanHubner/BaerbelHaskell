{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Telephony.Incoming
  ( IncomingControl(..), openIncoming ) where

import Baerbel.Core.Asterisk (screenedForwardContext)
import Baerbel.Core.CallState (Effect, CallState(callPhase), Phase(RedirectPending, Forwarded, Ended), initialCall, requestForward, forwardResult)
import Baerbel.Core.Error ( Failure(..), Result, failure )
import Baerbel.Core.Incoming
    ( trustedEndpoint, callbackNumber, remainingBudget )
import Baerbel.Core.Routing (Permission(Screening))
import Baerbel.Core.Telephony
import Baerbel.Runtime.Port.AMI (Channel(channelMessageOnly), Message, incomingChannel, AMI(..), connectAMI, getVariable, hangup, redirect, setVariables)
import Baerbel.Runtime.Effects (Run)
import Control.Concurrent (MVar, newMVar, modifyMVar)
import Control.Exception (finally)
import Control.Monad ( when, unless, void )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Text ( Text )
import Baerbel.Runtime.Telephony.Handoff (Handoffs, forgetHandoff, prepareHandoff)

data IncomingControl = IncomingControl
  { incomingNativeChannel :: Channel, incomingMessagesEnabled :: Bool
  , incomingCallback :: Maybe Text, incomingSeconds :: Double
  , forwardIncoming :: Text -> IO (Result ()), terminateIncoming :: IncomingEnd -> IO (Result ())
  , closeIncoming :: IO () }

openIncoming :: TelephonyConfig -> Handoffs -> Text -> IO () -> IO (Result IncomingControl)
openIncoming cfg handoffs identifier pause =
  runExceptT (ExceptT (connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (const (pure ()))) >>= ExceptT . bind)
  where
    bind :: AMI -> IO (Result IncomingControl)
    bind ami = do
      result <- runExceptT (bindIncoming ami handoffs identifier pause)
      either (const (amiClose ami >> pure result)) (const (pure result)) result

incomingStatuses :: AMI -> IO (Result [Message])
incomingStatuses ami = amiAction ami "Status" [("Variables", "PA_CALL_ID,PA_PERMISSION,PA_OWNER_AUTHORIZED,PA_INCOMING_MODE")] (Just "StatusComplete")

bindIncoming :: AMI -> Handoffs -> Text -> IO () -> Run IncomingControl
bindIncoming ami handoffs identifier pause = do
  statuses <- ExceptT (incomingStatuses ami)
  channel <- except (incomingChannel identifier statuses)
  endpoint <- ExceptT (getVariable ami channel "CHANNEL(endpoint)")
  unless (trustedEndpoint channel endpoint) (except (Left (failure "incoming_untrusted_endpoint")))
  configureIncoming ami handoffs identifier pause channel

configureIncoming :: AMI -> Handoffs -> Text -> IO () -> Channel -> Run IncomingControl
configureIncoming ami handoffs identifier pause channel = do
  enabled <- ExceptT (getVariable ami channel "GLOBAL(PA_INCOMING_MESSAGES_ENABLED)")
  budget <- ExceptT (getVariable ami channel "TIMEOUT(absolute)") >>= except . remainingBudget
  privacy <- ExceptT (getVariable ami channel "CDR(tf_privacy)")
  callback <- ExceptT (getVariable ami channel "TF_CALLBACK")
  state <- lift (newMVar (initialCall identifier Screening channel))
  when (channelMessageOnly channel && enabled /= "1") (except (Left (failure "incoming_messages_disabled")))
  let messages = enabled == "1"
      number = callbackNumber privacy callback
  pure (makeIncoming ami handoffs identifier pause channel state messages budget number)

makeIncoming :: AMI -> Handoffs -> Text -> IO () -> Channel -> MVar CallState -> Bool -> Double -> Maybe Text -> IncomingControl
makeIncoming ami handoffs identifier pause channel state messages budget callback = IncomingControl channel messages callback budget forward terminate close
  where
    forward :: Text -> IO (Result ())
    forward = forwardNative ami handoffs identifier pause channel state
    terminate :: IncomingEnd -> IO (Result ())
    terminate = terminateNative ami identifier channel state
    close :: IO ()
    close = void (terminate ScreeningError) `finally` amiClose ami

isIncomingOwned :: AMI -> Text -> Channel -> IO (Result Bool)
isIncomingOwned ami identifier expected = fmap (fmap valid) (incomingStatuses ami)
  where
    valid :: [Message] -> Bool
    valid messages = incomingChannel identifier messages == Right expected

forwardNative :: AMI -> Handoffs -> Text -> IO () -> Channel -> MVar CallState -> Text -> IO (Result ())
forwardNative ami handoffs identifier pause channel state text = modifyMVar state proceed
  where
    proceed :: CallState -> IO (CallState, Result ())
    proceed previous = do
      ownership <- isIncomingOwned ami identifier channel
      let requested = ownership >>= (`requestForward` previous)
      either (\problem -> pure (previous, Left problem)) (submit previous) requested
    submit :: CallState -> (CallState, [Effect]) -> IO (CallState, Result ())
    submit _ (updated, []) = pure (updated, Right ())
    submit previous (updated, _) = do
      prepared <- prepareHandoff handoffs channel identifier text
      either (\problem -> pure (previous, Left problem)) (send previous updated) prepared
    send :: CallState -> CallState -> Text -> IO (CallState, Result ())
    send previous updated token = do
      installed <- setVariables ami channel [("PA_HANDOFF_ID", token)]
      either (\problem -> forgetHandoff handoffs token >> pure (previous, Left problem)) (const (redirectIncoming ami handoffs pause channel token updated)) installed

redirectIncoming :: AMI -> Handoffs -> IO () -> Channel -> Text -> CallState -> IO (CallState, Result ())
redirectIncoming ami handoffs pause channel token state = do
  pause
  result <- redirect ami channel screenedForwardContext
  when (either ((== "ami_action_rejected") . failureCode) (const False) result) (forgetHandoff handoffs token)
  pure (forwardResult result state, result)

terminateNative :: AMI -> Text -> Channel -> MVar CallState -> IncomingEnd -> IO (Result ())
terminateNative ami identifier channel state reason = modifyMVar state proceed
  where
    proceed :: CallState -> IO (CallState, Result ())
    proceed previous | callPhase previous `elem` [RedirectPending, Forwarded, Ended] = pure (previous, Right ())
    proceed previous = do
      ownership <- isIncomingOwned ami identifier channel
      let stop | ownership == Right True = terminate
               | otherwise = pure (Right ())
      result <- stop
      pure (previous {callPhase = Ended}, result)
    terminate :: IO (Result ())
    terminate = runExceptT (ExceptT (setVariables ami channel [("TF_RESULT", incomingReason reason)]) >> ExceptT (hangup ami channel "21"))
