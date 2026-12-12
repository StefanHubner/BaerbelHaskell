{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Telephony.Incoming
  ( IncomingControl(..), openIncoming, bindIncoming ) where

import Baerbel.Core.CallState (CallState, initialCall, requestForward, forwardResult, requestTerminate)
import Baerbel.Core.Error ( Failure(..), Result, failure )
import Baerbel.Core.Incoming
    ( trustedEndpoint, callbackNumber, remainingBudget )
import Baerbel.Core.Routing (Permission(Screening))
import Baerbel.Core.Telephony
import Baerbel.Runtime.Port.AMI (Channel(channelMessageOnly), Message, incomingChannel, AMI(..), connectAMI, getVariable, hangup, redirect, setVariables)
import Baerbel.Runtime.Effects (Run)
import Control.Concurrent (MVar, newMVar, modifyMVar)
import Control.Exception (finally)
import Control.Monad ( void )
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
    bind ami = runExceptT (bindIncoming ami handoffs identifier pause) >>= finish
      where
        finish result@(Left _) = result <$ amiClose ami
        finish result = pure result

incomingStatuses :: AMI -> IO (Result [Message])
incomingStatuses ami = amiAction ami "Status" [("Variables", "PA_CALL_ID,PA_PERMISSION,PA_OWNER_AUTHORIZED,PA_INCOMING_MODE")] (Just "StatusComplete")

bindIncoming :: AMI -> Handoffs -> Text -> IO () -> Run IncomingControl
bindIncoming ami handoffs identifier pause =
  ExceptT (incomingStatuses ami) >>= except . incomingChannel identifier >>= verify
  where
    verify channel = ExceptT (getVariable ami channel "CHANNEL(endpoint)") >>= open
      where
        open endpoint
          | trustedEndpoint channel endpoint = configureIncoming ami handoffs identifier pause channel
          | otherwise = except (Left (failure "incoming_untrusted_endpoint"))

configureIncoming :: AMI -> Handoffs -> Text -> IO () -> Channel -> Run IncomingControl
configureIncoming ami handoffs identifier pause channel =
  (build <$> enabled <*> budget <*> callback <*> state) >>= except
  where
    readVar = ExceptT . getVariable ami channel
    enabled = (== "1") <$> readVar "GLOBAL(PA_INCOMING_MESSAGES_ENABLED)"
    budget = readVar "TIMEOUT(absolute)" >>= except . remainingBudget
    callback = callbackNumber <$> readVar "CDR(tf_privacy)" <*> readVar "TF_CALLBACK"
    state = lift (newMVar (initialCall identifier Screening channel))
    build messages seconds number cell
      | channelMessageOnly channel && not messages = Left (failure "incoming_messages_disabled")
      | otherwise = Right (makeIncoming ami handoffs identifier pause channel cell messages seconds number)

makeIncoming :: AMI -> Handoffs -> Text -> IO () -> Channel -> MVar CallState -> Bool -> Double -> Maybe Text -> IncomingControl
makeIncoming ami handoffs identifier pause channel state messages budget callback = IncomingControl channel messages callback budget forward terminate close
  where
    forward :: Text -> IO (Result ())
    forward = forwardNative ami handoffs identifier pause channel state
    terminate :: IncomingEnd -> IO (Result ())
    terminate = terminateNative ami identifier state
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
    proceed previous = isIncomingOwned ami identifier channel >>= either (reject previous) (decide previous)
    decide previous owned = either (reject previous) (submit previous) (requestForward owned previous)
    submit _ (updated, Nothing) = pure (updated, Right ())
    submit previous (updated, Just target) = prepareHandoff handoffs channel identifier text
      >>= either (reject previous) (install previous updated target)
    reject previous problem = pure (previous, Left problem)
    install previous updated target token = setVariables ami channel [("PA_HANDOFF_ID", token)]
      >>= either (discard previous token) (const (redirectIncoming ami handoffs pause channel target token updated))
    discard previous token problem = forgetHandoff handoffs token *> reject previous problem

redirectIncoming :: AMI -> Handoffs -> IO () -> Channel -> Text -> Text -> CallState -> IO (CallState, Result ())
redirectIncoming ami handoffs pause channel target token state = pause *> redirect ami channel target >>= finish
  where
    finish result = (forwardResult result state, result) <$ discardRejected result
    discardRejected (Left issue) | failureCode issue == "ami_action_rejected" = forgetHandoff handoffs token
    discardRejected _ = pure ()

terminateNative :: AMI -> Text -> MVar CallState -> IncomingEnd -> IO (Result ())
terminateNative ami identifier state reason = modifyMVar state (terminate . requestTerminate)
  where
    terminate (updated, Nothing) = pure (updated, Right ())
    terminate (updated, Just channel) = (,) updated <$> (isIncomingOwned ami identifier channel >>= hangupOwned channel)
    hangupOwned channel (Right True) = runExceptT $
      ExceptT (setVariables ami channel [("TF_RESULT", incomingReason reason)]) *> ExceptT (hangup ami channel "21")
    hangupOwned _ _ = pure (Right ())
