{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Telephony.Handoff
  ( Handoffs, newHandoffs, prepareHandoff, forgetHandoff, claimHandoff ) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Telephony
import Baerbel.Runtime.Port.AMI (Channel, AMI(..), connectAMI, getVariable)
import Baerbel.Runtime.Concurrent ( stateMVar, updateMVar )
import Baerbel.Runtime.Effects (Run)
import Control.Concurrent (MVar, newMVar)
import Control.Exception (finally)
import Control.Monad (unless)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Text ( Text )
import qualified Baerbel.Runtime.Effects as Effects
import Baerbel.Runtime.Random (randomUUID)
import qualified Data.Map.Strict as M
import qualified Data.Text as T

data Handoffs = Handoffs TelephonyRules (MVar (M.Map Text PendingHandoff))

newHandoffs :: TelephonyRules -> IO Handoffs
newHandoffs rules = Handoffs rules <$> newMVar M.empty

prepareHandoff :: Handoffs -> Channel -> Text -> Text -> IO (Result Text)
prepareHandoff (Handoffs rules pending) channel identifier text = do
  now <- Effects.monotonicSeconds
  token <- randomUUID
  stateMVar pending (insert now token)
  where
    insert :: Double -> Text -> M.Map Text PendingHandoff -> (M.Map Text PendingHandoff, Result Text)
    insert now token records
      | M.size active >= nativeHandoffLimit rules = (active, Left (failure "incoming_handoff_capacity"))
      | T.null text || T.length text > nativeHandoffLineChars rules = (active, Left (failure "invalid_owner_handoff_line"))
      | otherwise = (M.insert token (PendingHandoff channel identifier text (now + nativeHandoffSeconds rules)) active, Right token)
      where
        active :: M.Map Text PendingHandoff
        active = M.filter ((> now) . handoffDeadline) records

forgetHandoff :: Handoffs -> Text -> IO ()
forgetHandoff (Handoffs _ pending) token = updateMVar pending (M.delete token)

claimHandoff :: TelephonyConfig -> Handoffs -> Text -> IO (Result (Maybe Text))
claimHandoff cfg (Handoffs _ pending) token = do
  now <- Effects.monotonicSeconds
  claimed <- stateMVar pending (consume now)
  maybe (pure (Right Nothing)) (verifyHandoff cfg token) claimed
  where
    consume :: Double -> M.Map Text PendingHandoff -> (M.Map Text PendingHandoff, Maybe PendingHandoff)
    consume now records = (M.delete token active, M.lookup token active)
      where
        active :: M.Map Text PendingHandoff
        active = M.filter ((> now) . handoffDeadline) records

verifyHandoff :: TelephonyConfig -> Text -> PendingHandoff -> IO (Result (Maybe Text))
verifyHandoff cfg token pending = runExceptT $ do
  ami <- ExceptT (connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (const (pure ())))
  ExceptT (runExceptT (checkHandoff ami token pending) `finally` amiClose ami)

checkHandoff :: AMI -> Text -> PendingHandoff -> Run (Maybe Text)
checkHandoff ami token pending = do
  statuses <- ExceptT (amiAction ami "Status" [("Variables", "PA_CALL_ID,PA_PERMISSION,PA_OWNER_AUTHORIZED,PA_INCOMING_MODE,PA_HANDOFF_ID,PA_HANDOFF_PARENT")] (Just "StatusComplete"))
  channel <- except (handoffChannel token pending statuses)
  endpoint <- ExceptT (getVariable ami channel "CHANNEL(endpoint)")
  unless (ownerEndpoint channel endpoint) (except (Left (failure "incoming_handoff_untrusted_endpoint")))
  pure (Just (handoffText pending))
