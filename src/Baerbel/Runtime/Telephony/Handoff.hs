{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Telephony.Handoff
  ( Handoffs, newHandoffs, prepareHandoff, forgetHandoff, claimHandoff ) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Telephony
import Baerbel.Runtime.Port.AMI (Channel, AMI(..), connectAMI, getVariable)
import Baerbel.Runtime.Concurrent ( stateMVar, updateMVar )
import Baerbel.Runtime.Effects (Run)
import Control.Concurrent (MVar, newMVar)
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
prepareHandoff (Handoffs rules pending) channel identifier text =
  (insert <$> Effects.monotonicSeconds <*> randomUUID) >>= stateMVar pending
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
claimHandoff cfg (Handoffs _ pending) token =
  Effects.monotonicSeconds >>= stateMVar pending . consume >>= maybe (pure (Right Nothing)) (verifyHandoff cfg token)
  where
    consume :: Double -> M.Map Text PendingHandoff -> (M.Map Text PendingHandoff, Maybe PendingHandoff)
    consume now records = (M.delete token active, M.lookup token active)
      where
        active :: M.Map Text PendingHandoff
        active = M.filter ((> now) . handoffDeadline) records

verifyHandoff :: TelephonyConfig -> Text -> PendingHandoff -> IO (Result (Maybe Text))
verifyHandoff cfg token pending = Effects.withResult connect amiClose check
  where
    connect = connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (const (pure ()))
    check ami = runExceptT (checkHandoff ami token pending)

checkHandoff :: AMI -> Text -> PendingHandoff -> Run (Maybe Text)
checkHandoff ami token pending = ExceptT statuses >>= except . handoffChannel token pending >>= verify
  where
    fields = [("Variables", "PA_CALL_ID,PA_PERMISSION,PA_OWNER_AUTHORIZED,PA_INCOMING_MODE,PA_HANDOFF_ID,PA_HANDOFF_PARENT")]
    statuses = amiAction ami "Status" fields (Just "StatusComplete")
    verify channel = ExceptT (getVariable ami channel "CHANNEL(endpoint)") >>= except . trusted
      where
        trusted endpoint
          | ownerEndpoint channel endpoint = Right (Just (handoffText pending))
          | otherwise = Left (failure "incoming_handoff_untrusted_endpoint")
