module Baerbel.Runtime.Ledger (Ledger, accountLedger, durable, lookupExisting, fingerprint) where

import Baerbel.Core.JSON ( encodeBytes )
import Baerbel.Core.Ledger ( resolve, failureValue, fingerprint )
import Baerbel.Runtime.Error ( Result, Failure(Failure) )
import Baerbel.Runtime.Store.Database ( AccountStore )
import Baerbel.Runtime.Store.Receipts ( readDelivery, reserveDelivery, writeDelivery )
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import Data.Aeson ( Value )
import Data.Text ( Text )
import qualified Data.Text.Encoding ( decodeUtf8 )

-- One account's receipts for one service.
data Ledger = Ledger AccountStore Text

accountLedger :: AccountStore -> Text -> Ledger
accountLedger = Ledger

durable :: Ledger -> Text -> Text -> Value -> IO (Result Value) -> IO (Result Value)
durable ledger ident name arguments operation = runExceptT $ do
  previous <- ExceptT (reserve ledger ident name arguments)
  maybe (ExceptT (deliver ledger ident operation)) pure previous

deliver :: Ledger -> Text -> IO (Result Value) -> IO (Result Value)
deliver ledger ident operation = do
  result <- operation
  let stored = either failureValue id result
  remembered <- remember ledger ident stored
  pure (either (const (Left (Failure "send_receipt_storage_failed" True))) (const result) remembered)

reserve :: Ledger -> Text -> Text -> Value -> IO (Result (Maybe Value))
reserve (Ledger store service) ident name arguments = fmap (>>= resolve digest) (reserveDelivery store service ident digest pending)
  where
  digest = fingerprint name arguments
  pending = Data.Text.Encoding.decodeUtf8 (encodeBytes (failureValue (Failure "send_in_progress_or_interrupted" True)))

remember :: Ledger -> Text -> Value -> IO (Result ())
remember (Ledger store service) ident result = writeDelivery store service ident bytes
  where bytes = Data.Text.Encoding.decodeUtf8 (encodeBytes result)

lookupExisting :: Ledger -> Text -> Text -> Value -> IO (Result (Maybe Value))
lookupExisting (Ledger store service) ident name arguments = fmap (>>= resolve digest) (readDelivery store service ident)
  where digest = fingerprint name arguments
