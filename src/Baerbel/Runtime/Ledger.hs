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
durable ledger ident name arguments operation = runExceptT (ExceptT reservation >>= maybe submit pure)
  where
    reservation = reserve ledger ident name arguments
    submit = ExceptT (deliver ledger ident operation)

deliver :: Ledger -> Text -> IO (Result Value) -> IO (Result Value)
deliver ledger ident operation = operation >>= store
  where
    store result = either lost (const result) <$> remember ledger ident stored
      where stored = either failureValue id result
    lost _ = Left (Failure "send_receipt_storage_failed" True)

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
