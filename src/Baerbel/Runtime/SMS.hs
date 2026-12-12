module Baerbel.Runtime.SMS
  ( SMSRules(..), SMSCredentials(..), Delivery(..), Kind(..), Receipt(..)
  , SMS, boundedSMS, classify, accountSMS, sendSms
  ) where

import Baerbel.Core.SMS
    ( Receipt(..),
      Kind(..),
      Delivery(..),
      SMSCredentials(..),
      SMSRules(..),
      deliveryText,
      boundedSMS,
      classify,
      smsRequest,
      savedReceipt, skippedReceipt )
import Baerbel.Runtime.Error ( Result )
import Baerbel.Runtime.Port.HTTP ( RawSend )
import Baerbel.Runtime.Store.Database ( AccountStore )
import Baerbel.Runtime.Store.Receipts ( reserveText, writeText )
import Crypto.Hash ( Digest, SHA256, hash )
import Data.Text ( Text )
import qualified Data.Text as Text ( pack )
import qualified Data.Text.Encoding as Text ( encodeUtf8 )

type SMS = Text -> Text -> Kind -> IO Receipt

-- An account's texts, each sent at most once per request.
accountSMS :: SMSRules -> SMSCredentials -> RawSend -> AccountStore -> SMS
accountSMS rules credentials sender store = deliver rules credentials sender reserve remember
  where
  reserve ident body = reserveText store ident (Text.pack (show (hash (Text.encodeUtf8 body) :: Digest SHA256)))
  remember ident status = writeText store ident (deliveryText status)

type Reserve = Text -> Text -> Kind -> IO (Result (Maybe Delivery))
type Remember = Text -> Delivery -> IO (Result ())

deliver :: SMSRules -> SMSCredentials -> RawSend -> Reserve -> Remember -> SMS
deliver rules credentials sender reserve remember ident text kind =
  either failed accepted (boundedSMS rules text)
  where
    failed _ = pure (Receipt Failed Nothing (Just True))
    accepted body = reserve ident body kind >>= either failed (maybe (submit body) replay)
    submit = sendReserved rules credentials sender remember ident
    replay Skipped = pure skippedReceipt
    replay status = pure (Receipt status (Just True) Nothing)

sendReserved :: SMSRules -> SMSCredentials -> RawSend -> Remember -> Text -> Text -> IO Receipt
sendReserved rules credentials sender remember ident body = sendSms sender rules credentials body >>= save
  where save status = savedReceipt status <$> remember ident status

-- One text through the gateway, and what the gateway said about it.
sendSms :: RawSend -> SMSRules -> SMSCredentials -> Text -> IO Delivery
sendSms sender rules credentials body = either (const Uncertain) (classify rules) <$> sender request
  where request = smsRequest rules credentials body
