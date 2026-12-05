module Baerbel.Runtime.SMS
  ( SMSRules(..), SMSCredentials(..), Delivery(..), Kind(..), Receipt(..)
  , SMS, boundedSMS, classify, accountSMS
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
      savedReceipt )
import Baerbel.Runtime.Error ( Result )
import Baerbel.Runtime.HTTP ( RawSend )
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
  either (const (pure (Receipt Failed Nothing (Just True)))) accepted (boundedSMS rules text)
  where
  accepted body = do
    reservation <- reserve ident body kind
    case reservation of
      Left _ -> pure (Receipt Failed Nothing (Just True))
      Right (Just status) -> pure (Receipt status (Just True) Nothing)
      Right Nothing -> sendReserved rules credentials sender remember ident body

sendReserved :: SMSRules -> SMSCredentials -> RawSend -> Remember -> Text -> Text -> IO Receipt
sendReserved rules credentials sender remember ident body = do
  let request = smsRequest rules credentials body
  response <- sender request
  let status = either (const Uncertain) (classify rules) response
  savedReceipt status <$> remember ident status
