module LiveCheck.Delivery.Common (withGoogle, withReceiptLedger, freshId) where

import Baerbel.Core.Config (Settings)
import Baerbel.Core.Error (Result)
import Baerbel.Core.Services (AccountSpec, mutationPolicy, serviceRules, ServiceRules(..))
import Baerbel.Runtime.Port.HTTP (Send, RawSend, authenticated, newClient, rawSend, sendWith)
import Baerbel.Runtime.Ledger (Ledger, accountLedger)
import Control.Monad (void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import Data.Aeson (Value)
import Data.Text (Text)
import Data.UUID (toText)
import Data.UUID.V4 (nextRandom)
import LiveCheck.Providers.Google (googleToken)
import TestDatabase (withCluster, withTestAccount)

withGoogle :: Settings -> Send -> AccountSpec -> (Send -> RawSend -> IO (Result Value)) -> IO (Result Value)
withGoogle settings sender account action = runExceptT $ do
  source <- ExceptT (googleToken settings sender account)
  void (ExceptT source)
  mutations <- except (httpMutations <$> serviceRules settings)
  client <- lift newClient
  let json = sendWith (mutationPolicy mutations) client
      raw = rawSend client
  ExceptT (action (authenticated source json) (authenticated source raw))

withReceiptLedger :: (Ledger -> IO (Result a)) -> IO (Result a)
withReceiptLedger action = withCluster (withTestAccount (\store _ -> action (accountLedger store "delivery")))

freshId :: IO Text
freshId = toText <$> nextRandom
