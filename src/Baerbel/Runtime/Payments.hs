module Baerbel.Runtime.Payments (startCheckout, paymentProgress, settleSubscription, closeAccount) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.HTTP (Request, Response(..))
import Baerbel.Core.JSON (decodeBytes)
import Baerbel.Core.Portal (Payment(..), Registration(..), closureAllowed, paymentDue, portalUser, quietSubscription)
import Baerbel.Core.Revolut
import Baerbel.Runtime.HTTP (RawSend)
import Baerbel.Runtime.PortalStore (WebSession, confirmSubscription, deleteRegistration, enterpriseAccount, paymentFor, saveSubscription)
import Control.Monad (void, when, (>=>))
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, withExceptT)
import Data.Aeson (FromJSON)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)

succeeded :: Response -> Result Response
succeeded response
  | responseStatus response `div` 100 == 2 = Right response
  | otherwise = Left (failure "revolut_unavailable")

call :: FromJSON a => RawSend -> Request -> IO (Result a)
call deliver request = (>>= succeeded >=> decodeBytes "revolut_response_invalid" . responseBody) <$> deliver request

send :: RawSend -> Request -> IO (Result ())
send deliver request = (>>= void . succeeded) <$> deliver request

-- The first payment for the signed-in registration: resume its subscription while the setup
-- order is payable or being paid, otherwise start a new one.
startCheckout :: RawSend -> Revolut -> FilePath -> Int -> WebSession -> IO (Result Checkout)
startCheckout deliver api db now session = runExceptT $ do
  (reg, payment) <- ExceptT (paymentFor db session)
  except (paymentDue reg)
  resumed <- maybe (pure Nothing) (ExceptT . resume deliver api reg) payment
  maybe (ExceptT (create deliver api db now reg)) pure resumed

resume :: RawSend -> Revolut -> Registration -> Payment -> IO (Result (Maybe Checkout))
resume deliver api reg payment = runExceptT $ do
  sub <- ExceptT (call deliver (lookupRequest api "subscriptions" (paymentSubscription payment)))
  order <- ExceptT (call deliver (lookupRequest api "orders" (paymentOrder payment)))
  traverse (ExceptT . present deliver api reg sub order) (orderStep (orderState order))

create :: RawSend -> Revolut -> FilePath -> Int -> Registration -> IO (Result Checkout)
create deliver api db now reg = runExceptT $ do
  customer <- ExceptT (call deliver (customerRequest api reg))
  request <- except (subscriptionRequest api reg customer)
  sub <- ExceptT (call deliver request)
  orderId <- except (maybe (Left (failure "revolut_response_invalid")) Right (subscriptionSetupOrderId sub))
  ExceptT (saveSubscription db (registrationId reg) (subscriptionId sub) orderId now)
  order <- ExceptT (call deliver (lookupRequest api "orders" orderId))
  ExceptT (present deliver api reg sub order "pay")

present :: RawSend -> Revolut -> Registration -> Subscription -> Order -> Text -> IO (Result Checkout)
present deliver api reg sub order step = do
  plan <- call deliver (lookupRequest api "subscription-plans" (subscriptionPlanId sub))
  pure (plan >>= checkout api reg sub order step)

-- The registration status, after asking Revolut when its webhook has been quiet.
paymentProgress :: RawSend -> Revolut -> FilePath -> Int -> WebSession -> IO (Result Text)
paymentProgress deliver api db now session = runExceptT $ do
  (reg, payment) <- ExceptT (paymentFor db session)
  settled <- maybe (pure Nothing) (ExceptT . settleSubscription deliver api db now) (quietSubscription now reg payment)
  pure (fromMaybe (registrationStatus reg) settled)

-- Billing stops before the account goes. The settings are needed only when there is a subscription.
-- Accounts set up outside the portal have no registration; they and Enterprise accounts are closed by the operator.
closeAccount :: RawSend -> Result Revolut -> FilePath -> WebSession -> IO (Result Registration)
closeAccount deliver configured db session = runExceptT $ do
  (reg, payment) <- withExceptT (const (failure "account_closure_unavailable")) (ExceptT (paymentFor db session))
  except . closureAllowed =<< ExceptT (enterpriseAccount db (portalUser (registrationId reg)))
  traverse_ (\stored -> except configured >>= \api -> ExceptT (cancelSubscription deliver api (paymentSubscription stored))) payment
  ExceptT (deleteRegistration db reg)
  pure reg

cancelSubscription :: RawSend -> Revolut -> Text -> IO (Result ())
cancelSubscription deliver api ident = runExceptT $ do
  sub <- ExceptT (call deliver (lookupRequest api "subscriptions" ident))
  when (cancellable (subscriptionState sub)) (ExceptT (send deliver (cancelRequest api ident)))

-- The webhook and the quiet-period check both read the state back from Revolut.
settleSubscription :: RawSend -> Revolut -> FilePath -> Int -> Text -> IO (Result (Maybe Text))
settleSubscription deliver api db now ident = runExceptT $ do
  sub <- ExceptT (call deliver (lookupRequest api "subscriptions" ident))
  ExceptT (confirmSubscription db ident (subscriptionState sub) now)
