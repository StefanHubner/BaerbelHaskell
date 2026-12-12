module Baerbel.Runtime.Portal.Payments (startCheckout, paymentProgress, settleSubscription, cancelSubscription, closeAccount) where

import Baerbel.Core.Error (Failure(failureCode), failure, orFailure, Result)
import Baerbel.Core.HTTP (Request, Response(..))
import Baerbel.Core.JSON (decodeBytes)
import Baerbel.Core.Portal (Billing(..), Payment(..), Registration(..), canCancel, closureAllowed, paymentDue, portalUser, quietSubscription)
import Baerbel.Core.Portal.Revolut
import Baerbel.Runtime.Port.HTTP (RawSend)
import Baerbel.Runtime.Store.Database (Database)
import Baerbel.Runtime.Store.Portal (WebSession, confirmSubscription, deleteRegistration, enterpriseAccount, openPortal
  , paymentFor, saveSubscription, subscribedRegistration)
import Control.Monad (void, when, (>=>))
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT, withExceptT)
import Data.Aeson (FromJSON)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)

succeeded :: Response -> Result Response
succeeded response
  | responseStatus response `div` 100 == 2 = Right response
  | otherwise = Left (failure "revolut_unavailable")

request :: FromJSON a => RawSend -> Request -> ExceptT Failure IO a
request deliver req = ExceptT (deliver req) >>= except . (succeeded >=> decodeBytes "revolut_response_invalid" . responseBody)

send :: RawSend -> Request -> IO (Result ())
send deliver req = (>>= void . succeeded) <$> deliver req

-- The first payment for the signed-in registration: resume its subscription while the setup
-- order is payable or being paid, otherwise start a new one.
startCheckout :: RawSend -> Revolut -> Database -> Int -> WebSession -> IO (Result Checkout)
startCheckout deliver api db now session = runExceptT (ExceptT (paymentFor db session) >>= start)
  where
    start (reg, payment) = except (paymentDue reg) *> maybe (create reg) (resume reg) payment
    resume reg payment = ((,) <$> subscription <*> order) >>= uncurry choose
      where
        subscription = lookupObject "subscriptions" (paymentSubscription payment)
        order = lookupObject "orders" (paymentOrder payment)
        choose sub existing = maybe (create reg) (present reg sub existing) (orderStep (orderState existing))
    create reg = request deliver (customerRequest api reg) >>= subscribe >>= setupOrder reg
      where subscribe = except . subscriptionRequest api reg >=> request deliver
    setupOrder reg sub = except required >>= open
      where
        required = orFailure "revolut_response_invalid" (subscriptionSetupOrderId sub)
        open orderId = save orderId *> lookupObject "orders" orderId >>= pay
        save orderId = ExceptT (saveSubscription db (registrationId reg) (subscriptionId sub) orderId now)
        pay order = present reg sub order "pay"
    present reg sub order step = lookupObject "subscription-plans" (subscriptionPlanId sub) >>= except . checkout api reg sub order step
    lookupObject :: FromJSON a => Text -> Text -> ExceptT Failure IO a
    lookupObject resource = request deliver . lookupRequest api resource

-- The registration status, after asking Revolut when its webhook has been quiet.
paymentProgress :: RawSend -> Revolut -> Database -> Int -> WebSession -> IO (Result Text)
paymentProgress deliver api db now session = runExceptT (ExceptT (paymentFor db session) >>= progress)
  where
    progress (reg, payment) = fromMaybe (registrationStatus reg) <$> maybe (pure Nothing) settle (quietSubscription now reg payment)
    settle = ExceptT . settleSubscription deliver api db now

-- Only the signed-in owner of a portal signup can stop its payments.
managedAccount :: Database -> WebSession -> ExceptT Failure IO (Registration, Maybe Payment)
managedAccount db session = withExceptT reason (ExceptT (paymentFor db session)) >>= check
  where
    reason err | failureCode err == "registration_not_found" = failure "account_closure_unavailable"
               | otherwise = err
    check account@(reg, _) = account <$ (ExceptT (enterpriseAccount db user) >>= except . closureAllowed)
      where user = portalUser (registrationId reg)

readSubscription :: RawSend -> Revolut -> Text -> ExceptT Failure IO Subscription
readSubscription deliver api ident = request deliver (lookupRequest api "subscriptions" ident) >>= except . match
  where
    match sub | subscriptionId sub == ident = Right sub
              | otherwise = Left (failure "revolut_response_invalid")

stopRenewal :: RawSend -> Revolut -> Subscription -> ExceptT Failure IO ()
stopRenewal deliver api sub = when (cancellable (subscriptionState sub)) (ExceptT (send deliver cancel))
  where cancel = cancelRequest api (subscriptionId sub)

-- Immediate deletion remains a separate, explicit request.
closeAccount :: RawSend -> Revolut -> Database -> WebSession -> IO (Result Registration)
closeAccount deliver api db session = runExceptT (managedAccount db session >>= close)
  where
    close (reg, payment) = traverse_ cancel payment *> (reg <$ ExceptT (deleteRegistration db reg))
    cancel = readSubscription deliver api . paymentSubscription >=> stopRenewal deliver api

-- Resolve the paid period before cancelling. A failed lookup leaves renewal untouched.
cancelSubscription :: RawSend -> Revolut -> Database -> Int -> WebSession -> IO (Result Int)
cancelSubscription deliver api db now session = runExceptT (managedAccount db session >>= cancel)
  where
    cancel (reg, Just payment)
      | isJust (registrationUser reg), canCancel bill = readSubscription deliver api (paymentSubscription payment) >>= stop reg
      | Just end <- serviceEnd bill = pure end
      where bill = paymentBilling payment
    cancel _ = unavailable
    unavailable = except (Left (failure "subscription_unavailable"))
    stop reg sub = paidBoundary deliver api reg sub >>= except . orFailure "revolut_response_invalid" >>= save sub
    save sub end = stopRenewal deliver api sub *> (end <$ ExceptT (confirmSubscription db (subscriptionId sub) bill now))
      where bill = Billing "cancelled" (Just end)

-- A cancellation after a missed overdue event may refer to an unpaid renewal order.
paidBoundary :: RawSend -> Revolut -> Registration -> Subscription -> ExceptT Failure IO (Maybe Int)
paidBoundary deliver api reg sub = except (cycleRequest api sub) >>= request deliver >>= boundary
  where
    boundary period = traverse order (renewal period) >>= except . paidUntil reg sub period
    order = request deliver . lookupRequest api "orders"
    renewal period | subscriptionState sub == "cancelled" = cycleOrderId period
                   | otherwise = Nothing

-- Re-read the provider for webhooks, checkout polling and daily reconciliation.
settleSubscription :: RawSend -> Revolut -> Database -> Int -> Text -> IO (Result (Maybe Text))
settleSubscription deliver api db now ident = runExceptT (ExceptT known >>= maybe (pure Nothing) refresh)
  where
    known = openPortal db (subscribedRegistration ident)
    refresh reg = readSubscription deliver api ident >>= reconcile reg
    reconcile reg sub = boundary >>= save . Billing (subscriptionState sub)
      where
        boundary | ending sub = paidBoundary deliver api reg sub
                 | otherwise = pure Nothing
    save bill = ExceptT (confirmSubscription db ident bill now)
