module Baerbel.Core.Revolut
  ( Revolut(..), RevolutRules(..), Customer(..), Subscription(..), Order(..), Plan(..), Variation(..), Price(..)
  , Checkout(..), revolutSettings, customerRequest, subscriptionRequest, lookupRequest, cancelRequest, cancellable
  , orderStep, checkout, webhookSubscription ) where

import Baerbel.Core.Config (Settings, ruleSection, setting)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.HTTP (Auth(Bearer), authorize, Body(..), HttpPolicy, httpRequest, Request(..))
import Baerbel.Core.JSON (camelOptions, decodeBytes, jsonOptions)
import Baerbel.Core.Portal (Registration(..))
import Crypto.Hash (SHA256)
import Crypto.MAC.HMAC (HMAC, hmac)
import Data.Aeson (FromJSON(..), Options(..), ToJSON(..), genericParseJSON, genericToJSON, object, (.=))
import Data.ByteArray (constEq)
import Data.ByteArray.Encoding (Base(Base16), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import GHC.Generics (Generic)

-- Endpoints and the plan variation for each Bärbel plan, from rules.revolut.
data RevolutRules = RevolutRules
  { rulesApiUrl :: Text, rulesApiVersion :: Text, rulesEmbedUrl :: Text, rulesVariations :: Map Text Text, rulesHttp :: HttpPolicy }
  deriving (Generic)
instance FromJSON RevolutRules where parseJSON = genericParseJSON ((jsonOptions 5) {rejectUnknownFields = True})

data Revolut = Revolut {revolutRules :: RevolutRules, revolutSecretKey :: Text, revolutWebhookSecret :: Text}

newtype Customer = Customer {customerId :: Text} deriving (Generic)
instance FromJSON Customer where parseJSON = genericParseJSON (jsonOptions 8)

-- Revolut returns the setup order only when it creates the subscription.
data Subscription = Subscription
  { subscriptionId :: Text, subscriptionState :: Text, subscriptionPlanId :: Text
  , subscriptionPlanVariationId :: Text, subscriptionSetupOrderId :: Maybe Text } deriving (Generic)
instance FromJSON Subscription where parseJSON = genericParseJSON (jsonOptions 12)

-- The token disappears once a payment is authorised.
data Order = Order {orderToken :: Maybe Text, orderState :: Text, orderAmount :: Int, orderCurrency :: Text}
  deriving (Generic)
instance FromJSON Order where parseJSON = genericParseJSON (jsonOptions 5)

newtype Plan = Plan {planVariations :: [Variation]} deriving (Generic)
instance FromJSON Plan where parseJSON = genericParseJSON (jsonOptions 4)

data Variation = Variation {variationId :: Text, variationPhases :: [Price]} deriving (Generic)
instance FromJSON Variation where parseJSON = genericParseJSON (jsonOptions 9)

data Price = Price {priceAmount :: Int, priceCurrency :: Text, priceCycleDuration :: Text} deriving (Generic)
instance FromJSON Price where parseJSON = genericParseJSON (jsonOptions 5)
instance ToJSON Price where toJSON = genericToJSON (camelOptions 5)

-- What the browser needs to take the first payment, or to wait for its confirmation.
data Checkout = Checkout
  { checkoutStep :: Text, checkoutToken :: Maybe Text, checkoutEmbed :: Text, checkoutPlan :: Text
  , checkoutName :: Text, checkoutEmail :: Maybe Text, checkoutDue :: Int, checkoutPrice :: Price }
  deriving (Generic)
instance ToJSON Checkout where toJSON = genericToJSON (camelOptions 8)

newtype Event = Event {eventSubscriptionId :: Maybe Text} deriving (Generic)
instance FromJSON Event where parseJSON = genericParseJSON (jsonOptions 5)

-- Both secrets are private installation settings.
revolutSettings :: Settings -> Result Revolut
revolutSettings config
  | T.null key || T.null secret = Left (failure "payments_unconfigured")
  | otherwise = (\rules -> Revolut rules key secret) <$> ruleSection config "revolut"
  where
    key = setting config "REVOLUT_SECRET_KEY"
    secret = setting config "REVOLUT_WEBHOOK_SECRET"

revolutRequest :: Revolut -> ByteString -> Text -> Body -> Request
revolutRequest api method path body = authorize (Bearer (revolutSecretKey api)) request
  where
    rules = revolutRules api
    headers = [("Revolut-Api-Version", T.encodeUtf8 (rulesApiVersion rules)), ("Accept", "application/json")]
    request = (httpRequest (rulesHttp rules) method (rulesApiUrl rules <> path) body) {requestHeaders = headers}

customerRequest :: Revolut -> Registration -> Request
customerRequest api reg = revolutRequest api "POST" "/api/customers" (JsonBody fields)
  where fields = object ["full_name" .= registrationName reg, "email" .= registrationEmail reg, "phone" .= registrationPhone reg]

-- The registration ID travels as the subscription's external reference.
subscriptionRequest :: Revolut -> Registration -> Customer -> Result Request
subscriptionRequest api reg customer = maybe (Left (failure "payments_unconfigured")) (Right . create) chosen
  where
    chosen = Map.lookup (registrationPlan reg) (rulesVariations (revolutRules api))
    create variation = revolutRequest api "POST" "/api/subscriptions" (JsonBody (fields variation))
    fields variation = object
      ["plan_variation_id" .= variation, "customer_id" .= customerId customer, "external_reference" .= registrationId reg]

lookupRequest :: Revolut -> Text -> Text -> Request
lookupRequest api collection ident = revolutRequest api "GET" ("/api/" <> collection <> "/" <> ident) EmptyBody

cancelRequest :: Revolut -> Text -> Request
cancelRequest api ident = revolutRequest api "POST" ("/api/subscriptions/" <> ident <> "/cancel") EmptyBody

-- Revolut cancels a subscription in any state but these two.
cancellable :: Text -> Bool
cancellable state = state `notElem` ["cancelled", "finished"]

-- A pending setup order takes the card; once a payment is under way the browser waits for it.
-- A cancelled or failed order needs a new subscription.
orderStep :: Text -> Maybe Text
orderStep "pending" = Just "pay"
orderStep state
  | state `elem` ["processing", "authorised", "completed"] = Just "confirm"
  | otherwise = Nothing

checkout :: Revolut -> Registration -> Subscription -> Order -> Text -> Plan -> Result Checkout
checkout api reg sub order step plan = case prices of
  [price] -> Right (Checkout step (orderToken order) embed (registrationPlan reg) (registrationName reg) (registrationEmail reg) (orderAmount order) price)
  _ -> Left (failure "revolut_response_invalid")
  where
    embed = rulesEmbedUrl (revolutRules api)
    chosen = subscriptionPlanVariationId sub
    prices = [price | variation <- planVariations plan, variationId variation == chosen, price <- take 1 (variationPhases variation)]

-- Revolut signs "v1.<timestamp>.<raw body>" with HMAC-SHA256 and sends one or more "v1=<hex>"
-- signatures (several while a secret rotates). The millisecond timestamp must be within five minutes.
webhookSubscription :: Revolut -> Integer -> ByteString -> ByteString -> ByteString -> Result (Maybe Text)
webhookSubscription api now stamp signatures body
  | fresh && any (constEq expected) given = eventSubscriptionId <$> decodeBytes "invalid_input" body
  | otherwise = Left (failure "webhook_unsigned")
  where
    secret = T.encodeUtf8 (revolutWebhookSecret api)
    digest = hmac secret ("v1." <> stamp <> "." <> body) :: HMAC SHA256
    expected = "v1=" <> convertToBase Base16 digest :: ByteString
    given = map (B.dropWhile (== ' ')) (B.split ',' signatures)
    fresh = case B.readInteger stamp of
      Just (sent, rest) -> B.null rest && abs (now - sent) < 300000
      Nothing -> False
