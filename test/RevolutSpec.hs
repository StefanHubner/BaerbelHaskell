module RevolutSpec (spec) where

import Baerbel.Core.Config (User(..), resolveSettings, rule)
import Baerbel.Core.HTTP (Body(..), HttpPolicy(..), Request(..))
import Baerbel.Core.Error (Failure(..), failure)
import qualified Baerbel.Core.Accounts as Accounts
import Baerbel.Core.Mailbox (nameUsername)
import Baerbel.Core.Portal (Billing(..), Country, Payment(..), Registration(..), Signup(..), deliveryStatus, proPrefix, quietSubscription)
import Baerbel.Core.Portal.Revolut
import Baerbel.Runtime.Config (readGlobal)
import Data.Aeson (object, (.=))
import Data.Either (fromRight)
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Test.Hspec
import TestSupport (withSettings)

spec :: Spec
spec = describe "Revolut payments" $ sequence_
  [ it "reads the shared Revolut rules and needs both private secrets" $
      readGlobal "config/global.yaml" >>= \loaded ->
        let settings values = (`resolveSettings` User (Map.fromList values)) <$> loaded
            secrets = [("REVOLUT_SECRET_KEY", "sk_test"), ("REVOLUT_WEBHOOK_SECRET", "wsk_test")]
            variations = Map.keys . rulesVariations . revolutRules
        in sequence_
          [ fmap (fmap variations . revolutSettings) (settings secrets) `shouldBe` Right (Right ["Pro", "Standard"])
          , fmap (fmap revolutSecretKey . revolutSettings) (settings (take 1 secrets)) `shouldBe` Right (Left (failure "payments_unconfigured"))
          ]
  , it "accepts Revolut's signature, also among rotated ones, within five minutes" $ sequence_
      [ webhookSubscription api now stamp signed subscribed `shouldBe` Right (Just "sub-1")
      , webhookSubscription api now stamp ("v1=00ff, " <> signed) subscribed `shouldBe` Right (Just "sub-1")
      , webhookSubscription api now stamp ordered completed `shouldBe` Right Nothing
      ]
  , it "rejects a wrong secret, a changed body and a stale or missing timestamp" $ sequence_
      [ webhookSubscription api {revolutWebhookSecret = "other"} now stamp signed subscribed `shouldBe` unsigned
      , webhookSubscription api now stamp signed (subscribed <> " ") `shouldBe` unsigned
      , webhookSubscription api 1700000300001 stamp signed subscribed `shouldBe` unsigned
      , webhookSubscription api now "" signed subscribed `shouldBe` unsigned
      ]
  , it "pays a pending setup order, waits for one under way and restarts a failed one" $
      map orderStep ["pending", "processing", "authorised", "completed", "failed", "cancelled"]
        `shouldBe` [Just "pay", Just "confirm", Just "confirm", Just "confirm", Nothing, Nothing]
  , it "offers the subscription's own price and the amount due today" $
      let sub = Subscription "sub-1" "pending" "plan-1" "var-pro" (Just "order-1") Nothing Nothing
          order = Order (Just "token-1") "pending" 3900 "GBP"
          plan = Plan [Variation "var-standard" [Price 1000 "GBP" "P1M"], Variation "var-pro" [Price 3900 "GBP" "P1M"]]
          offered value = (checkoutStep value, checkoutToken value, checkoutDue value, priceAmount (checkoutPrice value), checkoutPlan value)
      in sequence_
        [ fmap offered (checkout api pro sub order "pay" plan) `shouldBe` Right ("pay", Just "token-1", 3900, 3900, "Pro")
        , fmap checkoutDue (checkout api pro sub order "pay" (Plan [])) `shouldBe` Left (failure "revolut_response_invalid")
        ]
  , it "subscribes the customer to the plan's variation with the registration as reference" $
      let request = subscriptionRequest api pro (Customer "cus-1")
          fields = object ["plan_variation_id" .= ("var-pro" :: Text), "customer_id" .= ("cus-1" :: Text), "external_reference" .= ("signup" :: Text)]
      in sequence_
        [ fmap requestUrl request `shouldBe` Right "https://sandbox-merchant.revolut.com/api/subscriptions"
        , fmap (lookup "Authorization" . requestHeaders) request `shouldBe` Right (Just "Bearer sk_test")
        , fmap (lookup "Revolut-Api-Version" . requestHeaders) request `shouldBe` Right (Just "2026-10-06")
        , fmap requestBody request `shouldBe` Right (JsonBody fields)
        , fmap requestUrl (subscriptionRequest api {revolutRules = (revolutRules api) {rulesVariations = mempty}} pro (Customer "cus-1")) `shouldBe` Left (failure "payments_unconfigured")
        ]
  , it "asks Revolut only after twenty quiet seconds of a registration awaiting payment" $
      let stored = Just (Payment "sub-1" "order-1" 100 (Billing "pending" Nothing))
          waiting = pro {registrationStatus = "awaiting_payment"}
      in sequence_
        [ quietSubscription 119 waiting stored `shouldBe` Nothing
        , quietSubscription 120 waiting stored `shouldBe` Just "sub-1"
        , quietSubscription 120 pro {registrationStatus = "active"} stored `shouldBe` Nothing
        , quietSubscription 120 waiting Nothing `shouldBe` Nothing
        ]
  , it "takes a Pro number prefix from an offered country and, in the UK, its area code" $ withSettings $ \settings ->
      let signup = Signup "Test user" "GB" "07700900123" "pro" Nothing
          countries = fromRight [] (rule settings "portal" "countries") :: [Country]
          offered = fromRight [] (rule settings "portal" "pro_number_countries") :: [Text]
          proPrefix' = proPrefix countries
      in sequence_
        [ length countries `shouldBe` 31
        , proPrefix' offered Accounts.Standard (signup Nothing Nothing) `shouldBe` Right Nothing
        , proPrefix' offered Accounts.Pro (signup (Just "GB") (Just "0117")) `shouldBe` Right (Just "+44 117")
        , proPrefix' offered Accounts.Pro (signup (Just "GB") (Just "20")) `shouldBe` Right (Just "+44 20")
        , proPrefix' offered Accounts.Pro (signup (Just "GB") (Just "7700")) `shouldBe` Left (failure "invalid_pro_area")
        , proPrefix' offered Accounts.Pro (signup (Just "GB") Nothing) `shouldBe` Right (Just "+44")
        , proPrefix' offered Accounts.Pro (signup (Just "GB") (Just " ")) `shouldBe` Right (Just "+44")
        , proPrefix' offered Accounts.Pro (signup (Just "DE") Nothing) `shouldBe` Right (Just "+49")
        , proPrefix' ["GB"] Accounts.Pro (signup (Just "DE") Nothing) `shouldBe` Left (failure "invalid_pro_country")
        ]
  , it "makes a Bärbel address from the name and three digits" $
      map (`nameUsername` "482") ["Stefan Hübner", "Anne-Marie O'Neil", "Straße", "李明", "  "]
        `shouldBe` [Just "stefan.hubner482", Just "anne.marie.o.neil482", Just "strasse482", Nothing, Nothing]
  , it "retries a rejected operator email and holds an uncertain one for review" $
      map deliveryStatus [Right (), Left (Failure "ses_send_uncertain" True), Left (failure "ses_access_denied")]
        `shouldBe` ["sent", "needs_review", "pending"]
  ]
  where
    unsigned = Left (failure "webhook_unsigned")
    now = 1700000001000
    stamp = "1700000000000"
    -- HMAC-SHA256 of "v1.<stamp>.<body>" with wsk_test, computed with openssl.
    signed = "v1=dec668fc58833a98b1df7120ca829e2cfe6b5b5c419d5e9b6dfa0484400c71b4"
    ordered = "v1=f5f46fceae077c677a3563f4dea2571262ce997b7004559766c4d507c4d816ea"
    subscribed = "{\"event\":\"SUBSCRIPTION_INITIATED\",\"subscription_id\":\"sub-1\"}" :: ByteString
    completed = "{\"event\":\"ORDER_COMPLETED\",\"order_id\":\"order-1\"}" :: ByteString

api :: Revolut
api = Revolut rules "sk_test" "wsk_test"
  where
    variations = Map.fromList [("Standard", "var-standard"), ("Pro", "var-pro")]
    rules = RevolutRules "https://sandbox-merchant.revolut.com" "2026-10-06" "https://sandbox-merchant.revolut.com/embed.js" variations (HttpPolicy 65536 15)

pro :: Registration
pro = Registration "signup" "Test user" "+447700900123" Accounts.Pro (Just "test@example.com") "awaiting_verification" Nothing Nothing
