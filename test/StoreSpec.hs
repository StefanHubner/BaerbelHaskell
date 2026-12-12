module StoreSpec (spec) where

import Baerbel.Runtime.Worker (withWorker)
import Baerbel.Core.AccountLog (entryId)
import Baerbel.Runtime.Store.Database (AccountStore(..))
import Baerbel.Runtime.Store.Usage (accountLabels, accountLog)
import Database.PostgreSQL.Simple (execute_)
import Control.Concurrent.Async (Async, withAsync, async, cancel, wait)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import System.Timeout (timeout)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Store (StoreRules(..))
import Baerbel.Runtime.Profile (ProfileState(..), ProfileStore(..), emptyProfile)
import Baerbel.Runtime.Store.Accounts (accountMemory)
import Baerbel.Core.JSON (decodeUnique)
import Data.Aeson (Value, object)
import qualified Data.Map.Strict as Map
import TestDatabase (withTestAccount)
import Test.Hspec

spec :: Spec
spec = sequence_
  [ describe "account memory" $ sequence_
      [ it "rejects duplicate keys, including escaped spellings" $
          (decodeUnique "profile_invalid_state" "{\"a\":1,\"\\u0061\":2}" :: Result Value) `shouldBe` Left (failure "profile_invalid_state")
      , it "does not write unchanged state even when the byte limit is smaller" $
          withoutWrite Nothing (Right (object []))
      , it "rejects oversized updates before writing state" $
          withoutWrite (Just oversized) (Left (failure "profile_storage_limit_reached"))
      , it "drains an accepted profile save even after its caller stops waiting" $ withMemory acceptedSave
      , it "keeps Unicode values" $ withMemory $ \store ->
          let state = ProfileState 1 (Map.singleton "home" "München") (Just "2026-11-19T12:00:00Z")
          in sequence_
            [ profileUpdate store (\_ -> Right (Just state, object [])) `shouldReturn` Right (object [])
            , profileRead store `shouldReturn` Right state
            ]
      ]
  , describe "admin account labels" $ it "keeps equal display names distinct and uses only a chosen username" checkLabels
  , describe "admin log pages" $
      it "preserves bigint cursor precision and pages matching entries once in insertion order" checkLogPages
  ]
  where
  oversized = ProfileState 1 (Map.singleton "home" "Vienna") (Just "2026-11-19T12:00:00Z")

checkLabels :: Expectation
checkLabels = withTestAccount $ \store connection ->
  let db = accountDatabase store
      legacy = "test"
      portal = "user-1234"
      expected name = Right (Map.fromList [(legacy, "Test"), (portal, name)])
      insertUser = "INSERT INTO users (id,user_type,name,phone,pin_hash) VALUES ('user-1234','Standard','Test','+447700900124','')"
      initialMailbox = "INSERT INTO web_email_accounts (user_id,prefix) VALUES ('user-1234','generated')"
      choose = "UPDATE web_email_accounts SET prefix='my-mail', prefix_chosen=true WHERE user_id='user-1234'"
  in execute_ connection insertUser *> execute_ connection initialMailbox
     *> (accountLabels db `shouldReturn` expected "Test")
     *> execute_ connection choose *> (accountLabels db `shouldReturn` expected "my-mail")

checkLogPages :: Expectation
checkLogPages = withTestAccount $ \store connection ->
  let db = accountDatabase store
      page account level cursor limit = fmap (map entryId) <$> accountLog db account level cursor limit
      fixture = "INSERT INTO account_log (id,user_id,at,level,kind,event,summary) OVERRIDING SYSTEM VALUE VALUES \
        \(9007199254740993,'test',now(),'warning','owner','tool','first'), \
        \(9007199254740994,'test',now(),'info','owner','tool','info'), \
        \(9007199254740995,'test',now()-interval '1 day','error','owner','tool','second'), \
        \(9007199254740996,'test',now()-interval '31 days','error','owner','tool','expired')"
      newEntry = "INSERT INTO account_log (id,user_id,level,kind,event,summary) OVERRIDING SYSTEM VALUE VALUES \
        \(9007199254740997,'test','warning','owner','tool','new')"
  in execute_ connection fixture *> (page "test" "warning" Nothing 1 `shouldReturn` Right ["9007199254740995"])
     *> execute_ connection newEntry *> (page "test" "warning" (Just 9007199254740995) 2 `shouldReturn` Right ["9007199254740993"])
     *> (page "test" "warning" (Just 9007199254740993) 2 `shouldReturn` Right [])
     *> (page "" "error" Nothing 5 `shouldReturn` Right ["9007199254740995"])
     *> (page "other" "info" Nothing 5 `shouldReturn` Right [])

withMemory :: (ProfileStore -> IO ()) -> IO ()
withMemory action = withTestAccount (\store _ -> action (accountMemory (StoreRules 4096) store))

withoutWrite :: Maybe ProfileState -> Result Value -> IO ()
withoutWrite state expected = withTestAccount $ \account _ ->
  let store = accountMemory (StoreRules 1) account
  in sequence_
    [ profileUpdate store (const (Right (state, object []))) `shouldReturn` expected
    , profileRead store `shouldReturn` Right emptyProfile
    ]

acceptedSave :: ProfileStore -> IO ()
acceptedSave store =
  ((,,) <$> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar) >>= \(started, release, waiterGone) ->
    let operation () = putMVar started () >> takeMVar release >> profileUpdate store (\_ -> Right (Just state, object []))
        scope = withWorker operation (cancelWaiter started waiterGone)
    in withAsync scope (verifyDrain release waiterGone)
  where
    state = ProfileState 1 (Map.singleton "home" "Vienna") (Just "2026-11-19T12:00:00Z")
    verifyDrain :: MVar () -> MVar () -> Async (Result ()) -> IO ()
    verifyDrain release waiterGone task = sequence_
      [ takeMVar waiterGone
      , timeout 20000 (wait task) `shouldReturn` Nothing
      , putMVar release ()
      , wait task `shouldReturn` Right ()
      , profileRead store `shouldReturn` Right state
      ]

cancelWaiter :: MVar () -> MVar () -> (() -> IO (Result Value)) -> IO (Result ())
cancelWaiter started gone submit =
  async (submit ()) >>= \task ->
    Right () <$ sequence_
      [ takeMVar started
      , cancel task
      , putMVar gone ()
      ]
