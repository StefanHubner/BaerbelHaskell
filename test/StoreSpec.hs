module StoreSpec (spec) where

import Baerbel.Runtime.Worker (withWorker)
import Baerbel.Core.AccountLog (entryId)
import Baerbel.Runtime.Store.Database (AccountStore(..))
import Baerbel.Runtime.Store.Usage (accountLog)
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
spec = do
  describe "account memory" $ do
    it "rejects duplicate keys, including escaped spellings" $
      (decodeUnique "profile_invalid_state" "{\"a\":1,\"\\u0061\":2}" :: Result Value) `shouldBe` Left (failure "profile_invalid_state")
    it "does not write unchanged state even when the byte limit is smaller" $
      withoutWrite emptyProfile (Right (object []))
    it "rejects oversized updates before writing state" $
      withoutWrite oversized (Left (failure "profile_storage_limit_reached"))
    it "drains an accepted profile save even after its caller stops waiting" $ withMemory acceptedSave
    it "keeps Unicode values" $ withMemory $ \store -> do
      let state = ProfileState 1 (Map.singleton "home" "München") (Just "2026-11-19T12:00:00Z")
      profileUpdate store (\_ -> Right (state, object [])) `shouldReturn` Right (object [])
      profileRead store `shouldReturn` Right state
  describe "admin log pages" $
    it "preserves bigint cursor precision and pages matching entries once in insertion order" checkLogPages
  where
  oversized = ProfileState 1 (Map.singleton "home" "Vienna") (Just "2026-11-19T12:00:00Z")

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

withoutWrite :: ProfileState -> Result Value -> IO ()
withoutWrite state expected = withTestAccount $ \account _ -> do
  let store = accountMemory (StoreRules 1) account
  profileUpdate store (const (Right (state, object []))) `shouldReturn` expected
  profileRead store `shouldReturn` Right emptyProfile

acceptedSave :: ProfileStore -> IO ()
acceptedSave store = do
  started <- newEmptyMVar
  release <- newEmptyMVar
  waiterGone <- newEmptyMVar
  let operation () = putMVar started () >> takeMVar release >> profileUpdate store (\_ -> Right (state, object []))
      scope = withWorker operation (cancelWaiter started waiterGone)
  withAsync scope (verifyDrain release waiterGone)
  where
    state = ProfileState 1 (Map.singleton "home" "Vienna") (Just "2026-11-19T12:00:00Z")
    verifyDrain :: MVar () -> MVar () -> Async (Result ()) -> IO ()
    verifyDrain release waiterGone task = do
      takeMVar waiterGone
      timeout 20000 (wait task) `shouldReturn` Nothing
      putMVar release ()
      wait task `shouldReturn` Right ()
      profileRead store `shouldReturn` Right state

cancelWaiter :: MVar () -> MVar () -> (() -> IO (Result Value)) -> IO (Result ())
cancelWaiter started gone submit = do
  task <- async (submit ())
  takeMVar started
  cancel task
  putMVar gone ()
  pure (Right ())
