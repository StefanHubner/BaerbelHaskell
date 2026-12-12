module ContactsSpec (spec) where

import Baerbel.Runtime.Contacts (contacts)
import Baerbel.Core.AddressBook (Contact(..), closeSearch, contactMatches)
import Baerbel.Core.Contacts (Candidate(..), Search(..), SearchResult(..))
import Baerbel.Core.Error (Result, failure)
import Baerbel.Runtime.Port.HTTP (Request(..), Send)
import Baerbel.Core.ProviderConfig (ContactsRules(..))
import Data.Aeson hiding (Result)
import Data.ByteString (ByteString)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Test.Hspec
import TestSupport (withRules)
import Data.Either (isRight)
import Baerbel.Runtime.Provider (Execute)

emptyMatches :: Value
emptyMatches = object ["results" .= ([] :: [Value])]

arguments :: Text -> Int -> Value
arguments query limit = object ["query" .= query, "limit" .= limit]

recordSend :: IORef [Request] -> IORef [Result Value] -> Send
recordSend requests responses request = modifyIORef' requests (<> [request]) *> atomicModifyIORef' responses takeResponse
  where
    takeResponse :: [Result Value] -> ([Result Value], Result Value)
    takeResponse [] = ([], Left (failure "unexpected_request"))
    takeResponse (result : rest) = (rest, result)

requested :: ByteString -> [Request] -> [Maybe (Maybe ByteString)]
requested key = map (lookup key . requestQuery)

withContacts :: ContactsRules -> [Result Value] -> (Execute -> IO [Request] -> Expectation) -> Expectation
withContacts rules replies check = ((,) <$> newIORef [] <*> newIORef replies) >>= uncurry run
  where
    run requests responses = contacts rules (recordSend requests responses) >>= (`check` readIORef requests)

invalidQueries :: ContactsRules -> Expectation
invalidQueries rules = withContacts rules [] $ \execute sent ->
  let invalid = [arguments "  " 1, arguments "Alice" 0, arguments "Alice" (contactsSearchLimit rules + 1), object []]
      reject value = execute "contacts_search" value "id" `shouldReturn` Left (failure "contacts_invalid_arguments")
  in mapM_ reject invalid *> (sent `shouldReturn` [])

successfulWarmup :: ContactsRules -> Expectation
successfulWarmup rules = withContacts immediate replies $ \execute sent ->
  let first = execute "contacts_search" (arguments " Alice " 1) "first"
      second = execute "contacts_search" (arguments "Bob" 2) "second"
      compareResults a b = (a `shouldBe` b) *> (a `shouldSatisfy` isRight)
  in sequence_
    [ ((,) <$> first <*> second) >>= uncurry compareResults
    , requested "query" <$> sent `shouldReturn` map (Just . Just) ["", "Alice", "Bob"]
    , requested "pageSize" <$> sent `shouldReturn` map (Just . Just) ["1", "2", "3"]
    ]
  where
    immediate = rules {contactsWarmupSeconds = 0}
    replies = replicate 3 (Right emptyMatches)

failedWarmup :: ContactsRules -> Expectation
failedWarmup rules = withContacts immediate replies $ \execute sent ->
  let search = execute "contacts_search" (arguments "Alice" 1)
  in sequence_
    [ search "first" `shouldReturn` unavailable
    , search "second" >>= (`shouldSatisfy` isRight)
    , requested "query" <$> sent `shouldReturn` map (Just . Just) ["", "", "Alice"]
    ]
  where
    immediate = rules {contactsWarmupSeconds = 0}
    unavailable = Left (failure "contacts_unavailable")
    replies = unavailable : replicate 2 (Right emptyMatches)

spec :: Spec
spec = describe "Contacts request boundary" $ sequence_
  [ it "rejects invalid queries before warming or searching" (withRules "contacts" invalidQueries)
  , it "normalizes queries and reuses only a successful warmup" (withRules "contacts" successfulWarmup)
  , it "preserves a warmup failure and allows the next explicit request" (withRules "contacts" failedWarmup)
  , it "offers similar address book names as close matches to confirm" (withRules "contacts" closeMatches)
  ]

-- Fictional address book. Speech recognition mangles spoken names, so a near
-- miss must come back as a close_match to confirm, never as an exact hit, and
-- unrelated names must stay out.
closeMatches :: ContactsRules -> Expectation
closeMatches rules =
  let book = [Contact "Marion Fenwick" "+447700900101" "Mobile", Contact "Sabrina Fenwick" "+447700900102" "Mobile",
        Contact "Leopold Fenwick" "+447700900103" "Home", Contact "Jörg Weiß" "+447700900104" "Mobile"]
      names = map candidateName . searchCandidates
      search text = closeSearch rules (Search text 10) book
  in sequence_
    [ fmap names (search "Marian Fennick") `shouldBe` Just ["Marion Fenwick"]
    , fmap searchStatus (search "Marian Fennick") `shouldBe` Just "close_match"
    , fmap names (search "Jorg Weiss") `shouldBe` Just ["Jörg Weiß"]
    , fmap names (search "Gertrude Fitzgerald") `shouldBe` Nothing
    , fmap names (search "Sabrina") `shouldBe` Just ["Sabrina Fenwick"]
    , map (contactMatches "Marian Fennick" . contactName) book `shouldBe` replicate 4 False
    ]
