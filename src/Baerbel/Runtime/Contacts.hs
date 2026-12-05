{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Contacts
  (module Baerbel.Core.Contacts, ContactSearch, contacts, googleContactSearch, preferLocal, contactTool) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.AddressBook (Contact(..), closeSearch, contactMatches, localSearch)
import Baerbel.Core.Contacts
import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.JSON ( decodeValue )
import Baerbel.Core.ProviderConfig ( ContactsRules(..) )
import Baerbel.Runtime.Cache ( onceSuccess )
import Baerbel.Runtime.Store.AddressBook (listContacts)
import Baerbel.Runtime.Effects ( continue )
import Baerbel.Runtime.HTTP ( Send, requestJSON )
import Baerbel.Runtime.Provider ( Execute )
import Baerbel.Runtime.Store.Database (AccountStore)
import Control.Concurrent ( threadDelay )
import Data.Aeson (toJSON)

type ContactSearch = Search -> IO (Result SearchResult)

warm :: ContactsRules -> Send -> IO (Result ())
warm rules send = do
  let request = lookupContacts rules "" 1
  response <- requestJSON send request (decodeValue "contacts_invalid_response")
  continue settle response
  where
    delay = secondsToMicros (contactsWarmupSeconds rules)
    settle :: Matches -> IO (Result ())
    settle _ = threadDelay delay >> pure (Right ())

contacts :: ContactsRules -> Send -> IO Execute
contacts rules send = contactTool rules <$> googleContactSearch rules send

googleContactSearch :: ContactsRules -> Send -> IO ContactSearch
googleContactSearch rules send = do
  ready <- onceSuccess (warm rules send)
  pure (\query -> ready >>= continue (const (retrieve query)))
  where
    retrieve query = requestJSON send request parse
      where
        requested = searchLimit query + 1
        request = lookupContacts rules (searchText query) requested
        parse = fmap (summarize rules (searchLimit query)) . decodeValue "contacts_invalid_response"

preferLocal :: ContactsRules -> AccountStore -> ContactSearch -> ContactSearch
preferLocal rules store cloud query = listContacts store >>= continue matched
  where
    matched entries = case filter (contactMatches (searchText query) . contactName) entries of
      [] -> maybe (cloud query) (pure . Right) (closeSearch rules query entries)
      exact -> pure (Right (localSearch rules query exact))

contactTool :: ContactsRules -> ContactSearch -> Execute
contactTool rules lookupContact name arguments _
  | name /= "contacts_search" = pure (Left (failure "contacts_unknown_tool"))
  | otherwise = continue perform prepared
  where
    prepared = decodeValue "contacts_invalid_arguments" arguments >>= prepareSearch rules
    perform query = fmap (fmap toJSON) (lookupContact query)
