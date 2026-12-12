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
import Baerbel.Runtime.Port.HTTP ( Send, requestJSON )
import Baerbel.Runtime.Provider ( Execute )
import Baerbel.Runtime.Store.Database (AccountStore)
import Control.Concurrent ( threadDelay )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson (Value, toJSON)

type ContactSearch = Search -> IO (Result SearchResult)

warm :: ContactsRules -> Send -> IO (Result ())
warm rules send = runExceptT (ExceptT response >> lift (threadDelay delay))
  where
    request = lookupContacts rules "" 1
    response = requestJSON send request parse
    parse :: Value -> Result Matches
    parse = decodeValue "contacts_invalid_response"
    delay = secondsToMicros (contactsWarmupSeconds rules)

contacts :: ContactsRules -> Send -> IO Execute
contacts rules send = contactTool rules <$> googleContactSearch rules send

googleContactSearch :: ContactsRules -> Send -> IO ContactSearch
googleContactSearch rules send = lookupReady <$> onceSuccess (warm rules send)
  where
    lookupReady ready query = runExceptT (ExceptT ready *> ExceptT (retrieve query))
    retrieve query = requestJSON send request parse
      where
        requested = searchLimit query + 1
        request = lookupContacts rules (searchText query) requested
        parse = fmap (summarize rules (searchLimit query)) . decodeValue "contacts_invalid_response"

preferLocal :: ContactsRules -> AccountStore -> ContactSearch -> ContactSearch
preferLocal rules store cloud query = runExceptT (ExceptT (listContacts store) >>= ExceptT . matched)
  where
    matched entries = case filter (contactMatches (searchText query) . contactName) entries of
      [] -> maybe (cloud query) (pure . Right) (closeSearch rules query entries)
      exact -> pure (Right (localSearch rules query exact))

contactTool :: ContactsRules -> ContactSearch -> Execute
contactTool rules lookupContact name arguments _
  | name /= "contacts_search" = pure (Left (failure "contacts_unknown_tool"))
  | otherwise = runExceptT (except prepared >>= fmap toJSON . ExceptT . lookupContact)
  where
    prepared = decodeValue "contacts_invalid_arguments" arguments >>= prepareSearch rules
