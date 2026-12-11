module Baerbel.Runtime.Services
  ( Service (..), Services (..), withServices, checkServices, withCallServices, dispatch, emailContactSearch ) where

import Baerbel.Core.Services
    ( AccountSpec(..),
      ServiceRules(..),
      Toolset(..),
      accounts,
      googleAccount,
      googleRequirements,
      mutationPolicy,
      prefixErrors,
      mapsAuthorization,
      readSavedSpots,
      renderProfileContext )
import Baerbel.Core.TimeZones ( timeZones )
import Baerbel.Runtime.Calendar ( calendar, TimeZones(..) )
import Baerbel.Core.Accounts ( AccountConfig(..) )
import Baerbel.Runtime.Store.AddressBook (namesForNumber)
import Baerbel.Runtime.Contacts (ContactSearch, Query(..), SearchResult(..), contactTool, googleContactSearch, preferLocal, prepareSearch)
import Baerbel.Core.ProviderConfig (ContactsRules(..))
import Baerbel.Runtime.Directory (DirectoryRules, LookupCaller, greetingName, withDirectory)
import Baerbel.Runtime.Error ( Result, failure )
import Baerbel.Runtime.Gmail ( gmailSession )
import Baerbel.Runtime.Port.HTTP
    ( Client, Send, authenticated, send, sendWith )
import Baerbel.Runtime.Ledger
    ( Ledger, accountLedger, durable, lookupExisting )
import Baerbel.Runtime.Maps ( maps )
import Baerbel.Runtime.NoteMail ( NoteDelivery, noteSession )
import Baerbel.Runtime.OAuth ( tokenSource )
import Baerbel.Core.OAuth ( checkCredentials )
import Baerbel.Runtime.Store.Database ( AccountStore )
import Baerbel.Runtime.Store.Accounts ( accountMemory, googleCredentials )
import Baerbel.Runtime.Profile
    ( ProfileStore(profileRead), profile )
import Baerbel.Runtime.Provider ( Execute )
import Baerbel.Runtime.Windguru ( windguru )
import Baerbel.Runtime.Worker ( withWorker )
import Control.Monad ( void )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson ( Value )
import Data.Map.Strict ( Map )
import Data.Maybe ( catMaybes, fromMaybe, listToMaybe )
import Data.Text ( Text )
import Data.Time ( getCurrentTime )
import qualified Data.Map.Strict as Map
    ( lookup, member, fromList )
import qualified Data.Text as Text
    ( isPrefixOf, null, replace, words )

-- Immutable descriptions and explicit effect capabilities, scoped by the caller.
data Service = Service
  { servicePrefix :: Text, serviceTools :: [Value], serviceExecute :: Execute }

data Services = Services
  { serviceFactories :: Factories
  , ownerProfileContext :: Maybe (IO (Result Text))
  , lookupPublicCaller :: LookupCaller
  , deliverOwnerNote :: Maybe (IO NoteDelivery)
  -- The owner's mail tools, their speech observer, and a way to queue a task
  -- (identifier, text) whose result is emailed to the owner.
  , ownerMail :: Maybe (IO (Execute, Value -> IO (), Text -> Text -> IO ()))
  }
data Factory = Shared Service | Scoped (IO Service)
type Factories = [Factory]

sharedService :: Text -> [Value] -> Execute -> Factory
sharedService name schemas execute = Shared (Service name schemas execute)

scopedService :: Text -> [Value] -> IO Execute -> Factory
scopedService name schemas prepare = Scoped (Service name schemas <$> prepare)
type Accounts = Map Text Send

withServices :: Client -> AccountStore -> ServiceRules -> AccountConfig -> (Services -> IO (Result a)) -> IO (Result a)
withServices client store rules account action = runExceptT $ do
  let sender = sendWith (mutationPolicy (httpMutations rules)) client
  prepared <- ExceptT (prepareAccounts store rules account sender)
  ExceptT (bindGoogle store rules account sender action prepared)

-- Gmail needs the private PIN; without one it stays unconnected.
prepareAccounts :: AccountStore -> ServiceRules -> AccountConfig -> Send -> IO (Result Accounts)
prepareAccounts store rules account sender = do
  results <- traverse (prepareAccount store rules sender) (filter wanted accounts)
  pure (Map.fromList . catMaybes <$> sequence results)
  where
    locked = Text.null (pinHash account)
    wanted (AccountSpec name _ _) = not (locked && name == "gmail")

prepareAccount :: AccountStore -> ServiceRules -> Send -> AccountSpec -> IO (Result (Maybe (Text, Send)))
prepareAccount store rules sender spec@(AccountSpec name _ _) = runExceptT $ do
  loaded <- ExceptT (googleCredentials store name)
  credentials <- except (traverse (checkCredentials endpoint required allowed) loaded)
  lift (traverse bind credentials)
  where
    (endpoint, required, allowed) = googleRequirements (serviceGoogle rules) spec
    bind credentials = do
      source <- tokenSource sender endpoint required allowed credentials
      let authorized request = prefixErrors name <$> authenticated source sender request
      pure (name, authorized)

bindGoogle :: AccountStore -> ServiceRules -> AccountConfig -> Send -> (Services -> IO (Result a)) -> Accounts -> IO (Result a)
bindGoogle store rules account sender action prepared = openLedger "gmail" withMail
  where
    openLedger name next
      | not (Map.member name prepared) = next Nothing
      | otherwise = next (Just (accountLedger store name))
    withMail mailLedger = openLedger "calendar" (withCalendar mailLedger)
    withCalendar mailLedger calendarLedger = runExceptT $ do
      stored <- ExceptT (accountProfile store rules)
      ExceptT (bindDirectory (assembleServices store rules account sender prepared mailLedger calendarLedger stored))
    bindDirectory services = withDirectory directory directorySender (action . services . screeningLookup directory store)
    directory = callerDirectory rules
    directorySender
      | screening account = Map.lookup "contacts" prepared
      | otherwise = Nothing

screeningLookup :: DirectoryRules -> AccountStore -> LookupCaller -> LookupCaller
screeningLookup rules store cloud number = do
  local <- namesForNumber store number
  case local of
    Right [] -> cloud number
    Right [name] -> pure (listToMaybe (Text.words name) >>= greetingName rules)
    _ -> pure Nothing

assembleServices :: AccountStore -> ServiceRules -> AccountConfig -> Send -> Accounts -> Maybe Ledger -> Maybe Ledger -> ProfileStore -> LookupCaller -> Services
assembleServices book rules account sender prepared mailLedger calendarLedger store lookupCaller =
  Services (primary ++ extras) (Just (profileContext rules store)) lookupCaller (noteDelivery rules prepared mailLedger) Nothing
  where
    primary = googleServices rules prepared mailLedger calendarLedger
    extras = otherServices book rules account sender prepared store

noteDelivery :: ServiceRules -> Accounts -> Maybe Ledger -> Maybe (IO NoteDelivery)
noteDelivery rules prepared mailLedger = deliver <$> Map.lookup "gmail" prepared <*> mailLedger
  where deliver authorized ledger = noteSession (noteMail rules) (toolsetRules (gmailToolset rules)) authorized (durable ledger) getCurrentTime

googleServices :: ServiceRules -> Accounts -> Maybe Ledger -> Maybe Ledger -> Factories
googleServices rules prepared mailLedger calendarLedger = mail ++ agenda
  where
  Toolset mailRules mailSchemas = gmailToolset rules
  Toolset agendaRules agendaSchemas = calendarToolset rules
  mail = make "gmail" mailLedger (\sender ledger ->
    scopedService "gmail" mailSchemas (gmailSession mailRules sender (durable ledger) getCurrentTime))
  agenda = make "calendar" calendarLedger (\sender ledger ->
    sharedService "calendar" agendaSchemas (calendar agendaRules sender (durable ledger) (lookupExisting ledger) timeZones))
  make name ledger build = case (Map.lookup name prepared, ledger) of
    (Just sender, Just state) -> [build sender state]
    _ -> []

otherServices :: AccountStore -> ServiceRules -> AccountConfig -> Send -> Accounts -> ProfileStore -> Factories
otherServices book rules account sender prepared store = concat
  [ storedProfile rules store
  , contactServices rules book (Map.lookup "contacts" prepared)
  , mapServices rules sender
  , windServices rules account sender store
  ]

storedProfile :: ServiceRules -> ProfileStore -> Factories
storedProfile rules store = [sharedService "profile" schemas (profile profileRules store getCurrentTime)]
  where Toolset profileRules schemas = profileToolset rules

contactServices :: ServiceRules -> AccountStore -> Maybe Send -> Factories
contactServices rules store sender = [scopedService "contacts" schemas open]
  where
    Toolset contacts schemas = contactsToolset rules
    open = do
      cloud <- traverse (googleContactSearch contacts) sender
      let fallback = fromMaybe noContacts cloud
          search = preferLocal contacts store fallback
      pure (contactTool contacts search)

noContacts :: ContactSearch
noContacts _ = pure (Right (SearchResult "ok" "address_book" [] 0 False False "account" True))

emailContactSearch :: ServiceRules -> Client -> AccountStore -> Text -> IO (Result SearchResult)
emailContactSearch rules client store name = runExceptT $ do
  search <- except (prepareSearch contacts query)
  ExceptT (preferLocal contacts store fallback search)
  where
    contacts = toolsetRules (contactsToolset rules)
    query = Query name (contactsSearchLimit contacts)
    plain = send client
    fallback search = runExceptT $ do
      spec <- except (googleAccount "contacts")
      account <- ExceptT (prepareAccount store rules plain spec)
      ExceptT (cloud search account)
    cloud search Nothing = noContacts search
    cloud search (Just (_, sender)) = do
      lookupContact <- googleContactSearch contacts sender
      lookupContact search

mapServices :: ServiceRules -> Send -> Factories
mapServices rules sender
  | Text.null key = []
  | otherwise = [scopedService "maps" schemas (maps mapsRules (mapsRoute rules) (Text.replace key "[redacted]") authorized elevation getCurrentTime)]
  where
  Toolset mapsRules schemas = mapsToolset rules
  key = mapsKey rules
  authorized request = sender (mapsAuthorization mapsRules key request)
  elevation = mapsElevation rules

withCallServices :: Services -> ([Service] -> IO (Result a)) -> IO (Result a)
withCallServices services action = traverse open (serviceFactories services) >>= scopeServices action
  where
    open (Shared service) = pure service
    open (Scoped prepare) = prepare

scopeServices :: ([Service] -> IO (Result a)) -> [Service] -> IO (Result a)
scopeServices action [] = action []
scopeServices action (service : rest)
  | servicePrefix service == "profile" = withWorker execute (\submit -> remaining service {serviceExecute = queued submit})
  | otherwise = remaining service
  where
    remaining current = scopeServices (action . (current :)) rest
    execute (name, arguments, ident) = serviceExecute service name arguments ident
    queued submit name arguments ident = submit (name, arguments, ident)

dispatch :: [Service] -> Execute
dispatch services name arguments ident = case filter matches services of
  service : _ -> serviceExecute service name arguments ident
  [] -> pure (Left (failure "tool_unavailable"))
  where
  matches service = (servicePrefix service <> "_") `Text.isPrefixOf` name

windServices :: ServiceRules -> AccountConfig -> Send -> ProfileStore -> Factories
windServices rules account sender store
  | not (useWindguru account) = []
  | otherwise = [scopedService "windguru" schemas prepare]
  where
    Toolset windRules schemas = windToolset rules
    forecast = readSavedSpots . fmap Just <$> profileRead store
    prepare = windguru windRules sender getCurrentTime (zonedInstant timeZones) forecast

accountProfile :: AccountStore -> ServiceRules -> IO (Result ProfileStore)
accountProfile scoped rules = fmap (store <$) (profileRead store)
  where store = accountMemory (memoryRules rules) scoped

profileContext :: ServiceRules -> ProfileStore -> IO (Result Text)
profileContext rules store = Right . renderProfileContext (toolsetRules (profileToolset rules)) (profilePrefix rules) <$> profileRead store

checkServices :: Client -> AccountStore -> ServiceRules -> AccountConfig -> IO (Result ())
checkServices client store rules account = do
  accountsResult <- prepareAccounts store rules account (send client)
  profileResult <- accountProfile store rules
  pure (void accountsResult <* profileResult)
