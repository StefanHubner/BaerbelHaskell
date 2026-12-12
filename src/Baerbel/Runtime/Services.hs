module Baerbel.Runtime.Services
  ( Service (..), Services (..), withServices, checkServices, withCallServices, dispatch, meterSend, emailContactSearch ) where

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
import Baerbel.Core.JSON (textField)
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
    ( accountLedger, durable, lookupExisting )
import Baerbel.Runtime.Maps ( maps )
import Baerbel.Runtime.Mail ( OwnerMail )
import Baerbel.Runtime.OAuth ( tokenSource )
import Baerbel.Core.OAuth ( checkCredentials )
import Baerbel.Runtime.Store.Database ( AccountStore )
import Baerbel.Runtime.Store.Accounts ( accountMemory, googleCredentials )
import Baerbel.Runtime.Profile
    ( ProfileStore(profileRead), profile )
import Baerbel.Runtime.Provider ( Execute )
import Baerbel.Runtime.Windguru ( windguru )
import Baerbel.Runtime.Worker ( withWorker )
import Control.Exception (finally)
import Control.Monad ( void )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson ( Value )
import Data.Map.Strict ( Map )
import Data.Maybe ( catMaybes, isNothing, fromMaybe, listToMaybe )
import Data.Text ( Text )
import Data.Time ( getCurrentTime )
import qualified Data.Map.Strict as Map
    ( lookup, fromList )
import qualified Data.Text as Text
    ( null, replace, words )

-- Immutable descriptions and explicit effect capabilities, scoped by the caller.
data Service = Service
  { serviceName :: Text, serviceTools :: [Value], serviceExecute :: Execute }

data Services = Services
  { serviceFactories :: Factories
  , ownerProfileContext :: Maybe (IO (Result Text))
  , lookupPublicCaller :: LookupCaller
  , ownerMail :: Maybe (IO OwnerMail)
  }
data Factory = Shared Service | Scoped (IO Service)
type Factories = [Factory]

sharedService :: Text -> [Value] -> Execute -> Factory
sharedService name schemas execute = Shared (Service name schemas execute)

scopedService :: Text -> [Value] -> IO Execute -> Factory
scopedService name schemas prepare = Scoped (Service name schemas <$> prepare)
type Accounts = Map Text Send

type RequestMeter = Text -> IO ()

meterSend :: RequestMeter -> Text -> Send -> Send
meterSend meter service sender request = sender request `finally` meter service

withServices :: Client -> AccountStore -> RequestMeter -> ServiceRules -> AccountConfig -> (Services -> IO (Result a)) -> IO (Result a)
withServices client store meter rules account action = runExceptT (ExceptT prepared >>= bind)
  where
    sender = sendWith (mutationPolicy (httpMutations rules)) client
    prepared = prepareAccounts store rules account sender meter
    bind authorized = ExceptT (accountProfile store rules) >>= open authorized
    open authorized profileStore = ExceptT (withDirectory directory directorySender session)
      where
        directory = callerDirectory rules
        directorySender
          | screening account = Map.lookup "contacts" authorized
          | otherwise = Nothing
        services = assembleServices store meter rules account sender authorized profileStore
        session = action . services . screeningLookup directory store

prepareAccounts :: AccountStore -> ServiceRules -> AccountConfig -> Send -> RequestMeter -> IO (Result Accounts)
prepareAccounts store rules account sender meter = fmap (Map.fromList . catMaybes) <$> runExceptT (traverse prepare (filter wanted accounts))
  where
    locked = isNothing (pinHash account)
    wanted (AccountSpec name _ _) = not (locked && name == "gmail")
    prepare spec@(AccountSpec name _ _) = ExceptT (prepareAccount store rules sender (serviceSend name) spec)
    serviceSend "gmail" = meterSend meter "google_gmail" sender
    serviceSend "calendar" = meterSend meter "google_calendar" sender
    serviceSend _ = sender

prepareAccount :: AccountStore -> ServiceRules -> Send -> Send -> AccountSpec -> IO (Result (Maybe (Text, Send)))
prepareAccount store rules sender serviceSend spec@(AccountSpec name _ _) = runExceptT $
  ExceptT (googleCredentials store name) >>= except . traverse validate >>= lift . traverse bind
  where
    (endpoint, required, allowed) = googleRequirements (serviceGoogle rules) spec
    validate = checkCredentials endpoint required allowed
    bind credentials = authorized <$> tokenSource sender endpoint required allowed credentials
    authorized source = (name, fmap (prefixErrors name) . authenticated source serviceSend)

screeningLookup :: DirectoryRules -> AccountStore -> LookupCaller -> LookupCaller
screeningLookup rules store cloud number = namesForNumber store number >>= choose
  where
    choose (Right []) = cloud number
    choose (Right [name]) = pure (listToMaybe (Text.words name) >>= greetingName rules)
    choose _ = pure Nothing

assembleServices :: AccountStore -> RequestMeter -> ServiceRules -> AccountConfig -> Send -> Accounts -> ProfileStore -> LookupCaller -> Services
assembleServices book meter rules account sender prepared store lookupCaller =
  Services factories (Just (profileContext rules store)) lookupCaller Nothing
  where
    factories = googleServices book rules prepared ++ storedProfile rules store
      ++ contactServices rules book (Map.lookup "contacts" prepared)
      ++ mapServices rules (meterSend meter "google_maps" sender)
      ++ windServices rules account (meterSend meter "windguru" sender) store

googleServices :: AccountStore -> ServiceRules -> Accounts -> Factories
googleServices store rules prepared = catMaybes [service "gmail" mail, service "calendar" agenda]
  where
    Toolset mailRules mailSchemas = gmailToolset rules
    Toolset agendaRules agendaSchemas = calendarToolset rules
    service name build = build (accountLedger store name) <$> Map.lookup name prepared
    mail ledger sender = scopedService "gmail" mailSchemas (gmailSession mailRules sender (durable ledger) getCurrentTime)
    agenda ledger sender = sharedService "calendar" agendaSchemas (calendar agendaRules sender (durable ledger) (lookupExisting ledger) timeZones)

storedProfile :: ServiceRules -> ProfileStore -> Factories
storedProfile rules store = [sharedService "profile" schemas (profile profileRules store getCurrentTime)]
  where Toolset profileRules schemas = profileToolset rules

contactServices :: ServiceRules -> AccountStore -> Maybe Send -> Factories
contactServices rules store sender = [scopedService "contacts" schemas open]
  where
    Toolset contacts schemas = contactsToolset rules
    open = tool <$> traverse (googleContactSearch contacts) sender
    tool = contactTool contacts . preferLocal contacts store . fromMaybe noContacts

noContacts :: ContactSearch
noContacts _ = pure (Right (SearchResult "ok" "address_book" [] 0 False False "account" True))

emailContactSearch :: ServiceRules -> Client -> AccountStore -> Text -> IO (Result SearchResult)
emailContactSearch rules client store name = either (pure . Left) search (prepareSearch contacts query)
  where
    search = preferLocal contacts store fallback
    contacts = toolsetRules (contactsToolset rules)
    query = Query name (contactsSearchLimit contacts)
    plain = send client
    fallback prepared = runExceptT (account >>= ExceptT . cloud prepared)
    account = except (googleAccount "contacts") >>= ExceptT . prepareAccount store rules plain plain
    cloud prepared Nothing = noContacts prepared
    cloud prepared (Just (_, sender)) = googleContactSearch contacts sender >>= ($ prepared)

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
  | serviceName service == "profile" = withWorker execute (\submit -> remaining service {serviceExecute = queued submit})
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
  matches = any ((== Just name) . textField "name") . serviceTools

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
checkServices client store rules account = (*>) <$> prepared <*> profileResult
  where
    prepared = prepareAccounts store rules account (send client) (const (pure ()))
    profileResult = fmap void (accountProfile store rules)
