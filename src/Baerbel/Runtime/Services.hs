module Baerbel.Runtime.Services
  ( Service (..), Services (..), withServices, checkServices, withCallServices, dispatch, emailContactSearch ) where

import Baerbel.Core.Services
    ( AccountSpec(..),
      accounts,
      googleAccount,
      google,
      googleRequirements,
      mutationPolicy,
      prefixErrors,
      mapsAuthorization,
      readForecastSet,
      renderProfileContext )
import Baerbel.Core.TimeZones ( timeZones )
import Baerbel.Runtime.Calendar ( calendar, TimeZones(..) )
import Baerbel.Runtime.Config
    ( Settings, setting, rule, toolDefinitions, booleanSetting )
import Baerbel.Runtime.AddressBook (namesForNumber)
import Baerbel.Runtime.Contacts (ContactSearch, Query(..), SearchResult(..), contactTool, googleContactSearch, preferLocal, prepareSearch)
import Baerbel.Core.ProviderConfig (ContactsRules(..))
import Baerbel.Runtime.Directory (DirectoryRules, LookupCaller, greetingName, withDirectory)
import Baerbel.Runtime.Error ( Result, failure )
import Baerbel.Runtime.Gmail ( gmailSession )
import Baerbel.Runtime.HTTP
    ( Send, newSender, newSenderWith, authenticated )
import Baerbel.Runtime.Ledger
    ( Ledger, withAccountLedger, durable, lookupExisting )
import Baerbel.Runtime.Maps ( maps )
import Baerbel.Runtime.NoteMail ( NoteDelivery, noteSession )
import Baerbel.Runtime.OAuth ( tokenSource )
import Baerbel.Core.OAuth ( checkCredentials )
import Baerbel.Runtime.Storage ( AccountStore )
import Baerbel.Runtime.UserDatabase ( accountMemory, googleCredentials )
import Baerbel.Runtime.Profile
    ( ProfileStore(profileRead), profile )
import Baerbel.Runtime.Provider ( Execute )
import Baerbel.Runtime.Windguru ( windguru )
import Baerbel.Runtime.Worker ( withWorker )
import Control.Monad ( void )
import Data.Aeson ( Value )
import Data.Map.Strict ( Map )
import Data.Maybe ( catMaybes, fromMaybe, listToMaybe )
import Data.Text ( Text )
import Data.Time ( getCurrentTime )
import qualified Baerbel.Runtime.Effects as Effects ( continue, mapResult )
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

withServices :: AccountStore -> Settings -> (Services -> IO (Result a)) -> IO (Result a)
withServices store settings action = Effects.continue prepare policy
  where
  policy = rule settings "http" "mutations"
  prepare mutations = do
    sender <- newSenderWith (mutationPolicy mutations)
    prepared <- prepareAccounts store settings sender
    Effects.continue (bindGoogle store settings sender action) prepared

prepareAccounts :: AccountStore -> Settings -> Send -> IO (Result Accounts)
prepareAccounts store settings sender = do
  results <- traverse (prepareAccount store settings sender) accounts
  pure (Map.fromList . catMaybes <$> sequence results)

prepareAccount :: AccountStore -> Settings -> Send -> AccountSpec -> IO (Result (Maybe (Text, Send)))
prepareAccount store settings sender spec@(AccountSpec name _ _)
  | name == "gmail", Text.null pin = pure (Right Nothing)
  | otherwise = Effects.continue prepare requirements
  where
    pin = setting settings "PHONE_ASSISTANT_PRIVATE_PIN_HASH"
    requirements = (`googleRequirements` spec) <$> google settings
    prepare (endpoint, required, allowed) = do
      loaded <- readCredentials endpoint required allowed
      Effects.continue (fmap sequenceA . traverse (bind endpoint required allowed)) loaded
    readCredentials endpoint required allowed =
      Effects.mapResult (traverse (checkCredentials endpoint required allowed)) (googleCredentials store name)
    bind endpoint required allowed credentials = do
      source <- tokenSource sender endpoint required allowed credentials
      let authorized request = prefixErrors name <$> authenticated source sender request
      pure (Right (name, authorized))

bindGoogle :: AccountStore -> Settings -> Send -> (Services -> IO (Result a)) -> Accounts -> IO (Result a)
bindGoogle store settings sender action prepared = openLedger "gmail" withMail
  where
    openLedger name next
      | not (Map.member name prepared) = next Nothing
      | otherwise = withAccountLedger store name (next . Just)
    withMail mailLedger = openLedger "calendar" (withCalendar mailLedger)
    withCalendar mailLedger calendarLedger = do
      stored <- accountProfile store settings
      let assembled = stored >>= assembleServices store settings sender prepared mailLedger calendarLedger
      Effects.continue bindDirectory assembled
    bindDirectory services = Effects.continue withLookup directoryRules
      where withLookup rules = withDirectory rules directorySender (action . services . screeningLookup rules store)
    directoryRules = rule settings "incoming_contacts" "directory"
    directorySender
      | booleanSetting settings "INCOMING_SCREENING_ENABLED" == Right True = Map.lookup "contacts" prepared
      | otherwise = Nothing

screeningLookup :: DirectoryRules -> AccountStore -> LookupCaller -> LookupCaller
screeningLookup rules store cloud number = do
  local <- namesForNumber store number
  case local of
    Right [] -> cloud number
    Right [name] -> pure (listToMaybe (Text.words name) >>= greetingName rules)
    _ -> pure Nothing

assembleServices :: AccountStore -> Settings -> Send -> Accounts -> Maybe Ledger -> Maybe Ledger -> ProfileStore -> Result (LookupCaller -> Services)
assembleServices book settings sender prepared mailLedger calendarLedger store = do
  primary <- googleServices settings prepared mailLedger calendarLedger
  extras <- otherServices book settings sender prepared store
  context <- profileContext settings store
  note <- noteDelivery settings prepared mailLedger
  Right (\lookupCaller -> Services (primary ++ extras) context lookupCaller note Nothing)

noteDelivery :: Settings -> Accounts -> Maybe Ledger -> Result (Maybe (IO NoteDelivery))
noteDelivery settings prepared mailLedger = case (Map.lookup "gmail" prepared, mailLedger) of
  (Just authorized, Just ledger) -> do
    rules <- rule settings "notes" "mail"
    mailRules <- rule settings "providers" "gmail"
    Right (Just (noteSession rules mailRules authorized (durable ledger) getCurrentTime))
  _ -> Right Nothing

googleServices :: Settings -> Accounts -> Maybe Ledger -> Maybe Ledger -> Result Factories
googleServices settings prepared mailLedger calendarLedger = do
  mailRules <- rule settings "providers" "gmail"
  calendarRules <- rule settings "providers" "calendar"
  let mail = make "gmail" "GMAIL_TOOLS" mailLedger (\schemas sender ledger ->
        scopedService "gmail" schemas (gmailSession mailRules sender (durable ledger) getCurrentTime))
      agenda = make "calendar" "CALENDAR_TOOLS" calendarLedger (\schemas sender ledger ->
        sharedService "calendar" schemas (calendar calendarRules sender (durable ledger) (lookupExisting ledger) timeZones))
  pure (mail ++ agenda)
  where
  make name group ledger build = case (Map.lookup name prepared, ledger) of
    (Just sender, Just state) -> [build (toolDefinitions settings group) sender state]
    _ -> []

otherServices :: AccountStore -> Settings -> Send -> Accounts -> ProfileStore -> Result Factories
otherServices book settings sender prepared store = concat <$> sequence
  [ storedProfile settings store
  , contactServices settings book (Map.lookup "contacts" prepared)
  , mapServices settings sender
  , windServices settings sender store
  ]

storedProfile :: Settings -> ProfileStore -> Result Factories
storedProfile settings store = do
  rules <- rule settings "providers" "profile"
  let schemas = toolDefinitions settings "PROFILE_TOOLS"
  Right [sharedService "profile" schemas (profile rules store getCurrentTime)]

contactServices :: Settings -> AccountStore -> Maybe Send -> Result Factories
contactServices settings store sender = do
  rules <- rule settings "providers" "contacts"
  pure [scopedService "contacts" schemas (open rules)]
  where
    schemas = toolDefinitions settings "CONTACTS_TOOLS"
    open rules = do
      cloud <- traverse (googleContactSearch rules) sender
      let fallback = fromMaybe noContacts cloud
          search = preferLocal rules store fallback
      pure (contactTool rules search)

noContacts :: ContactSearch
noContacts _ = pure (Right (SearchResult "ok" "address_book" [] 0 False False "account" True))

emailContactSearch :: Settings -> AccountStore -> Text -> IO (Result SearchResult)
emailContactSearch settings store name = Effects.continue search (rule settings "providers" "contacts")
  where
    search rules = do
      let query = Query name (contactsSearchLimit rules)
      Effects.continue (preferLocal rules store (fallback rules)) (prepareSearch rules query)
    fallback rules query = do
      sender <- newSender
      account <- Effects.continue (prepareAccount store settings sender) (googleAccount "contacts")
      Effects.continue (cloud rules query) account
    cloud _ query Nothing = noContacts query
    cloud rules query (Just (_, sender)) = do
      lookupContact <- googleContactSearch rules sender
      lookupContact query

mapServices :: Settings -> Send -> Result Factories
mapServices settings sender
  | Text.null key = Right []
  | otherwise = do
      rules <- rule settings "providers" "maps"
      routeRules <- rule settings "providers" "route"
      pure [scopedService "maps" schemas (maps rules routeRules (Text.replace key "[redacted]") authorized elevation getCurrentTime)]
  where
  key = setting settings "GOOGLE_MAPS_API_KEY"
  authorized request = sender (mapsAuthorization key request)
  schemas = toolDefinitions settings "MAPS_TOOLS"
  elevation = booleanSetting settings "PHONE_ASSISTANT_MAPS_ELEVATION" == Right True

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

windServices :: Settings -> Send -> ProfileStore -> Result Factories
windServices settings sender store
  | not enabled = Right []
  | otherwise = do
      rules <- rule settings "providers" "windguru"
      let forecast = readForecastSet . fmap Just <$> profileRead store
          prepare = windguru rules sender getCurrentTime (zonedInstant timeZones) forecast
      Right [scopedService "windguru" schemas prepare]
  where
    enabled = booleanSetting settings "PHONE_ASSISTANT_WINDGURU" == Right True
    schemas = toolDefinitions settings "WINDGURU_TOOLS" ++ toolDefinitions settings "WINDGURU_SET_TOOL"

accountProfile :: AccountStore -> Settings -> IO (Result ProfileStore)
accountProfile scoped settings = Effects.continue prepare (rule settings "profile" "store")
  where
    prepare rules = do
      let store = accountMemory rules scoped
      checked <- profileRead store
      pure (store <$ checked)

profileContext :: Settings -> ProfileStore -> Result (Maybe (IO (Result Text)))
profileContext settings store = do
  rules <- rule settings "providers" "profile"
  prefix <- rule settings "profile" "contextPrefix"
  Right (Just (Right . renderProfileContext rules prefix <$> profileRead store))

checkServices :: AccountStore -> Settings -> IO (Result ())
checkServices store settings = do
  sender <- newSender
  accountsResult <- prepareAccounts store settings sender
  profileResult <- accountProfile store settings
  pure (void accountsResult <* profileResult)
