module Baerbel.Runtime.Asterisk (InstallStatus(..), preview, install, restore, buildRoster) where

import Data.Bifunctor (first)
import Baerbel.Core.Accounts (validId)
import Baerbel.Core.Asterisk
import Baerbel.Core.Error (failure, orFailure, Result)
import Baerbel.Core.PhoneNumber (CallingCodes, callingCode)
import Baerbel.Core.Routing (isE164)
import Baerbel.Runtime.Config (readConfig)
import Baerbel.Runtime.Error (ioResult)
import Baerbel.Runtime.Storage (atomicWrite)
import Baerbel.Runtime.Store.Accounts (sipLines)
import Baerbel.Runtime.Store.Database (withDatabase)
import Control.Monad (filterM, unless, void, when)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Bytes8
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import qualified Data.Yaml as Yaml
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, removeFile, removeDirectoryRecursive)
import System.Exit (ExitCode(..))
import System.FilePath (replaceFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)

-- The calling codes from the phone data, which ships next to the templates.
readCallingCodes :: FilePath -> IO (Result CallingCodes)
readCallingCodes templates = (>>= metadata) <$> readConfig "phone_config" (replaceFileName templates "phone-numbers.json")
  where metadata = orFailure "phone_config_invalid" . Map.lookup ("metadata" :: Text)

-- The schema ships next to the templates.
readRoster :: CallingCodes -> Text -> FilePath -> IO (Result Roster)
readRoster codes info templates = (>>= buildRoster codes) <$> withDatabase info (replaceFileName templates "schema.sql") sipLines

buildRoster :: CallingCodes -> ([(Text, Text, Text)], [(Text, Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)]) -> Result Roster
buildRoster codes ([(number, user, secret)], dedicated) = Roster <$> sip codes number user secret <*> (Map.fromList <$> traverse row dedicated)
  where
    row (ident, phone, Just did, Just name, Just password, outbound) | validId ident && isE164 phone = siteLine <$> sip codes did name password
      where siteLine line = (ident, ProLine line phone outbound)
    row _ = Left (failure "pro_sip_account_required")
buildRoster _ _ = Left (failure "shared_sip_account_required")

sip :: CallingCodes -> Text -> Text -> Text -> Result Sip
sip codes number user secret
  | isE164 number && all singleLine [user, secret] = (\code -> Sip number code user secret) <$> callingCode codes number
  | otherwise = Left (failure "invalid_sip_account")
  where singleLine value = not (Text.null value || Text.any (\char -> char == '\n' || char == '\r') value)

readYaml :: Yaml.FromJSON a => FilePath -> IO (Result a)
readYaml config = (>>= decode) <$> loaded
  where
    loaded = ioResult "asterisk_yaml_unavailable" (Yaml.decodeFileEither config)
    decode = first (const (failure "invalid_asterisk_yaml"))

data Plan = Plan
  {planDirectory :: FilePath, planFiles :: Map FilePath Text, planParents :: Map FilePath Bytes.ByteString
  , planEndpoints :: [String]}

readPlan :: FilePath -> String -> FilePath -> IO (Result Plan)
readPlan config database templates = runExceptT (inputs >>= build)
  where
    inputs = (,,) <$> ExceptT (readYaml config) <*> roster <*> sources
    roster = ExceptT (readCallingCodes templates) >>= ExceptT . load
    load codes = readRoster codes (Text.pack database) templates
    sources = ExceptT (ioResult "asterisk_templates_unavailable" (readTemplates templates))
    build (site, linesByAccount, templatesByName) = except rendered >>= ExceptT . complete
      where
        rendered = renderSite site linesByAccount templatesByName
        complete files = completePlan (siteDirectory site) files (wireModules (Map.keys files)) endpoints
        accounts = proSip linesByAccount
        outgoing = Map.keys (Map.filter (isJust . proLineOutboundPassword) accounts)
        endpoints = map Text.unpack (map proEndpoint (Map.keys accounts) ++ map outboundProEndpoint outgoing)

readTemplates :: FilePath -> IO (Map FilePath Text)
readTemplates root = traverse Text.readFile sources
  where sources = Map.fromList [(name, root </> (name <> ".in")) | name <- templateNames]

completePlan :: FilePath -> Map FilePath Text -> (FilePath -> Text -> Text) -> [String] -> IO (Result Plan)
completePlan root files wire endpoints = fmap assemble <$> ioResult "asterisk_configuration_unavailable" (readModules root)
  where
    assemble modules = Plan root files (Map.mapMaybeWithKey changed modules) endpoints
    changed name old
      | new == old = Nothing
      | otherwise = Just new
      where new = Bytes8.pack (Text.unpack (wire name (Text.decodeLatin1 old)))

preview :: FilePath -> String -> FilePath -> FilePath -> IO (Result ())
preview config database templates destination = runExceptT (ExceptT (readPlan config database templates) >>= ExceptT . savePlan destination)

savePlan :: FilePath -> Plan -> IO (Result ())
savePlan destination plan = saveBytes destination (stagedFiles (planFiles plan) (planParents plan))

stagedFiles :: Map FilePath Text -> Map FilePath Bytes.ByteString -> Map FilePath Bytes.ByteString
stagedFiles files parents = Map.union (Map.map Text.encodeUtf8 files) (Map.mapKeys ("parent-" <>) parents)

saveBytes :: FilePath -> Map FilePath Bytes.ByteString -> IO (Result ())
saveBytes folder files = runExceptT (ExceptT (createPrivate folder) *> ExceptT saved)
  where
    saved = sequence_ <$> Map.traverseWithKey save files
    save name = atomicWrite (folder </> name)

createPrivate :: FilePath -> IO (Result ())
createPrivate folder = command "install" ["-d", "-m", "0700", folder]

data InstallStatus = Updated | Current

install :: FilePath -> String -> FilePath -> FilePath -> IO (Result InstallStatus)
install config database templates backup = runExceptT (ExceptT (readPlan config database templates) >>= ExceptT . applyPlan backup)

applyPlan :: FilePath -> Plan -> IO (Result InstallStatus)
applyPlan backup plan = runExceptT (ExceptT current >>= update)
  where
    root = planDirectory plan
    files = planFiles plan
    parents = planParents plan
    current = ioResult "asterisk_configuration_unavailable" (currentFiles root files)
    backupFiles = backupPaths root backup (Map.keys files) (Map.keys parents)
    update same
      | Map.null parents && same = pure Current
      | otherwise = Updated <$ (ExceptT idle *> ExceptT backupFiles *> ExceptT (applyOrRestore backup plan))

currentFiles :: FilePath -> Map FilePath Text -> IO Bool
currentFiles root files = doesDirectoryExist destination >>= compareDirectory
  where
    destination = root </> "phone-assistant"
    names = Map.keys files
    compareDirectory False = pure False
    compareDirectory True = listDirectory destination >>= compareNames . sort
    compareNames present
      | present == names = matchesAll <$> previous <*> Map.traverseWithKey matches files
      | otherwise = pure False
    matchesAll old same = not (or old) && and same
    previous = traverse (doesFileExist . (root </>) . ("phone-assistant-" <>)) names

    matches name expected = (== Text.encodeUtf8 expected) <$> Bytes.readFile (destination </> name)

readModules :: FilePath -> IO (Map FilePath Bytes.ByteString)
readModules root = filterM (doesFileExist . (root </>)) moduleNames >>= traverse Bytes.readFile . sources
  where sources paths = Map.fromList [(path, root </> path) | path <- paths]

backupPaths :: FilePath -> FilePath -> [FilePath] -> [FilePath] -> IO (Result ())
backupPaths root backup names parents = runExceptT (ExceptT (createPrivate backup) *> ExceptT installed >>= copy)
  where
    installed = ioResult "asterisk_backup_unavailable" (doesDirectoryExist (root </> "phone-assistant"))
    copy exists = ExceptT (copyPresent root backup sources)
      where sources = parents ++ map ("phone-assistant-" <>) names ++ ["phone-assistant" | exists]

copyPresent :: FilePath -> FilePath -> [FilePath] -> IO (Result ())
copyPresent from to paths = fmap sequence_ (traverse copy paths)
  where
    copy name = runExceptT (ExceptT exists >>= copyIfPresent)
      where
        source = from </> name
        exists = ioResult "asterisk_backup_unavailable" (present source)
        copyIfPresent found = when found (ExceptT (command "cp" ["-a", "--", source, to]))

    present path = (||) <$> doesFileExist path <*> doesDirectoryExist path

applyOrRestore :: FilePath -> Plan -> IO (Result ())
applyOrRestore backup plan = runExceptT apply >>= either rollback (pure . Right)
  where
    root = planDirectory plan
    files = planFiles plan
    stage = withSystemTempDirectory "baerbel-asterisk" (installFiles root files (planParents plan))
    apply = ExceptT stage *> ExceptT (removeOld root (Map.keys files)) *> ExceptT (restart (planEndpoints plan))
    rollback issue = Left issue <$ restore root backup

installFiles :: FilePath -> Map FilePath Text -> Map FilePath Bytes.ByteString -> FilePath -> IO (Result ())
installFiles root files parents staging = runExceptT (mapM_ ExceptT [save, clear, create, managed, parentFiles])
  where
    target = root </> "phone-assistant"
    save = saveBytes staging (stagedFiles files parents)
    clear = ioResult "asterisk_configuration_unavailable" (clearManaged root)
    create = command "install" ["-d", "-m", "0750", "-g", "asterisk", target]
    managed = sequence_ <$> traverse copyManaged (Map.keys files)
    parentFiles = sequence_ <$> traverse copyParent (Map.keys parents)

    copyManaged name = command "install" ["-m", "0640", "-g", "asterisk", staging </> name, target </> name]
    copyParent name = command "dd" ["if=" <> (staging </> ("parent-" <> name)), "of=" <> (root </> name), "status=none"]

removeOld :: FilePath -> [FilePath] -> IO (Result ())
removeOld root names = ioResult "asterisk_archive_unavailable" (mapM_ retire names)
  where
    retire name = doesFileExist path >>= flip when (removeFile path)
      where path = root </> ("phone-assistant-" <> name)

restore :: FilePath -> FilePath -> IO (Result ())
restore root backup = runExceptT (ExceptT paths >>= replace)
  where
    paths = ioResult "asterisk_backup_unavailable" (listDirectory backup)
    clear = ioResult "asterisk_restore_unavailable" (clearManaged root)
    replace names = ExceptT clear *> ExceptT (copyPresent backup root names) *> ExceptT (restart [])

clearManaged :: FilePath -> IO ()
clearManaged root = doesDirectoryExist installed >>= flip when (removeDirectoryRecursive installed)
  where installed = root </> "phone-assistant"

idle :: IO (Result ())
idle = (>>= check) <$> run "asterisk" ["-rx", "core show channels concise"]
  where
    check output | null output = Right ()
                 | otherwise = Left (failure "asterisk_has_active_calls")

restart :: [String] -> IO (Result ())
restart endpoints = runExceptT (reboot *> verifyRoute *> verifyEndpoints *> verifyIdentifiers)
  where
    reboot = ExceptT (command "systemctl" ["restart", "asterisk.service"])
      *> ExceptT (command "timeout" ["20", "asterisk", "-rx", "core waitfullybooted"])
    inspect query = ExceptT (run "asterisk" ["-rx", query])
    verifyRoute = inspect ("dialplan show " <> Text.unpack accountEntryContext) >>= except . checkRoute
    checkRoute report = unless ("127.0.0.1:4573/account" `Text.isInfixOf` Text.pack report) (Left (failure "asterisk_account_route_missing"))
    verifyEndpoints = mapM_ (ExceptT . endpoint) (Text.unpack carrierEndpoint : endpoints)
    verifyIdentifiers = inspect "pjsip show identifiers" >>= except . checkIdentifierOrder

endpoint :: String -> IO (Result ())
endpoint name = (>>= validate) <$> run "asterisk" ["-rx", "pjsip show endpoint " <> name]
  where
    validate output = unless (any matches (lines output)) (Left (failure "asterisk_sip_endpoint_missing"))
    matches line = case words line of
      "Endpoint:" : ident : _ -> takeWhile (/= '/') ident == name
      _ -> False

checkIdentifierOrder :: String -> Result ()
checkIdentifierOrder output = case dropWhile (not . starts "header") (lines output) of
  _ : remaining | any (starts "ip") remaining -> Right ()
  _ -> Left (failure "asterisk_sip_identifier_order")
  where starts name line = take 1 (words line) == [name]

command :: FilePath -> [String] -> IO (Result ())
command file args = fmap void (run file args)

run :: FilePath -> [String] -> IO (Result String)
run file args = (>>= status) <$> ioResult "asterisk_command_unavailable" (readProcessWithExitCode file args "")
  where
    status (ExitSuccess, output, _) = Right output
    status _ = Left (failure "asterisk_command_failed")
