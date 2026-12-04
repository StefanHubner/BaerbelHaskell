module Main (main) where

import Baerbel.Core.Accounts (Subscriber)
import Baerbel.Core.Config (Settings)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Runtime.Accounts (issuePin, connectGoogle, loadInstallation)
import Baerbel.Runtime.Application (checkAccounts, checkConfiguration, runAccounts, runApplication)
import Baerbel.Runtime.CLI (runProgram, rejected)
import Baerbel.Runtime.Config (mergeConfig, portalPort)
import Baerbel.Runtime.Effects (continue)
import Baerbel.Runtime.Portal (activatePro, preparePro, runPortal)
import Baerbel.Runtime.Storage (AccountStore(..))
import Baerbel.Runtime.UserDatabase (enableEnterprise, saveOutboundSip)
import Baerbel.Runtime.Usage (importHistory)
import Data.Aeson (decodeStrict)
import qualified Data.ByteString.Char8 as BS
import Data.Maybe (mapMaybe)
import Control.Exception (bracket)
import Data.Map.Strict (Map)
import Data.Text (Text, pack)
import qualified Data.Text.IO as Text
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hFlush, hGetEcho, hPutStr, hPutStrLn, hSetEcho, stderr, stdin)

main :: IO ()
main = runProgram (getArgs >>= run)

run :: [String] -> IO ()
run ["--check", path] = check path Nothing
run ["--check", globalPath, localPath] = check globalPath (Just localPath)
run ["--issue-pin", path, ident] = issuePin path (pack ident) >>= report "PIN saved and SMS accepted."
run ["--connect-google", path, ident, service, token] =
  connectGoogle path (pack ident) (pack service) token >>= report "Google connection saved."
run ["--portal", path, frontend] = portalAction path (\settings db -> runPortal settings db frontend) ""
run ["--stage-pro", path, ident, did, file] = portalAction path stage "Pro line staged. Apply and check the Asterisk configuration."
  where stage _ db = preparePro db (pack ident) (pack did) file
run ["--activate-pro", path, ident] = portalAction path (\_ db -> activatePro db (pack ident)) "Pro account activated."
run ["--enable-enterprise", path, ident] = portalAction path (\_ db -> enableEnterprise db (pack ident)) "Enterprise account enabled."
run ["--import-history", path, ident] = portalAction path (\_ db -> importJournal db (pack ident)) ""
run ["--set-outbound-sip", path, ident] = portalAction path (\_ db -> configureOutboundSip db (pack ident)) "Outgoing SIP password saved."
run ["--merge-config", release, installed, target] = mergeConfig release installed target >>= report ""
run ["--portal-port", path] = portalPort path >>= either rejected print
run [path] = start path Nothing
run [globalPath, localPath] = start globalPath (Just localPath)
run _ = putStrLn "Usage: phone-assistant-server [--check] CONFIG | --import-history CONFIG ACCOUNT < JOURNAL | --portal CONFIG FRONTEND | --stage-pro CONFIG REGISTRATION DID SIP_FILE | --activate-pro CONFIG REGISTRATION | --enable-enterprise CONFIG ACCOUNT | --set-outbound-sip CONFIG ACCOUNT | --issue-pin CONFIG ACCOUNT | --connect-google CONFIG ACCOUNT SERVICE TOKEN_FILE | --merge-config RELEASE INSTALLED TARGET | --portal-port CONFIG" >> exitFailure

configureOutboundSip :: FilePath -> Text -> IO (Result ())
configureOutboundSip path ident = do
  password <- bracket (hGetEcho stdin) (hSetEcho stdin) (const hidden)
  hPutStrLn stderr ""
  saveOutboundSip (AccountStore path ident) password
  where
    hidden = do
      hSetEcho stdin False
      hPutStr stderr "A&A outgoing SIP password: "
      hFlush stderr
      Text.getLine

-- One-off: reads the old journal (JSON lines, e.g. journalctl -o cat) on stdin.
importJournal :: FilePath -> Text -> IO (Result ())
importJournal db ident = do
  lines' <- BS.lines <$> BS.getContents
  imported <- importHistory db ident (mapMaybe (decodeStrict . BS.dropWhile (/= '{')) lines')
  traverse Text.putStrLn imported

portalAction :: FilePath -> (Settings -> FilePath -> IO (Result ())) -> String -> IO ()
portalAction path action message = configure path Nothing selected >>= report message
  where
    selected (Right (settings, database, _)) = action settings database
    selected (Left _) = pure (Left (failure "user_database_required"))

check :: FilePath -> Maybe FilePath -> IO ()
check path local = configure path local inspect >>= report "Configuration and native audio checks passed; API access was not tested."
  where inspect = either checkConfiguration (\(_, database, accounts) -> checkAccounts database accounts)

start :: FilePath -> Maybe FilePath -> IO ()
start path local = configure path local open >>= report ""
  where open = either runApplication (\(settings, database, accounts) -> runAccounts settings database accounts)

configure :: FilePath -> Maybe FilePath -> (Either Settings (Settings, FilePath, Map Text Subscriber) -> IO (Result ())) -> IO (Result ())
configure path local action = loadInstallation path local >>= continue action

report :: String -> Result () -> IO ()
report "" = either rejected pure
report success = either rejected (const (putStrLn success))
