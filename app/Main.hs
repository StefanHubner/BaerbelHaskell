module Main (main) where

import Baerbel.Core.Accounts (Subscriber)
import Baerbel.Core.Config (Settings)
import Baerbel.Core.Error (Result)
import Baerbel.Runtime.Accounts (issuePin, connectGoogle, loadInstallation)
import Baerbel.Runtime.Application (checkAccounts, runAccounts)
import Baerbel.Runtime.CLI (runProgram, rejected)
import Baerbel.Runtime.Config (mergeConfig, portalPort)
import Baerbel.Runtime.Portal (runPortal)
import Baerbel.Runtime.Provisioning (preparePro)
import Baerbel.Runtime.Store.Provisioning (activatePro)
import Baerbel.Runtime.Store.Accounts (enableEnterprise, saveOutboundSip)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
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
run ["--check", path] = check path
run ["--issue-pin", path, ident] = issuePin path (pack ident) >>= report "PIN saved and SMS accepted."
run ["--connect-google", path, ident, service, token] =
  connectGoogle path (pack ident) (pack service) token >>= report "Google connection saved."
run ["--portal", path, frontend] = databaseAction path (\settings db -> runPortal settings db frontend) ""
run ["--stage-pro", path, ident, did, file] = databaseAction path stage "Pro line staged. Apply and check the Asterisk configuration."
  where stage _ db = preparePro db (pack ident) (pack did) file
run ["--activate-pro", path, ident] = databaseAction path (\_ db -> activatePro db (pack ident)) "Pro account activated."
run ["--enable-enterprise", path, ident] = databaseAction path (\_ db -> enableEnterprise db (pack ident)) "Enterprise account enabled."
run ["--set-outbound-sip", path, ident] = databaseAction path (\_ db -> configureOutboundSip db (pack ident)) "Outgoing SIP password saved."
run ["--merge-config", release, installed, target] = mergeConfig release installed target >>= report ""
run ["--portal-port", path] = portalPort path >>= either rejected print
run [path] = start path
run _ = putStrLn "Usage: phone-assistant-server [--check] CONFIG | --portal CONFIG FRONTEND | --stage-pro CONFIG REGISTRATION DID SIP_FILE | --activate-pro CONFIG REGISTRATION | --enable-enterprise CONFIG ACCOUNT | --set-outbound-sip CONFIG ACCOUNT | --issue-pin CONFIG ACCOUNT | --connect-google CONFIG ACCOUNT SERVICE TOKEN_FILE | --merge-config RELEASE INSTALLED TARGET | --portal-port CONFIG" >> exitFailure

configureOutboundSip :: Database -> Text -> IO (Result ())
configureOutboundSip database ident = prompt >>= saveOutboundSip store
  where
    store = AccountStore database ident
    prompt = bracket (hGetEcho stdin) (hSetEcho stdin) (const hidden) <* hPutStrLn stderr ""
    hidden = hSetEcho stdin False *> hPutStr stderr "A&A outgoing SIP password: " *> hFlush stderr *> Text.getLine

databaseAction :: FilePath -> (Settings -> Database -> IO (Result ())) -> String -> IO ()
databaseAction path action message = configure path (\(settings, database, _) -> action settings database) >>= report message

check :: FilePath -> IO ()
check path = configure path (\(settings, database, accounts) -> checkAccounts settings database accounts)
  >>= report "Configuration and native audio checks passed; API access was not tested."

start :: FilePath -> IO ()
start path = configure path (\(settings, database, accounts) -> runAccounts settings database accounts) >>= report ""

configure :: FilePath -> ((Settings, Database, Map Text Subscriber) -> IO (Result ())) -> IO (Result ())
configure = loadInstallation

report :: String -> Result () -> IO ()
report "" = either rejected pure
report success = either rejected (const (putStrLn success))
