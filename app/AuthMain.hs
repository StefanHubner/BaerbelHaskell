module Main (main) where

import Baerbel.Runtime.CLI (runProgram, rejected)
import Baerbel.Runtime.Authorize
import Baerbel.Core.Config (Global, User(..), Settings, resolveSettings, rule)
import Baerbel.Runtime.Error (Result, ioResult)
import Baerbel.Runtime.Port.HTTP (newClient, rawSend)
import Baerbel.Runtime.Config (readGlobal)
import Control.Monad (void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Time (getCurrentTime)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (stderr)
import System.Process (CreateProcess(..), StdStream(NoStream), createProcess, proc)

main :: IO ()
main = runProgram (getArgs >>= run)

run :: [String] -> IO ()
run (globalPath:arguments) = runExceptT configured >>= either rejected pure
  where
    settings = ExceptT (readGlobal globalPath) >>= except . authorizationSettings
    configured = settings >>= ExceptT . configure arguments

run _ = Text.hPutStrLn stderr "Usage: phone-assistant-gmail-auth GLOBAL_CONFIG --client-secrets FILE [--token-file FILE] [--calendar] [--contacts] [--no-gmail] [--no-browser] [--port PORT] [--timeout SECONDS]" >> exitFailure

authorizationSettings :: Global -> Result (AuthorizationRules, ScopeGroups)
authorizationSettings global = (,) <$> rule settings "oauth" "authorization" <*> scopes
  where
    scopes = Map.fromList <$> traverse readGroup ["gmail", "calendar", "contacts"]
    readGroup name = (,) name <$> rule settings "oauth" name
    settings :: Settings
    settings = resolveSettings global (User Map.empty)

configure :: [String] -> (AuthorizationRules, ScopeGroups) -> IO (Result ())
configure arguments (rules, groups) = runExceptT (except parsed >>= begin)
  where
    parsed = parseOptions rules arguments
    begin options = ((,) <$> client <*> effects) >>= ExceptT . uncurry (authorize rules groups options)
      where client = ExceptT (readClient rules (authClientFile options))
    effects = browser . rawSend <$> lift newClient
    browser sender = AuthorizationEffects sender Text.putStrLn openBrowser getCurrentTime

openBrowser :: Text -> IO ()
openBrowser url = void (ioResult "authorization_browser_unavailable" (createProcess command))
  where
    command :: CreateProcess
    command = (proc "xdg-open" [Text.unpack url]) {std_in = NoStream, std_out = NoStream, std_err = NoStream}
