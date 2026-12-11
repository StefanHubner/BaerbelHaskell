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
run (globalPath:arguments) = do
  result <- runExceptT $ do
    global <- ExceptT (readGlobal globalPath)
    settings <- except (authorizationSettings global)
    ExceptT (configure arguments settings)
  either rejected pure result
run _ = Text.hPutStrLn stderr "Usage: phone-assistant-gmail-auth GLOBAL_CONFIG --client-secrets FILE [--token-file FILE] [--calendar] [--contacts] [--no-gmail] [--no-browser] [--port PORT] [--timeout SECONDS]" >> exitFailure

authorizationSettings :: Global -> Result (AuthorizationRules, ScopeGroups)
authorizationSettings global = do
  rules <- rule settings "oauth" "authorization"
  gmail <- rule settings "oauth" "gmail"
  calendar <- rule settings "oauth" "calendar"
  contacts <- rule settings "oauth" "contacts"
  pure (rules, Map.fromList [("gmail", gmail), ("calendar", calendar), ("contacts", contacts)])
  where
    settings :: Settings
    settings = resolveSettings global (User Map.empty)

configure :: [String] -> (AuthorizationRules, ScopeGroups) -> IO (Result ())
configure arguments (rules, groups) = runExceptT $ do
  options <- except (parseOptions rules arguments)
  client <- ExceptT (readClient rules (authClientFile options))
  sender <- rawSend <$> lift newClient
  let effects = AuthorizationEffects sender Text.putStrLn openBrowser getCurrentTime
  ExceptT (authorize rules groups options client effects)

openBrowser :: Text -> IO ()
openBrowser url = void (ioResult "authorization_browser_unavailable" (createProcess command))
  where
    command :: CreateProcess
    command = (proc "xdg-open" [Text.unpack url]) {std_in = NoStream, std_out = NoStream, std_err = NoStream}
