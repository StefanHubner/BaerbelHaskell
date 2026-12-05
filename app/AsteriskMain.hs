module Main (main) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Runtime.Asterisk (InstallStatus(..), install, preview, restore)
import Baerbel.Runtime.CLI (rejected, runProgram)
import System.Environment (getArgs)

main :: IO ()
main = runProgram (getArgs >>= run >>= either rejected pure)

run :: [String] -> IO (Result ())
run ["prepare", config, database, templates, destination] = preview config database templates destination
run ["install", config, database, templates, backup] = install config database templates backup >>= either (pure . Left) report
run ["restore", root, backup] = restore root backup
run _ = pure (Left (failure "usage: asteriskconfig prepare CONFIG DATABASE TEMPLATES DIRECTORY | install CONFIG DATABASE TEMPLATES BACKUP | restore ROOT BACKUP"))

report :: InstallStatus -> IO (Result ())
report Current = putStrLn "Asterisk configuration already current." >> pure (Right ())
report Updated = putStrLn "Asterisk configuration updated." >> pure (Right ())
