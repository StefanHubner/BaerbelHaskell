module Baerbel.Runtime.ConfigPaths (validatePaths) where

import Baerbel.Core.Config ( Settings )
import Baerbel.Core.ConfigPaths ( PathCheck(checkDistinct, checkFile), preparePaths, pathResult )
import Baerbel.Runtime.Error ( Result, ioResult )
import System.Directory
    ( canonicalizePath, doesFileExist, getHomeDirectory )
import qualified Baerbel.Runtime.Effects as Effects ( continue )

validatePaths :: FilePath -> FilePath -> Settings -> IO (Result Settings)
validatePaths globalPath userPath settings = do
  home <- getHomeDirectory
  Effects.continue inspect (preparePaths globalPath userPath home settings)
  where
    inspect (prepared, checks) = do
      result <- ioResult "configuration_path_unavailable" (traverse (Effects.continue inspectPath) checks)
      pure (prepared <$ (result >>= sequence_))

inspectPath :: PathCheck -> IO (Result ())
inspectPath check = do
  exists <- doesFileExist (checkFile check)
  target <- canonicalizePath (checkFile check)
  others <- traverse canonicalizePath (checkDistinct check)
  pure (pathResult check exists target others)
