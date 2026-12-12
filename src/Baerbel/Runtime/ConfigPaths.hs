module Baerbel.Runtime.ConfigPaths (validatePaths) where

import Baerbel.Core.Config ( Settings )
import Baerbel.Core.ConfigPaths ( PathCheck(checkDistinct, checkFile), preparePaths, pathResult )
import Baerbel.Runtime.Effects (attempt)
import Baerbel.Runtime.Error (Result)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import System.Directory
    ( canonicalizePath, doesFileExist, getHomeDirectory )

validatePaths :: FilePath -> FilePath -> Settings -> IO (Result Settings)
validatePaths globalPath userPath settings = runExceptT (lift getHomeDirectory >>= except . prepare >>= verify)
  where
    prepare home = preparePaths globalPath userPath home settings
    verify (prepared, checks) = prepared <$ ExceptT (attempt "configuration_path_unavailable" validate)
      where validate = runExceptT (mapM_ inspect checks)
    inspect check = except check >>= ExceptT . inspectPath

inspectPath :: PathCheck -> IO (Result ())
inspectPath check = pathResult check <$> doesFileExist path <*> canonicalizePath path <*> others
  where
    path = checkFile check
    others = traverse canonicalizePath (checkDistinct check)
