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
validatePaths globalPath userPath settings = runExceptT $ do
  home <- lift getHomeDirectory
  (prepared, checks) <- except (preparePaths globalPath userPath home settings)
  ExceptT (attempt "configuration_path_unavailable" (runExceptT (mapM_ inspect checks)))
  pure prepared
  where inspect check = except check >>= ExceptT . inspectPath

inspectPath :: PathCheck -> IO (Result ())
inspectPath check = do
  exists <- doesFileExist (checkFile check)
  target <- canonicalizePath (checkFile check)
  others <- traverse canonicalizePath (checkDistinct check)
  pure (pathResult check exists target others)
