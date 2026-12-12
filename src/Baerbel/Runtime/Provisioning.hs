module Baerbel.Runtime.Provisioning (preparePro) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.JSON (decodeUnique)
import Baerbel.Core.Portal (sipLogin)
import Baerbel.Core.Routing (normalizeDestination)
import Baerbel.Runtime.Error (ioResult)
import Baerbel.Runtime.Store.Database (Database)
import Baerbel.Runtime.Store.Provisioning (stagePro)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import qualified Data.ByteString as B
import Data.Text (Text)

preparePro :: Database -> Text -> Text -> FilePath -> IO (Result ())
preparePro db ident number file = runExceptT (except (normalizeDestination number) >>= stage)
  where
    stage did = ExceptT (ioResult "sip_credentials_unavailable" (B.readFile file))
      >>= except . decodeUnique "invalid_sip_credentials" >>= except . sipLogin
      >>= ExceptT . uncurry (stagePro db ident did)
