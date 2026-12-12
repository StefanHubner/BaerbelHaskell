module Main (main) where

import qualified ArchitectureSpec
import qualified EffectsSpec
import qualified NotesSpec
import qualified PortalSpec
import qualified RevolutSpec
import qualified MailSpec
import qualified MailContentSpec
import qualified MetricsSpec
import qualified MessagesSpec
import qualified EventsSpec
import qualified HTTPSpec
import qualified LoggingSpec
import qualified AuthSpec
import qualified ConfigPathsSpec
import qualified ContactsSpec
import qualified ToolsSpec
import qualified BoundarySpec
import qualified StoreSpec
import qualified CoreSpec
import qualified LiveSpec
import qualified TelephonySpec
import qualified TraceSpec
import Test.Hspec (hspec)
import TestDatabase (withCluster)

main :: IO ()
main = withCluster $ hspec $ sequence_
  [ ArchitectureSpec.spec
  , EffectsSpec.spec
  , NotesSpec.spec
  , PortalSpec.spec
  , RevolutSpec.spec
  , MetricsSpec.spec
  , MessagesSpec.spec
  , MailContentSpec.spec
  , MailSpec.spec
  , EventsSpec.spec
  , HTTPSpec.spec
  , LoggingSpec.spec
  , AuthSpec.spec
  , CoreSpec.spec
  , StoreSpec.spec
  , BoundarySpec.spec
  , ConfigPathsSpec.spec
  , ContactsSpec.spec
  , ToolsSpec.spec
  , LiveSpec.spec
  , TelephonySpec.spec
  , TraceSpec.spec
  ]
