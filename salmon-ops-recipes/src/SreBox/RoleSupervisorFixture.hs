{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

{- | The smallest cabal-built role ("Salmon.Builtin.RoleSupervisor"): a seed
naming one PID 1 slot and how long its @sleep@ lasts, a directive with the
slot and argv, and a 'Track'' of one 'SalmonInit.service' node.

It is the role "Test.InitReattachVmSpec"'s @RoleBoot@ case boots under a
real @salmon-init@: the supervisor slot runs it with no argument, it reads
@\/etc\/salmon-init.json@, configures, converges once (asking PID 1 to spawn
the @sleep@), and serves @\/run\/salmon-role-supervisor-fixture\/serve.sock@;
the same binary with @ctl ...@ is the client the test types on the console.

The binary is @salmon-role-supervisor-fixture@ (@fixtures\/@), built static
by @salmon-guest-fixtures config build --static --target
salmon-role-supervisor-fixture@ (it is not one of
'SreBox.GuestFixtures.defaultTargets', so the default directive renders as
before).
-}
module SreBox.RoleSupervisorFixture (
    fixtureRole,
    Seed (..),
    Spec (..),
    configure,
    program,
    reportPrefix,
    renderReport,
    main',
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import Options.Generic (ParseRecord)

import Salmon.Builtin.Extension (Track')
import Salmon.Builtin.Nodes.SalmonInit (Client, Report, defaultService, service)
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Builtin.RoleSupervisor (Role, defaultRole, roleMain)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..))
import qualified Salmon.Reporter.UpDownText as UpDownText

-- | The role: every default ('defaultRole').
fixtureRole :: Role
fixtureRole = defaultRole "salmon-role-supervisor-fixture"

-- | @--slot NAME --seconds N@.
data Seed = Seed
    { slot :: Text
    , seconds :: Int
    }
    deriving (Show, Eq, Generic)

instance ParseRecord Seed

-- | The slot and what PID 1 runs in it.
data Spec = Spec
    { specSlot :: Text
    , specArgv :: [Text]
    }
    deriving (Show, Eq, Generic)

instance FromJSON Spec
instance ToJSON Spec

{- | A slot name PID 1 would refuse fails here, at 'Configure', so the loop
reports it as a bad seed rather than declaring a node that cannot start.
-}
configure :: Configure IO Seed Spec
configure = Configure $ \s -> do
    if P.validSlotName s.slot && s.seconds > 0
        then pure (Spec s.slot ["/bin/busybox", "sleep", Text.pack (show s.seconds)])
        else ioError (userError ("not a slot name PID 1 takes, or not a positive duration: " <> show s))

-- | One 'SalmonInit.service' node.
program :: Reporter Report -> Client -> Track' Spec
program r c = Track $ \spec -> service r c (defaultService (P.spawn spec.specSlot spec.specArgv))

-- | Every line the node's reporter prints starts with it.
reportPrefix :: Text
reportPrefix = "salmon-role-supervisor-fixture: node: "

-- | One line: the prefix, then the report's 'show' on one line.
renderReport :: Report -> Text
renderReport rep = reportPrefix <> Text.map (\ch -> if ch == '\n' || ch == '\r' then ' ' else ch) (Text.pack (show rep))

-- | The binary's @main@.
main' :: IO ()
main' =
    roleMain
        fixtureRole
        UpDownText.reportText
        configure
        (program (ReporterM (Text.putStrLn . renderReport)))
