{-# LANGUAGE DeriveGeneric #-}

{- | The guest half of "Test.InterruptedUpVmSpec" (Layer 3, projectz feature
@bc0341d3@): a small pass whose middle is slow on purpose, so a test can
@kill -9@ something while @run up@ is part-way through it and then ask
whether the next pass converges.

The graph, bottom to top:

> shared-directory STATE
>   <- file-contents STATE/service.sh
>        <- systemd-service NAME.service    (unit file in UNITDIR)
>             <- wait-until NAME            (STATE/ready exists, up to DEADLINE s)
>                  <- file-contents STATE/converged    (also on shared-directory STATE)

The service is a shell script that appends one line to @STATE\/starts@ each
time it starts, removes @STATE\/ready@, sleeps 'specStartSeconds', creates
@STATE\/ready@ and then sleeps forever. So the pass spends most of its time
in the @wait-until@ node, after the service node has returned and before the
marker is written: that is the window a test interrupts. @STATE\/starts@
counts the service's starts, so a test can tell "converged without
restarting the service" from "converged by restarting it".

Nothing here is secret, and nothing is read at graph build: the script and
the marker are 'Text' literals, shown in @notes@ by their content hash.
@down@ disables and stops the unit and removes its file, the script and the
marker; the state directory is a 'FS.sharedDir' (what the service wrote in it,
@starts@ and @ready@, is not declared), so it is left.
-}
module SreBox.InterruptedUp (
    Spec (..),
    defaultSpec,
    unitName,
    scriptPath,
    readyPath,
    startsPath,
    markerPath,
    renderScript,
    markerContents,
    serviceConfig,
    interruptedUp,
) where

import qualified Data.Aeson as Aeson
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.FilePath ((</>))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter)

-- | What the guest pass is told, as JSON on the guest.
data Spec = Spec
    { specName :: Text
    -- ^ the unit is @NAME.service@ and the readiness key is @NAME@
    , specStateDir :: FilePath
    -- ^ the script, the ready file, the starts log and the marker
    , specUnitDir :: FilePath
    -- ^ where the unit file goes (@\/etc\/systemd\/system@ on a guest)
    , specStartSeconds :: Int
    -- ^ how long the service takes to become ready after each start
    , specDeadlineSeconds :: Int
    -- ^ how long the pass waits for it before it fails
    }
    deriving (Eq, Show, Generic)

instance Aeson.ToJSON Spec
instance Aeson.FromJSON Spec

-- | A spec for @NAME@ with its state under @\/run\/NAME@ and its unit in @\/etc\/systemd\/system@.
defaultSpec :: Text -> Int -> Int -> Spec
defaultSpec name start deadline =
    Spec
        { specName = name
        , specStateDir = "/run" </> Text.unpack name
        , specUnitDir = "/etc/systemd/system"
        , specStartSeconds = start
        , specDeadlineSeconds = deadline
        }

unitName :: Spec -> Text
unitName s = s.specName <> ".service"

scriptPath, readyPath, startsPath, markerPath :: Spec -> FilePath
scriptPath s = s.specStateDir </> "service.sh"
readyPath s = s.specStateDir </> "ready"
startsPath s = s.specStateDir </> "starts"
markerPath s = s.specStateDir </> "converged"

{- | The service: one line in @starts@ per start, then ready after
'specStartSeconds'. Run by @\/bin\/sh@, so it needs no mode bit.
-}
renderScript :: Spec -> Text
renderScript s =
    Text.unlines
        [ "#!/bin/sh"
        , "# the slow service of salmon's interrupted-up test"
        , "echo start >> " <> Text.pack (startsPath s)
        , "rm -f " <> Text.pack (readyPath s)
        , "sleep " <> Text.pack (show s.specStartSeconds)
        , "touch " <> Text.pack (readyPath s)
        , "exec sleep infinity"
        ]

-- | What the last node writes: present only once a pass got past the wait.
markerContents :: Spec -> Text
markerContents s = "converged " <> s.specName <> "\n"

serviceConfig :: Spec -> Systemd.Config
serviceConfig s =
    Systemd.Config
        { Systemd.config_scope = Systemd.System
        , Systemd.config_unit_dir = s.specUnitDir
        , Systemd.config_target = unitName s
        , Systemd.config_unit = Systemd.Unit ("salmon interrupted-up test service " <> s.specName) "local-fs.target"
        , Systemd.config_service =
            Systemd.Service
                { Systemd.service_type = Systemd.Simple
                , Systemd.service_user = "root"
                , Systemd.service_group = "root"
                , Systemd.service_umask = "0022"
                , Systemd.service_execStart = Systemd.Start "/bin/sh" [Text.pack (scriptPath s)]
                , Systemd.service_restart = Systemd.OnFailure
                , Systemd.service_killmode = Systemd.Process
                , Systemd.service_working_dir = s.specStateDir
                , Systemd.service_hardening = Systemd.noHardening
                }
        , Systemd.config_install = Systemd.Install "multi-user.target"
        }

-- | The whole pass; see the module header. @systemctl@ is the guest's own.
interruptedUp :: Reporter Systemd.Report -> Spec -> Op
interruptedUp r s = marker `inject` ready
  where
    script = FS.filecontentsInSharedDir (FS.FileContents (scriptPath s) (renderScript s))
    service = Systemd.systemdService r ignoreTrack (Track (const script)) (serviceConfig s)
    ready =
        Readiness.waitUntil
            ( Readiness.untilIO
                s.specName
                (Text.pack (readyPath s) <> " exists")
                (doesFileExist (readyPath s))
                s.specDeadlineSeconds
            )
            `inject` service
    marker = FS.filecontentsInSharedDir (FS.FileContents (markerPath s) (markerContents s))
