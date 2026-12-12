{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The self-hosted tunnel's join kit as a podman sidecar of a service
(@specs/self-hosted-tunnel.md@, 7.3 and 7.4; F9).

The service is a 'Quadlet.Container', declared as it would be without the
tunnel and left unchanged. The kit (@rs/salmon-tunnel-kit@, any image whose
entrypoint is that binary) is a second quadlet in the service's network
namespace ('Quadlet.containerNetworkOf'), so it reaches the service on
@127.0.0.1@ and nothing is published on the host. Its two files are
pre-provisioned on the host and bound read-only: @join.json@ and the
WireGuard private key, which F6's @kit-issue@ writes and which the caller's
'Track'' may deliver ("Salmon.Builtin.Nodes.SecretDelivery") or find already
there.

Both files are /watched/ ('Quadlet.containerWatched'): a rotated key or a new
@join.json@ is a changed quadlet, so a restart of the kit at the next pass.
That is load-bearing for the key, not a convenience: a file bind mount holds
the inode it was started with, and a rotation that puts a new file in place
leaves the running kit reading the old key. The watch is the quadlet's keyed
one (an HMAC under the quadlet directory's own key), so neither the key nor a
plain digest of it is in the quadlet, the unit, the label or any note. The
key's bytes are read by @up@ and @check@ only (rendering the quadlet), never
when the graph is built; its path is in @help@, @notes@ and the kit's argv,
its contents are not.

The kit needs no capability and writes nothing: 'sidecarHardened', 'True'
in 'sidecar', drops every capability, mounts its root read-only and sets
no-new-privileges ('Quadlet.hardened'), the shape of the kit's compose
example. It became the default after it shipped opt-in, so a kit declared
before renders a new quadlet and restarts once at its next @up@. Under
rootless podman the operator is the container's root and owns the key, so no
capability is needed to read it. 'False' is the opt-out, for system scope or
rootful podman, where a key file not owned by the container's user may need
a capability (or @User=@) to be read; it renders the kit as it was before
hardening (podman's default capabilities).

What is not done here: nothing waits for the tunnel's handshake.
-}
module SreBox.TunnelSidecar (
    Sidecar (..),
    sidecar,
    kitContainer,
    kitJoinGuestPath,
    kitKeyGuestPath,
    sidecarProblems,
    InvalidSidecar (..),
    tunnelSidecar,
    withService,
) where

import Control.Exception (Exception, throwIO)
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath (isAbsolute)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter)

-- | The kit beside one service. 'sidecar' is the starting point.
data Sidecar
    = Sidecar
    { sidecarName :: Podman.ContainerName
    -- ^ the kit's container, file and unit
    , sidecarImage :: Text
    -- ^ the kit's image, full reference; its entrypoint is the kit
    , sidecarJoinFile :: FilePath
    -- ^ @join.json@ on the host, absolute
    , sidecarKeyFile :: FilePath
    -- ^ the kit's WireGuard private key on the host, absolute; readable by
    -- whoever the container's root is (the operator, rootless)
    , sidecarAuthFile :: Maybe Podman.AuthFile
    -- ^ credentials for pulling the kit's image, if it needs any
    , sidecarHardened :: Bool
    -- ^ every capability dropped, the root read-only, no new privileges
    -- ('Quadlet.hardened'); 'True' in 'sidecar'. 'False' is the opt-out,
    -- for system scope or rootful podman where a key file not owned by the
    -- container's user may need a capability or @User=@: it renders the
    -- kit's quadlet with podman's default capabilities. Changing it is one
    -- restart of a kit already running.
    }
    deriving (Eq, Show)

-- | The kit for this service, named @SERVICE-tunnel@, hardened.
sidecar :: Quadlet.Container -> Text -> FilePath -> FilePath -> Sidecar
sidecar service image joinFile keyFile =
    Sidecar
        { sidecarName = Podman.ContainerName (Podman.getContainerName service.containerName <> "-tunnel")
        , sidecarImage = image
        , sidecarJoinFile = joinFile
        , sidecarKeyFile = keyFile
        , sidecarAuthFile = Nothing
        , sidecarHardened = True
        }

-- | Where the kit reads @join.json@, as in the kit's compose example.
kitJoinGuestPath :: FilePath
kitJoinGuestPath = "/run/tunnel/join.json"

-- | Where the kit reads its key.
kitKeyGuestPath :: FilePath
kitKeyGuestPath = "/run/secrets/tunnel.key"

{- | The kit's quadlet: in the service's scope, directory and network
namespace, started at boot when the service is, the two files bound
read-only and watched, and 'Quadlet.hardened' if 'sidecarHardened'. The
argv carries the guest paths only.
-}
kitContainer :: Quadlet.Container -> Sidecar -> Quadlet.Container
kitContainer service s =
    (if s.sidecarHardened then Quadlet.hardened else id) $
    (Quadlet.container s.sidecarName s.sidecarImage)
        { Quadlet.containerScope = service.containerScope
        , Quadlet.containerUnitDir = service.containerUnitDir
        , Quadlet.containerExec = ["--config", Text.pack kitJoinGuestPath, "--key-file", Text.pack kitKeyGuestPath]
        , Quadlet.containerDescription = "tunnel kit for " <> Podman.getContainerName service.containerName <> " (salmon)"
        , Quadlet.containerVolumes =
            [ Podman.VolumeMount s.sidecarJoinFile kitJoinGuestPath Podman.ReadOnly
            , Podman.VolumeMount s.sidecarKeyFile kitKeyGuestPath Podman.ReadOnly
            ]
        , Quadlet.containerNetworkOf = Just service.containerName
        , Quadlet.containerAuthFile = s.sidecarAuthFile
        , Quadlet.containerWantedBy = service.containerWantedBy
        , Quadlet.containerWatched = [s.sidecarJoinFile, s.sidecarKeyFile]
        }

{- | Why this kit cannot be declared beside this service, if it cannot; the
kit's own quadlet adds 'Quadlet.containerProblems' at its @up@.
-}
sidecarProblems :: Quadlet.Container -> Sidecar -> [Text]
sidecarProblems service s =
    mconcat
        [ ["the kit's " <> what <> " is not an absolute path: " <> Text.pack p | (what, p) <- files, not (isAbsolute p)]
        , ["the kit's " <> what <> " has a colon, which ends a volume's host path: " <> Text.pack p | (what, p) <- files, ':' `elem` p]
        , ["the kit's join file and key are the same file" | s.sidecarJoinFile == s.sidecarKeyFile]
        , ["the service is a job: a kit fronts a long-running service" | service.containerLifetime /= Quadlet.LongRunning]
        ]
  where
    files = [("join file" :: Text, s.sidecarJoinFile), ("key file", s.sidecarKeyFile)]

{- | The service and its kit: the service's 'Quadlet.quadletContainer', and
the kit's standing on it (in the kit's 'Track'', so the service's unit exists
before the kit's file names it, and a failed service leaves the kit
@Blocked@). The node returned is the kit's.

The first 'Track'' is the service's, as 'Quadlet.quadletContainer' takes
it. The second is the kit's: whatever puts @join.json@ and the key on the
host. A declaration 'sidecarProblems' refuses is thrown at the kit's file's
@up@, with the problems in the failure text.
-}
tunnelSidecar ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' Quadlet.Container ->
    Track' Quadlet.Container ->
    Quadlet.Container ->
    Sidecar ->
    Op
tunnelSidecar r systemctl serviceTrack kitTrack service s =
    Quadlet.quadletContainer r systemctl (withService serviceOp kitTrack') (kitContainer service s)
  where
    serviceOp = Quadlet.quadletContainer r systemctl serviceTrack service
    kitTrack' = case sidecarProblems service s of
        [] -> kitTrack
        problems -> Track $ \k -> refused k problems `besides` run kitTrack k

    -- a node of its own, keyed on the kit, whose up always throws: the
    -- kit's file stands on it, so it stays Blocked
    refused :: Quadlet.Container -> [Text] -> Op
    refused k problems =
        op "tunnel-sidecar-refused" nodeps $ \actions ->
            actions
                { help = "refuses the tunnel kit " <> kitName
                , notes = problems
                , ref = mkRef "tunnel-sidecar-refused" kitName
                , up = throwIO (InvalidSidecar kitName problems)
                }
      where
        kitName = Podman.getContainerName k.containerName

data InvalidSidecar = InvalidSidecar !Text ![Text]
    deriving (Show)

instance Exception InvalidSidecar

-- | A 'Track'' whose graph is the given one's and this node besides.
withService :: Op -> Track' a -> Track' a
withService node t = Track $ \a -> node `besides` run t a

besides :: Op -> Op -> Op
besides a b = OpGraph (deps [a, b]) Actionless
