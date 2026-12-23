{-# LANGUAGE DeriveGeneric #-}

{- | An app in a container on a machine nobody can reach (a laptop behind its
router), and the tunnel kit beside it that makes it reachable from a WireGuard
hub: run __on that machine__, as the user who owns the containers. No root is
used: both are rootless quadlets of the user's systemd.

"SreBox.TunnelSidecar" does the two containers. This module adds what it takes
as given: the kit's private key, made here once and kept, and its @join.json@,
which holds no secret. The hub is another machine's, e.g.
"SreBox.PublicSites"' @tunnel@.

* The app is in podman's bridge network of the user, not in the default
  rootless network, which gives a container the addresses of the machine: an
  app that shows its own addresses would publish them. Nothing is published
  on the machine; the kit reaches the app inside their shared namespace.
* The kit forwards the ports of @join.json@ and no other.
* The key never leaves the machine. Its public half, which the hub must know,
  is on the kit's first log line (@journalctl --user -u NAME-tunnel@).
* @run down@ removes the two containers and @join.json@, and keeps the key:
  the hub goes on knowing this machine.

Stopping NAME stops both containers. Starting NAME-tunnel starts both;
starting NAME starts the app alone.
-}
module SreBox.TunnelledApp (
    TunnelledApp (..),
    problems,

    -- * Pure parts
    appContainer,
    kitOf,
    keyPath,
    joinPath,

    -- * Nodes
    Report (..),
    appOp,
) where

import Control.Exception (throwIO)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.FilePath (isAbsolute, (</>))
import System.Posix.Files (setFileMode)

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

import SreBox.TunnelKitJoin (JoinDoc (..), joinProblems, renderJoin)
import qualified SreBox.TunnelSidecar as Sidecar

-------------------------------------------------------------------------------
data Report
    = RunSystemd !Systemd.Report
    | RunSecrets !Secrets.Report
    deriving (Show)

-------------------------------------------------------------------------------

data TunnelledApp
    = TunnelledApp
    { app_name :: Text
    -- ^ the app's container and unit; the kit's are @NAME-tunnel@
    , app_image :: Text
    -- ^ best by digest: a tag that moves is not noticed
    , app_args :: [Text]
    , app_hardened :: Bool
    -- ^ 'Quadlet.hardened'
    , app_kit_image :: Text
    -- ^ an image of @rs\/salmon-tunnel-kit@, already on this machine or
    -- where podman can pull it
    , app_unit_dir :: FilePath
    -- ^ the user's quadlets: @~\/.config\/containers\/systemd@, spelled out
    , app_state_dir :: FilePath
    -- ^ the key and @join.json@; made for the user alone
    , app_join :: JoinDoc
    -- ^ the hub, this machine's address in the tunnel, the ports forwarded
    }
    deriving (Eq, Show, Generic)

instance FromJSON TunnelledApp where parseJSON = Aeson.genericParseJSON options
instance ToJSON TunnelledApp where toJSON = Aeson.genericToJSON options

options :: Aeson.Options
options = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop 4, Aeson.rejectUnknownFields = True}

-- | What is wrong with a declaration; empty when it can be applied.
problems :: TunnelledApp -> [Text]
problems a =
    mconcat
        [ ["\"" <> a.app_name <> "\" is not a lowercase name of letters, digits and dashes" | not (nameOk a.app_name)]
        , ["the " <> what <> "'s path must be absolute, without a colon or a space" | (what, p) <- [("unit directory" :: Text, a.app_unit_dir), ("state directory", a.app_state_dir)], not (pathOk p)]
        , joinProblems a.app_join
        , Quadlet.containerProblems (appContainer a)
        , Quadlet.containerProblems (Sidecar.kitContainer (appContainer a) (kitOf a))
        ]
  where
    nameOk n = not (Text.null n) && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') n && Text.head n /= '-'
    pathOk p = isAbsolute p && not (any (\c -> Char.isSpace c || c == ':') p)

keyPath, joinPath :: TunnelledApp -> FilePath
keyPath a = a.app_state_dir </> "tunnel.key"
joinPath a = a.app_state_dir </> "join.json"

-- | The app: nothing published, and no address of the machine's inside.
appContainer :: TunnelledApp -> Quadlet.Container
appContainer a =
    (if a.app_hardened then Quadlet.hardened else id) $
        (Quadlet.container (Podman.ContainerName a.app_name) a.app_image)
            { Quadlet.containerScope = Systemd.User
            , Quadlet.containerUnitDir = a.app_unit_dir
            , Quadlet.containerExec = a.app_args
            , Quadlet.containerNetwork = Just "bridge"
            , Quadlet.containerWantedBy = Just "default.target"
            }

kitOf :: TunnelledApp -> Sidecar.Sidecar
kitOf a = Sidecar.sidecar (appContainer a) a.app_kit_image (joinPath a) (keyPath a)

-------------------------------------------------------------------------------

-- | A declaration 'problems' objects to becomes one node that throws them.
appOp :: Reporter Report -> TunnelledApp -> Op
appOp r a = case problems a of
    [] ->
        op "tunnelled-app" (deps [containers]) $ \actions ->
            actions
                { help = "the app " <> a.app_name <> " and its tunnel to " <> a.app_join.join_endpoint
                , notes = ["run down keeps the tunnel's key at " <> Text.pack (keyPath a)]
                , ref = mkRef "tunnelled-app" a.app_name
                }
    ps ->
        op "tunnelled-app-refused" nodeps $ \actions ->
            actions
                { help = "refuses an invalid declaration of an app behind a tunnel"
                , notes = ps
                , ref = mkRef "tunnelled-app" a.app_name
                , up = throwIO (userError (Text.unpack (Text.intercalate "; " ps)))
                }
  where
    containers =
        Sidecar.tunnelSidecar (contramap RunSystemd r) ignoreTrack ignoreTrack (Track (const kitFiles)) (appContainer a) (kitOf a)

    kitFiles =
        op "tunnelled-app-kit-files" (deps [privateKey, joinFile]) $ \actions ->
            actions{ref = mkRef "tunnelled-app-kit-files" a.app_name}

    -- 32 random bytes in base64 are a WireGuard private key (its users clamp
    -- them), so wireguard-tools is not needed here
    privateKey =
        FS.ownedFile (FS.FileOwnership (keyPath a) Nothing Nothing 0o600)
            `inject` inPrivateDir (Secrets.sharedSecretFile (contramap RunSecrets r) ignoreTrack (Secrets.Secret Secrets.Base64 32 (keyPath a)))

    joinFile = inPrivateDir (FS.filecontents (FS.FileContents (joinPath a) (renderJoin a.app_join)))

    -- the directory each file's node stands on, private before the file is
    -- in it, and not empty on down
    inPrivateDir :: Op -> Op
    inPrivateDir = fmap (fmap private)
    private :: Extension -> Extension
    private ext
        | ext.ref == mkRef "directory" a.app_state_dir =
            ext
                { up = ext.up >> setFileMode a.app_state_dir 0o700
                , down = pure ()
                , notes = ext.notes <> ["mode 0700", "kept by run down"]
                }
        | otherwise = ext
