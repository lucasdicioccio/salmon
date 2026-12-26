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

With @site@ the app is a folder of generated pages, e.g. what @kitchen-sink
produce@ writes: @image@ is the official nginx, salmon writes its
configuration ('renderSiteServer') and mounts the folder read-only. Another
folder is another value of that one field. The pages say they are private: not
to be indexed, kept by no cache, giving their address to no other site and
loading nothing from one. The visitor still has to be stopped somewhere: that is
the hub's part (its @sign_in@). A folder is mounted once, when the container
starts: rebuild a site into the same folder rather than moving another in its
place.

With @rebuild@ as well, a timer of the user's builds the site again when its
source has changed: "SreBox.SiteRebuild".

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
    siteConfigPath,
    renderSiteServer,
    siteProblems,
    rebuildOf,

    -- * Nodes
    Report (..),
    appOp,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as Aeson
import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.Directory (doesFileExist, doesPathExist)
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

import qualified SreBox.SiteRebuild as SiteRebuild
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
    , app_site :: Maybe FilePath
    -- ^ a folder of generated pages to serve: 'app_image' is then nginx, with
    -- no 'app_args', always 'Quadlet.hardened', on the first port of
    -- 'app_join'. 'Nothing' is written and renders nothing.
    , app_rebuild :: Maybe SiteRebuild.Rebuild
    -- ^ how 'app_site' is built, and when: a timer and its job, @NAME-rebuild@,
    -- up and down with the app. 'Nothing' is written and renders nothing;
    -- taking it out of a file stops no timer (@run down@ does, or
    -- @systemctl --user disable --now NAME-rebuild.timer@).
    }
    deriving (Eq, Show, Generic)

instance FromJSON TunnelledApp where parseJSON = Aeson.genericParseJSON options
instance ToJSON TunnelledApp where toJSON = Aeson.genericToJSON options

options :: Aeson.Options
options = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop 4, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | What is wrong with a declaration; empty when it can be applied.
problems :: TunnelledApp -> [Text]
problems a =
    mconcat
        [ ["\"" <> a.app_name <> "\" is not a lowercase name of letters, digits and dashes" | not (nameOk a.app_name)]
        , ["the " <> what <> "'s path must be absolute, without a colon or a space" | (what, p) <- [("unit directory" :: Text, a.app_unit_dir), ("state directory", a.app_state_dir)] <> [("site", p) | Just p <- [a.app_site]], not (pathOk p)]
        , ["a site is served by nginx with salmon's configuration: args must be empty" | Just _ <- [a.app_site], not (null a.app_args)]
        , ["a site needs a port in join" | Just _ <- [a.app_site], null a.app_join.join_ports]
        , ["a rebuild needs a site" | Just _ <- [a.app_rebuild], Nothing <- [a.app_site]]
        , mconcat [SiteRebuild.problems around rebuild | Just (around, rebuild) <- [rebuildOf a]]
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

-- | nginx's configuration, with 'app_site' only.
siteConfigPath :: TunnelledApp -> FilePath
siteConfigPath a = a.app_state_dir </> "site.conf"

-- | The rebuild, with both fields.
rebuildOf :: TunnelledApp -> Maybe (SiteRebuild.Around, SiteRebuild.Rebuild)
rebuildOf a = do
    site <- a.app_site
    rebuild <- a.app_rebuild
    pure (SiteRebuild.Around a.app_name a.app_state_dir site, rebuild)

siteConfigGuest, siteGuest :: FilePath
siteConfigGuest = "/etc/salmon/site.conf"
siteGuest = "/srv/site"

-- | The app: nothing published, and no address of the machine's inside.
appContainer :: TunnelledApp -> Quadlet.Container
appContainer a = case a.app_site of
    Nothing -> (if a.app_hardened then Quadlet.hardened else id) base
    -- the operator is the image's own user inside, so nginx needs no
    -- capability to read the operator's private files
    Just site ->
        Quadlet.hardened
            base
                { Quadlet.containerExec = ["nginx", "-c", Text.pack siteConfigGuest]
                , Quadlet.containerKeepId = Just (Quadlet.keepIdAs 101 101)
                , Quadlet.containerVolumes =
                    [ Podman.VolumeMount (siteConfigPath a) siteConfigGuest Podman.ReadOnly
                    , Podman.VolumeMount site siteGuest Podman.ReadOnly
                    ]
                , Quadlet.containerWatched = [siteConfigPath a]
                }
  where
    base =
        (Quadlet.container (Podman.ContainerName a.app_name) a.app_image)
            { Quadlet.containerScope = Systemd.User
            , Quadlet.containerUnitDir = a.app_unit_dir
            , Quadlet.containerExec = a.app_args
            , Quadlet.containerNetwork = Just "bridge"
            , Quadlet.containerWantedBy = Just "default.target"
            }

{- | nginx for one folder. It listens on loopback, where the kit is. A name that
starts with a dot and a kitchen-sink source are 404s, wherever they are. The
headers are on errors too. @X-Accel-Buffering@ is for the nginx on the hub: it
then passes a page on without a temporary file.
-}
renderSiteServer :: Int -> Text
renderSiteServer port =
    Text.unlines
        [ "# written by salmon (SreBox.TunnelledApp); edits are overwritten"
        , "daemon off;"
        , "worker_processes 1;"
        , "pid /tmp/nginx.pid;"
        , "error_log stderr error;"
        , ""
        , "events {"
        , "    worker_connections 1024;"
        , "}"
        , ""
        , "http {"
        , "    include /etc/nginx/mime.types;"
        , "    default_type application/octet-stream;"
        , "    charset utf-8;"
        , "    access_log off;"
        , "    log_not_found off;"
        , "    server_tokens off;"
        , "    client_body_temp_path /tmp/body;"
        , "    proxy_temp_path /tmp/proxy;"
        , "    fastcgi_temp_path /tmp/fastcgi;"
        , "    uwsgi_temp_path /tmp/uwsgi;"
        , "    scgi_temp_path /tmp/scgi;"
        , ""
        , "    server {"
        , "        listen 127.0.0.1:" <> Text.pack (show port) <> ";"
        , "        root " <> Text.pack siteGuest <> ";"
        , "        index index.html;"
        , "        absolute_redirect off;"
        , ""
        , "        add_header X-Robots-Tag \"noindex, nofollow, noarchive\" always;"
        , "        add_header Referrer-Policy no-referrer always;"
        , "        add_header Cache-Control \"private, no-store\" always;"
        , "        add_header X-Content-Type-Options nosniff always;"
        , "        add_header Content-Security-Policy \"default-src 'self' 'unsafe-inline' 'unsafe-eval' data: blob:; base-uri 'self'; form-action 'self'; frame-ancestors 'self'\" always;"
        , "        add_header X-Accel-Buffering no always;"
        , ""
        , "        location ~ (/\\.|\\.cmark$|/kitchen-sink\\.json$) {"
        , "            return 404;"
        , "        }"
        , "    }"
        , "}"
        ]

-- | What makes a folder not a generated site: looked at by each @up@.
siteProblems :: FilePath -> IO [Text]
siteProblems dir = do
    hasIndex <- doesFileExist (dir </> "index.html")
    sources <- mapM (\n -> (,) n <$> doesPathExist (dir </> n)) [".git", "kitchen-sink.json"]
    pure $
        [Text.pack dir <> " has no index.html: is the site built?" | not hasIndex]
            <> [Text.pack dir <> " has " <> Text.pack n <> ": it is a source folder, not a generated site" | (n, True) <- sources]

kitOf :: TunnelledApp -> Sidecar.Sidecar
kitOf a = Sidecar.sidecar (appContainer a) a.app_kit_image (joinPath a) (keyPath a)

-------------------------------------------------------------------------------

-- | A declaration 'problems' objects to becomes one node that throws them.
appOp :: Reporter Report -> TunnelledApp -> Op
appOp r a = case problems a of
    [] ->
        op "tunnelled-app" (deps (containers : rebuilds)) $ \actions ->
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
        Sidecar.tunnelSidecar (contramap RunSystemd r) ignoreTrack (maybe ignoreTrack (Track . const . siteFiles) a.app_site) (Track (const kitFiles)) (appContainer a) (kitOf a)

    rebuilds =
        [ SiteRebuild.rebuildOp (\path text -> inPrivateDir (FS.filecontents (FS.FileContents path text))) (contramap RunSystemd r) around rebuild
        | Just (around, rebuild) <- [rebuildOf a]
        ]

    kitFiles =
        op "tunnelled-app-kit-files" (deps [privateKey, joinFile]) $ \actions ->
            actions{ref = mkRef "tunnelled-app-kit-files" a.app_name}

    siteFiles dir =
        op "tunnelled-app-site" (deps [siteConfig]) $ \actions ->
            actions
                { help = "a generated site's folder"
                , notes = ["served read-only: " <> Text.pack dir]
                , ref = mkRef "tunnelled-app-site" a.app_name
                , up = do
                    ps <- siteProblems dir
                    unless (null ps) (throwIO (userError (Text.unpack (Text.intercalate "; " ps))))
                }

    siteConfig =
        inPrivateDir (FS.filecontents (FS.FileContents (siteConfigPath a) (renderSiteServer sitePort)))
    sitePort = case a.app_join.join_ports of
        ((_, local) : _) -> local
        [] -> 8080 -- 'problems' refuses it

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
