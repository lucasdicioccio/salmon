{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | One self-hosted buckette notifier
(<https://github.com/buckette-co/buckette-notifier>): the service that
receives buckette webhooks and hands them back by long-poll, or forwards them
to a chat, with a Postgres database of its own.

'bucketteNotifier' is, in order: the image ('imageBuildNode'), the
environment file ('environmentFile'), the caller's database nodes
('localDatabase' for a cluster on this machine), @notifier migrate@ as a job
of its own, the service as a quadlet, and a wait for its @\/health@.

= How the program is delivered

Upstream publishes neither a binary nor an image (0.1.0.0, December 2026).
'BuildFrom' builds an image on the machine from one commit, with a
Containerfile this module renders ('containerfile'): the commit's full sha is
checked after the fetch, both base images are named by digest, and upstream's
@cabal.project.freeze@ pins the Haskell packages. What is not pinned is the
Debian packages of the two stages. The build takes a compiler image of a few
GB and tens of minutes on a small machine, once: the tag is made of the commit
and of the Containerfile ('imageReference'), and an image of that tag is not
built again. 'Prebuilt' names an image built elsewhere (by the same
Containerfile, say), by digest.

The image holds @psql@ because the program runs it, at every start and to
migrate.

= Secrets

Three files, pre-provisioned on the machine, read when @up@ or @check@ runs
and never at graph build: the role's password, the admin secret and the
master key. This module makes none of them. 'environmentFile' puts them in
one @0600@ file the containers read; the quadlets watch it by a keyed digest.

* __@DATABASE_URL@ carries no password.__ The program passes it whole to
  @psql@ as an argument, at every start, so a password in it would be in the
  process list of the host. The password goes in @PGPASSWORD@, which libpq
  reads in the program and in the @psql@ it starts alike.
* __The admin secret is optional only for a notifier published on loopback__
  ('reachableFromElsewhere'), and required otherwise. Without one, upstream
  lets anybody who can reach the port create channels. For a system service
  loopback is not a complete answer: see /Exposure/. An empty file is
  refused, never read as "no secret".
* __A master key is never made and never replaced.__ A missing file fails;
  so does one whose key is not the one in the environment file already there,
  since a changed key makes every signed channel refuse its deliveries.

= Exposure

The port is published on 'notifier_publish_address', loopback unless stated.
The program speaks plain HTTP: put a TLS edge in front of it rather than
publishing it wider.

A notifier with no admin secret is one published on @127.x.x.x@. Every
process of the machine, whoever runs it, and every container on
'notifier_network' can then create channels. An edge in front of it counts as
such a process: one that forwards the admin routes opens them to its own
clients, which this module cannot see.

__Known exposure of a system service without an admin secret.__ The program
listens on every address of its container (it has no option for that), and a
rootful container's address is on a bridge of the machine. Podman's
forwarding rules do not drop what a neighbour routes to that address, so
another machine able to route to it may reach the notifier, unpublished port
and all, and create channels. On a macvlan or ipvlan 'notifier_network' the
address is on the machine's own network, with nothing to route. The same
holds for root's own user manager, whose containers are rootful. This was
read from podman's rules, not tried from another machine. Declare the secret
where the neighbours are not trusted; a rootless container has no such
address.

= Down

@down@ stops the service and removes the quadlets, the environment file and
the migration's stamp. The database, its role, the image and the secrets'
files stay.
-}
module SreBox.BucketteNotifier (
    -- * Declaring a notifier
    Notifier (..),
    notifierDefaults,
    ImageSource (..),
    SourcePin (..),
    pinnedSource,
    notifierProblems,
    reachableFromElsewhere,

    -- * What is rendered
    containerfile,
    imageReference,
    databaseUrl,
    environmentPath,
    stampPath,
    serviceContainer,
    migrateContainer,
    healthUrl,

    -- * The environment file's contents
    Secrets (..),
    renderEnvironment,
    secretLine,
    masterKeyIn,
    masterKeyProblem,

    -- * The nodes
    Report (..),
    Provided (..),
    bucketteNotifier,
    localDatabase,
    imageBuildNode,
    environmentFile,
    NotifierRefused (..),
) where

import Control.Exception (Exception (..), throwIO)
import Control.Monad (when)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64.URL as Base64
import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit, isHexDigit, isSpace)
import Data.Maybe (isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Types.Status (statusCode)
import System.Directory (doesFileExist)
import System.FilePath (isAbsolute, (</>))
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Invoker)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import Salmon.Builtin.Nodes.Readiness (untilIO, waitUntil)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..), run)
import Salmon.Reporter

import SreBox.AppInstance (publicConnstring)

-------------------------------------------------------------------------------
-- Declaring a notifier

-- | One notifier on one machine. 'notifierDefaults' is the starting point.
data Notifier
    = Notifier
    { notifier_name :: Text
    -- ^ names the container, the unit (@NAME.service@), the migration's job
    -- (@NAME-migrate.service@) and every node
    , notifier_image :: ImageSource
    , notifier_publish_address :: Text
    -- ^ the IPv4 address of the machine the port is published on
    , notifier_port :: Int
    -- ^ the port on that address
    , notifier_network :: Maybe Text
    -- ^ a podman network to join, by name; absent, podman's default.
    -- @host@ and other containers' namespaces are refused: the program would
    -- listen on every interface there, whatever the published address says.
    , notifier_database_host :: Text
    -- ^ how the /container/ reaches the database: another container's name on
    -- 'notifier_network', @host.containers.internal@ for the machine itself
    , notifier_database_port :: Int
    , notifier_database :: Text
    , notifier_role :: Text
    -- ^ the role the notifier logs in as; it owns the database
    , notifier_database_passfile :: FilePath
    -- ^ the role's password and nothing else, no line break at the end
    -- either ('Postgres.userPassFile' takes the file as it is)
    , notifier_admin_secret_file :: Maybe FilePath
    -- ^ absent, anybody who reaches the notifier creates channels: refused
    -- unless it is published on loopback ('reachableFromElsewhere'). __In
    -- system scope another machine able to route to the container's own
    -- address may still reach it__ (the module header, /Exposure/).
    , notifier_master_key_file :: Maybe FilePath
    -- ^ what @notifier gen-secret master-key@ printed. Absent: signed
    -- channels and forwarders are off.
    , notifier_state_dir :: FilePath
    -- ^ holds the environment file, the Containerfile and the migration's
    -- stamp. Of this notifier alone.
    , notifier_user_unit_dir :: Maybe FilePath
    -- ^ absent, a system service. A caller-resolved
    -- @~\/.config\/containers\/systemd@: a service of the user running
    -- salmon, rootless.
    , notifier_ready_seconds :: Int
    -- ^ how long @\/health@ has to answer after the start
    }
    deriving (Eq, Show, Generic)

instance FromJSON Notifier
instance ToJSON Notifier

-- | Where the program comes from (see the module header).
data ImageSource
    = -- | built on the machine from a commit
      BuildFrom SourcePin
    | -- | pulled, unless already there: a reference with its @\@sha256:@ digest
      Prebuilt Text
    deriving (Eq, Show, Generic)

instance FromJSON ImageSource
instance ToJSON ImageSource

data SourcePin
    = SourcePin
    { source_repository :: Text
    -- ^ an @https:\/\/@ URL
    , source_commit :: Text
    -- ^ the full sha
    , source_builder_image :: Text
    -- ^ with GHC and cabal, Debian-based, by digest
    , source_runtime_image :: Text
    -- ^ of the same Debian release as the builder, by digest
    }
    deriving (Eq, Show, Generic)

instance FromJSON SourcePin
instance ToJSON SourcePin

-- | Upstream's 0.1.0.0, the commit this recipe was run against.
pinnedSource :: SourcePin
pinnedSource =
    SourcePin
        { source_repository = "https://github.com/buckette-co/buckette-notifier"
        , source_commit = "20422637c89801b4f36c2ca549fb32f7f7105581"
        , source_builder_image = "docker.io/library/haskell:9.10.3-slim-bookworm@sha256:61f92129747dfe41ce9d701e7b1ed04cdd82248466abc8757067fe5fab748633"
        , source_runtime_image = "docker.io/library/debian:bookworm-slim@sha256:8fc23199a66929a35c183c2592c022cd5a99f07fd512fc0e1b9cee4b7329fe2c"
        }

{- | A system service named @buckette-notifier@, built from 'pinnedSource',
published on @127.0.0.1:8095@, whose database is @buckette_notifier@ on the
machine itself. Its secrets are expected under
@\/etc\/salmon-buckette-notifier@.
-}
notifierDefaults :: Notifier
notifierDefaults =
    Notifier
        { notifier_name = "buckette-notifier"
        , notifier_image = BuildFrom pinnedSource
        , notifier_publish_address = "127.0.0.1"
        , notifier_port = 8095
        , notifier_network = Nothing
        , notifier_database_host = "host.containers.internal"
        , notifier_database_port = 5432
        , notifier_database = "buckette_notifier"
        , notifier_role = "buckette_notifier"
        , notifier_database_passfile = "/etc/salmon-buckette-notifier/database-password"
        , notifier_admin_secret_file = Just "/etc/salmon-buckette-notifier/admin-secret"
        , notifier_master_key_file = Just "/etc/salmon-buckette-notifier/master-key"
        , notifier_state_dir = "/var/lib/salmon-buckette-notifier"
        , notifier_user_unit_dir = Nothing
        , notifier_ready_seconds = 60
        }

-- | Everything wrong with a declaration; 'bucketteNotifier' refuses one with any.
notifierProblems :: Notifier -> [Text]
notifierProblems n =
    concat
        [ ["the name " <> quoted n.notifier_name <> " is not made of letters, digits, '_' and '-'" | not (word "_-" n.notifier_name)]
        , ["the published address " <> quoted n.notifier_publish_address <> " is not an IPv4 address" | not (ipv4 n.notifier_publish_address)]
        , [what <> " " <> showText p <> " is not a port" | (what, p) <- [("the published port", n.notifier_port), ("the database's port", n.notifier_database_port)], p < 1 || p > 65535]
        , [ "the network " <> quoted net <> " is not a podman network's name (the host's and other containers' are refused)"
          | Just net <- [n.notifier_network]
          , not (word "_-." net) || net `elem` ["host", "none", "private", "bridge", "pasta", "slirp4netns", "ns", "container"]
          ]
        , ["the database's host " <> quoted n.notifier_database_host <> " is not a host" | not (word "_-.:" n.notifier_database_host)]
        , [ "the " <> what <> " " <> quoted v <> " is not a plain lower case identifier"
          | (what, v) <- [("database", n.notifier_database), ("role", n.notifier_role)]
          , not (identifier v)
          ]
        , [ "the " <> what <> " " <> quoted (Text.pack p) <> " is not an absolute path without spaces"
          | (what, p) <- paths
          , not (isAbsolute p) || any (\c -> isSpace c || isControl c) p
          ]
        , [ "without an admin secret anybody who reaches the notifier creates channels, and " <> why <> ": declare the secret's file"
          | isNothing n.notifier_admin_secret_file
          , why <- reachableFromElsewhere n
          ]
        , ["the wait for /health needs at least a second" | n.notifier_ready_seconds < 1]
        , case n.notifier_image of
            Prebuilt ref ->
                [ "the image " <> quoted ref <> " is not named by a sha256 digest"
                | not (digested ref)
                ]
            BuildFrom s ->
                concat
                    [ ["the repository " <> quoted s.source_repository <> " is not an https:// URL" | not ("https://" `Text.isPrefixOf` s.source_repository) || not (Text.all urlChar s.source_repository)]
                    , ["the commit " <> quoted s.source_commit <> " is not a full sha (40 lower case hex digits)" | Text.length s.source_commit /= 40 || not (lowerHex s.source_commit)]
                    , ["the base image " <> quoted i <> " is not named by a sha256 digest" | i <- [s.source_builder_image, s.source_runtime_image], not (digested i)]
                    ]
        ]
  where
    paths :: [(Text, FilePath)]
    paths =
        [ ("password's file", n.notifier_database_passfile)
        , ("state directory", n.notifier_state_dir)
        ]
            <> [("admin secret's file", p) | Just p <- [n.notifier_admin_secret_file]]
            <> [("master key's file", p) | Just p <- [n.notifier_master_key_file]]
            <> [("unit directory", p) | Just p <- [n.notifier_user_unit_dir]]

    word :: String -> Text -> Bool
    word more t = not (Text.null t) && alnum (Text.head t) && Text.all (\c -> alnum c || c `elem` more) t

    alnum c = isAsciiLower c || isAsciiUpper c || isDigit c

    identifier t =
        not (Text.null t)
            && Text.length t <= 63
            && Text.all (\c -> isAsciiLower c || isDigit c || c == '_') t
            && not (isDigit (Text.head t))

    ipv4 t = case Text.splitOn "." t of
        parts@[_, _, _, _] -> all octet parts
        _ -> False
    octet p = Text.length p `elem` [1 .. 3] && Text.all isDigit p && maybe False (<= (255 :: Int)) (readMaybe (Text.unpack p))

    urlChar c = alnum c || c `elem` ("-._~/:" :: String)

    lowerHex = Text.all (\c -> isHexDigit c && not (isAsciiUpper c))

    digested ref = case Text.splitOn "@sha256:" ref of
        [name, hex] -> not (Text.null name) && Text.all (\c -> alnum c || c `elem` ("-._/:" :: String)) name && Text.length hex == 64 && lowerHex hex
        _ -> False

{- | Why the published address lets something outside this machine reach the
notifier; empty when it is a loopback one.

It speaks of the /published/ port alone. The container's own address counts
too, since the program listens on it: rootless, it is in a network namespace
of the user's, which nothing outside the machine has a route into; a system
service's may be reached by a machine that routes to it, which is accepted
and written down (the module header, /Exposure/) rather than refused.
-}
reachableFromElsewhere :: Notifier -> [Text]
reachableFromElsewhere n =
    ["it is published on " <> n.notifier_publish_address <> ", which is not loopback" | not ("127." `Text.isPrefixOf` n.notifier_publish_address)]

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

showText :: (Show a) => a -> Text
showText = Text.pack . show

-------------------------------------------------------------------------------
-- What is rendered

{- | The image's recipe: the program built from the commit in one stage, then
alone in a small Debian with the libraries, the @psql@ and the CA
certificates it needs, as uid 10001. @tini@ is there because the program sets
no handler for @SIGTERM@, which the kernel does not deliver to a process 1
without one: a stop would take podman's ten seconds and end in a kill.
-}
containerfile :: SourcePin -> Text
containerfile s =
    Text.unlines
        [ "FROM " <> s.source_builder_image <> " AS build"
        , apt "ca-certificates git libpq-dev make pkg-config zlib1g-dev"
        , "WORKDIR /src"
        , "RUN git init -q . && git fetch -q --depth 1 " <> s.source_repository <> " " <> s.source_commit <> " && git checkout -q FETCH_HEAD && test \"$(git rev-parse HEAD)\" = " <> s.source_commit
        , "RUN cabal update"
        , "RUN cabal build exe:notifier"
        , -- list-bin prints git's words about the tramaj checkout first
          "RUN mkdir /out && cp \"$(cabal list-bin exe:notifier | tail -n 1)\" /out/notifier"
        , ""
        , "FROM " <> s.source_runtime_image
        , apt "ca-certificates libgmp10 libpq5 postgresql-client tini zlib1g"
        , "COPY --from=build /out/notifier /usr/local/bin/notifier"
        , "USER 10001:10001"
        , "EXPOSE 8095"
        , "ENTRYPOINT [\"/usr/bin/tini\", \"--\", \"/usr/local/bin/notifier\"]"
        ]
  where
    apt packages = "RUN apt-get update && apt-get install -y --no-install-recommends " <> packages <> " && rm -rf /var/lib/apt/lists/*"

{- | The image the containers run. A built one is tagged with its commit and a
digest of its Containerfile, so a tag that is there was built from both.
-}
imageReference :: ImageSource -> Text
imageReference (Prebuilt ref) = ref
imageReference (BuildFrom s) =
    "localhost/salmon-buckette-notifier:"
        <> Text.take 12 s.source_commit
        <> "-"
        <> FS.hashBytes (Text.encodeUtf8 (containerfile s))

-- | @DATABASE_URL@: without the password (see the module header).
databaseUrl :: Notifier -> Text
databaseUrl n =
    publicConnstring
        Postgres.ConnString
            { Postgres.connstring_server = Postgres.Server n.notifier_database_host n.notifier_database_port
            , Postgres.connstring_user = Postgres.User n.notifier_role
            , Postgres.connstring_user_pass = ()
            , Postgres.connstring_db = Postgres.Database n.notifier_database
            }

environmentPath :: Notifier -> FilePath
environmentPath n = n.notifier_state_dir </> "env"

-- | The record of the migration's last successful run ('Quadlet.containerStamp').
stampPath :: Notifier -> FilePath
stampPath n = n.notifier_state_dir </> "migrated"

containerPort :: Int
containerPort = 8095

-- | @http:\/\/ADDRESS:PORT\/health@, asked from the machine itself.
healthUrl :: Notifier -> Text
healthUrl n = "http://" <> address <> ":" <> showText n.notifier_port <> "/health"
  where
    address = if n.notifier_publish_address == "0.0.0.0" then "127.0.0.1" else n.notifier_publish_address

{- | What the two containers share: the image, the scope, the environment, the
network, no privilege.

Without an admin secret and without a network, the quadlet asks for a
namespace of the container's own (@Network=private@) instead of leaving it to
podman's configuration: with @netns = "host"@ in @containers.conf@ the
published address is ignored and the program listens on the machine's own
interfaces.
-}
common :: Notifier -> Quadlet.Container -> Quadlet.Container
common n c =
    Quadlet.hardened $
        scoped
            c
                { Quadlet.containerEnvFile = Just (environmentPath n)
                , Quadlet.containerNetwork = network
                }
  where
    network = case (n.notifier_admin_secret_file, n.notifier_network) of
        (Nothing, Nothing) -> Just "private"
        (_, declared) -> declared

    scoped x = case n.notifier_user_unit_dir of
        Nothing -> x{Quadlet.containerAfter = ["network-online.target"]}
        Just dir -> x{Quadlet.containerScope = Systemd.User, Quadlet.containerUnitDir = dir}

{- | The service. Its readiness here is only that it stays up for three
seconds (a boot that refuses exits at once); that it answers is the node
above it.
-}
serviceContainer :: Notifier -> Quadlet.Container
serviceContainer n =
    (common n (Quadlet.container (Podman.ContainerName n.notifier_name) (imageReference n.notifier_image)))
        { Quadlet.containerDescription = "buckette notifier " <> n.notifier_name <> " (salmon)"
        , Quadlet.containerPorts =
            [Podman.PortMapping (n.notifier_publish_address <> ":" <> showText n.notifier_port) (showText containerPort) Podman.TCPPort]
        , Quadlet.containerWantedBy = Just (maybe "multi-user.target" (const "default.target") n.notifier_user_unit_dir)
        , Quadlet.containerReady = Just (Quadlet.stillUp 3)
        }

{- | @notifier migrate@, as a job. Its stamp makes a pass run it when its
quadlet (so the image) or the environment file is newer than its last
success, and skip it otherwise.
-}
migrateContainer :: Notifier -> Quadlet.Container
migrateContainer n =
    (common n (Quadlet.containerJob (Podman.ContainerName (n.notifier_name <> "-migrate")) (imageReference n.notifier_image) ["migrate"]))
        { Quadlet.containerDescription = "migration of buckette notifier " <> n.notifier_name <> " (salmon)"
        , Quadlet.containerStamp = Just (stampPath n)
        }

-------------------------------------------------------------------------------
-- The environment file's contents

-- | The secrets, as read from their files. No 'Show', on purpose.
data Secrets
    = Secrets
    { secret_database_password :: Text
    , secret_admin :: Maybe Text
    , secret_master_key :: Maybe Text
    }

{- | The file podman reads (@--env-file@): one @NAME=value@ a line, the value
taken as written. @LC_ALL@ is for @notifier migrate@, which writes its SQL to
@psql@ in the locale's encoding and dies in the C locale on the first
non-ASCII comment of a migration. An absent admin secret is an absent line: the
program takes an empty one for a secret nobody can present.
-}
renderEnvironment :: Notifier -> Secrets -> Text
renderEnvironment n s =
    Text.unlines $
        [ "DATABASE_URL=" <> databaseUrl n
        , "PGPASSWORD=" <> s.secret_database_password
        , "NOTIFIER_PORT=" <> showText containerPort
        , "LC_ALL=C.UTF-8"
        ]
            <> ["NOTIFIER_ADMIN_SECRET=" <> a | Just a <- [s.secret_admin]]
            <> [masterKeyVariable <> k | Just k <- [s.secret_master_key]]

masterKeyVariable :: Text
masterKeyVariable = "NOTIFIER_SECRETS_MASTER_KEY="

-- | The master key an environment file holds, if it holds one.
masterKeyIn :: Text -> Maybe Text
masterKeyIn = listToMaybe . mapMaybe (Text.stripPrefix masterKeyVariable) . Text.lines

{- | A secret's file as a value of the environment file, or why it cannot be
one (never quoting it). One line break at the end is dropped.
-}
secretLine :: ByteString.ByteString -> Either Text Text
secretLine bytes = case Text.decodeUtf8' bytes of
    Left _ -> Left "is not UTF-8 text"
    Right t
        | Text.null (Text.strip v) -> Left "is empty"
        | Text.any isControl v -> Left "has a line break or another control character in it"
        | otherwise -> Right v
      where
        v = maybe t (\u -> maybe u id (Text.stripSuffix "\r" u)) (Text.stripSuffix "\n" t)

-- | Why this is no master key, if it is none: upstream wants 32 bytes in base64url.
masterKeyProblem :: Text -> Maybe Text
masterKeyProblem k =
    case Base64.decodeUnpadded (Text.encodeUtf8 (Text.dropWhileEnd (== '=') k)) of
        Right raw | ByteString.length raw == 32 -> Nothing
        _ -> Just "is not 32 bytes in base64url (what `notifier gen-secret master-key` prints)"

-------------------------------------------------------------------------------
-- The nodes

data Report
    = BuildImage !Podman.Report
    | CallSystemd !Systemd.Report
    | SetupDatabase !Postgres.Report
    deriving (Show)

-- | What the notifier stands on that is the caller's to say.
data Provided
    = Provided
    { provided_podman :: Track' (Binary "podman")
    , provided_systemctl :: Track' (Binary "systemctl")
    , provided_database :: Track' Notifier
    -- ^ whatever makes the role and the database: 'localDatabase', or
    -- 'Salmon.Op.Track.ignoreTrack' when they are there already. Applied
    -- after the environment file, before the migration.
    }

-- | A declaration, or a secret's file, that 'bucketteNotifier' will not act on.
newtype NotifierRefused = NotifierRefused [Text]
    deriving (Show)

instance Exception NotifierRefused where
    displayException (NotifierRefused why) = "buckette notifier refused: " <> Text.unpack (Text.intercalate "; " why)

{- | The notifier, up and answering (see the module header). The node returned
is the wait on @\/health@, which makes a database round trip; its @check@
asks once, so a pass over a healthy notifier skips it.

A declaration with problems is one node that lists them in its @notes@ and
refuses in @up@.
-}
bucketteNotifier :: Reporter Report -> Provided -> Notifier -> Op
bucketteNotifier r provided n
    | problems@(_ : _) <- notifierProblems n =
        op "buckette-notifier" nodeps $ \actions ->
            actions
                { ref = mkRef "buckette-notifier" n.notifier_name
                , help = "buckette notifier " <> n.notifier_name <> " (refused)"
                , notes = problems
                , up = throwIO (NotifierRefused problems)
                }
    | otherwise =
        waitUntil (untilIO n.notifier_name ("GET " <> healthUrl n <> " answers 200") (healthy n) n.notifier_ready_seconds)
            `inject` service
  where
    r' = contramap CallSystemd r

    service =
        Quadlet.quadletContainer
            r'
            provided.provided_systemctl
            (Track $ \_ -> migration)
            (serviceContainer n)

    migration =
        Quadlet.completedQuadletJob
            r'
            provided.provided_systemctl
            (Track $ \_ -> op "buckette-notifier-ready-to-migrate" (deps [image, environmentFile n, run provided.provided_database n]) grouping)
            (migrateContainer n)

    grouping actions =
        actions
            { ref = mkRef "buckette-notifier-ready-to-migrate" n.notifier_name
            , help = "what the migration of buckette notifier " <> n.notifier_name <> " stands on"
            }

    image = case n.notifier_image of
        BuildFrom s -> imageBuildNode r provided.provided_podman n s
        -- a job's first run would pull it, inside the start's timeout
        Prebuilt _ -> Quadlet.imageNode (migrateContainer n) `inject` Binary.justInstall provided.provided_podman

{- | The image, built from the commit unless one of its tag is there
('Podman.buildImageWith' with that check). The Containerfile is alone in its
directory, which is the build's context: the environment file is not.
@down@ leaves the image.
-}
imageBuildNode :: Reporter Report -> Track' (Binary "podman") -> Notifier -> SourcePin -> Op
imageBuildNode r podman n s =
    amendNode kept $
        Podman.buildImageWith
            (contramap BuildImage r)
            podman
            Podman.defaultBuildOptions{Podman.buildOutput = Binary.streamed}
            (FS.generateFileContents (containerfile s) (n.notifier_state_dir </> "build" </> "Containerfile"))
            tag
  where
    tag = imageReference (BuildFrom s)
    kept a =
        a
            { notes = a.notes <> ["source: " <> s.source_repository <> " at " <> s.source_commit, "built once per tag; down leaves the image"]
            , check = do
                (code, _, _) <- readCreateProcessWithExitCode (proc "podman" (Podman.imageExistsArgs tag)) ""
                pure (Quadlet.interpretImagePresent tag code)
            , down = pure ()
            }

{- | The environment file, @0600@ from the moment it exists, made from the
secrets' files when @up@ runs and compared with them by @check@: a rotated
password or admin secret is a rewritten file, then a migration and a restart.
A master key that differs from the one in the file already there is refused
instead. Neither says what a file holds.
-}
environmentFile :: Notifier -> Op
environmentFile n =
    amendNode described $
        FS.filecontentsWith
            FS.noOwnership{FS.ownershipMode = Just 0o600}
            (FS.FileContents (environmentPath n) (readEnvironment n))
  where
    described a =
        a
            { notes =
                a.notes
                    <> [ "connects to " <> databaseUrl n
                       , "password from " <> Text.pack n.notifier_database_passfile
                       , maybe noSecret (("admin secret from " <>) . Text.pack) n.notifier_admin_secret_file
                       , maybe "no master key: signed channels and forwarders are off" (("master key from " <>) . Text.pack) n.notifier_master_key_file
                       ]
            }

    noSecret =
        "no admin secret: anybody on this machine can create channels"
            <> if isNothing n.notifier_user_unit_dir
                then ", and so may another machine able to route to the container's own address"
                else ""

readEnvironment :: Notifier -> IO Text
readEnvironment n = do
    password <- readSecret "database password" n.notifier_database_passfile
    -- 'Postgres.userPassFile' sets the role's password to the whole file
    raw <- ByteString.readFile n.notifier_database_passfile
    when (Text.encodeUtf8 password /= raw) $
        refuse ["the database password's file ends with a line break, which would be part of the role's password: " <> Text.pack n.notifier_database_passfile]
    admin <- traverse (readSecret "admin secret") n.notifier_admin_secret_file
    key <- traverse readMasterKey n.notifier_master_key_file
    current <- currentMasterKey
    when (not (isNothing current) && current /= key) $
        refuse
            [ "the declared master key is not the one this notifier runs with: every signed channel would refuse its deliveries."
                <> " Put the old key back; to change it all the same, remove "
                <> Text.pack (environmentPath n)
            ]
    pure (renderEnvironment n (Secrets password admin key))
  where
    refuse = throwIO . NotifierRefused

    readMasterKey path = do
        k <- readSecret "master key" path
        maybe (pure k) (\why -> refuse ["the master key's file " <> Text.pack path <> " " <> why]) (masterKeyProblem k)

    readSecret :: Text -> FilePath -> IO Text
    readSecret what path = do
        present <- doesFileExist path
        if present
            then either (\why -> refuse ["the " <> what <> "'s file " <> Text.pack path <> " " <> why]) pure . secretLine =<< ByteString.readFile path
            else refuse ["the " <> what <> "'s file is not there, and salmon does not make one: " <> Text.pack path]

    currentMasterKey = do
        present <- doesFileExist (environmentPath n)
        if present
            then masterKeyIn . Text.decodeUtf8Lenient <$> ByteString.readFile (environmentPath n)
            else pure Nothing

{- | The role, with the password of 'notifier_database_passfile', and a
database it owns, on a cluster this machine administers: 'Postgres.userPassFileAs',
'Postgres.databaseAs' and 'Postgres.databaseOnwershipAs' with the given
@psql@ and /administration/ port ('notifier_database_port' is the
container's way there, and may differ). The 'Track'' starts the cluster.
None of the three has a @down@: the database stays.

The role stands on 'environmentFile', which refuses a password file the role
could be given and the notifier could not use.

Letting the container in is the cluster's configuration and not done here:
@listen_addresses@ and a @pg_hba.conf@ line for the address it comes from.
-}
localDatabase :: Reporter Report -> Track' Postgres.Server -> Invoker "psql" -> Postgres.Port -> Track' Notifier
localDatabase r server psql port = Track $ \n ->
    let
        role = Postgres.User n.notifier_role
        passfile = FS.Generated (Track $ \_ -> environmentFile n) n.notifier_database_passfile
     in
        Postgres.databaseOnwershipAs
            r'
            server
            psql
            port
            (Track $ Postgres.databaseAs r' server psql port)
            (Postgres.Database n.notifier_database)
            (Track $ \_ -> Postgres.userPassFileAs r' server psql port passfile role)
            (Postgres.UserRole role)
  where
    r' = contramap SetupDatabase r

-- | @GET \/health@ answers 200, within five seconds.
healthy :: Notifier -> IO Bool
healthy n = do
    manager <- HTTP.newManager (HTTP.managerSetProxy HTTP.noProxy HTTP.defaultManagerSettings{HTTP.managerResponseTimeout = HTTP.responseTimeoutMicro 5000000})
    request <- HTTP.parseRequest (Text.unpack (healthUrl n))
    response <- HTTP.httpNoBody request{HTTP.redirectCount = 0} manager
    pure (statusCode (HTTP.responseStatus response) == 200)
