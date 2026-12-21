{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A tunnel host spoke following its document __under systemd__
(@specs\/self-hosted-tunnel.md@ section 6, part 6 of the Layer 2
follow-ups): the @host_follow@ directive of @salmon-tunnel@, applied on the
host itself.

> salmon-tunnel config host-follow --peer nas --registry /srv/hosts \
>     --follow-key /etc/salmon-tunnel/hosts.pub | salmon-tunnel run up

installs @salmon-tunnel-host-PEER.service@ (system scope, enabled for
@multi-user.target@), which runs a copy of this binary as

> BINARY run serve --follow REGISTRY --label PEER [--follow-key PEER=KEY]
>     [--follow-base N] --follow-cache STATE/cache --listen STATE/serve.sock

that is, the loop "Test.TunnelLayer2Spec" step 14b started by hand, now
started at boot and restarted on failure, with the documents it applied kept
in a cache of its own.

* __Packages are kept__: the graph declares @systemd@ (the unit's
  @systemctl@), and every Debian package node's @down@ is a no-op
  ('Edge.packagesKept', as on the edge). Found by the Layer 2 run: without
  it, @run down@ ran @apt-get remove -q systemd@ on the host.
* __What it installs__ ('hostFollowOp'): the state directory
  (@\/var\/lib\/salmon-tunnel-host\/PEER@ unless told), the cache directory
  under it, the binary's copy ('Edge.serveBinaryCopy', the edge's own
  node), the unit, and a restart when the unit file, the binary or the
  follow key changed after the unit started ('Edge.restartWhenStale'). It
  declares none of the spoke's nodes: those are the loop's, from the
  document. So a @run up@ of this directive and the loop never act on the
  same node, and nothing has to stand the loop down first.
* __@run down@__: the unit is disabled and stopped (an authored service's
  default @down@, 'Systemd.disablingOnDown''s), then the spoke the loop
  applied is torn down ('spokeTeardown'): the last document the loop was
  told about, read back from its cache (verified again under the follow key
  when there is one), whose one @spoke@ directive is walked down here with
  the same graph the loop built ('spokeOp' of "SreBox.TunnelTurnup", which
  keeps the packages and the key's directory). The host's link to the edge
  goes; its interface, private key and packages stay. Then the cache entry,
  the binary's copy, the loop's socket and the two directories go. The
  parent of the default state directory stays.

  Not the registry: the document there may already be another one (or none,
  after a revoke), while the cache is what this host applied. With no cache
  entry (the loop never applied a document) there is nothing to name and the
  teardown says so ('Deferred.NothingToTearDown'); a cache entry that does
  not verify or parse fails the @down@, which leaves the cache and its
  directory for the operator.

Nothing here is secret: the follow key is a public key, the registry an
address, the document holds only public keys, and the host's private key is
made by the spoke directive and never read by this module.
-}
module SreBox.TunnelHost (
    -- * The directive
    HostFollow (..),
    hostFollow,
    hostFollowProblems,
    registryWithoutPassword,

    -- * Pure parts
    HostPaths (..),
    hostPaths,
    hostServeUnit,
    hostServeUnitConfig,
    hostServeArgs,
    spokeOfDocument,
    defaultHostStateDir,
    hostGitCheckout,
    spokeTeardownNotes,

    -- * Nodes
    hostFollowOp,
    spokeTeardown,
    cachedSpoke,
) where

import Control.Exception (throwIO)
import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecode, object, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.Functor.Identity (runIdentity)
import Data.List ((\\))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (doesDirectoryExist, doesFileExist, removeDirectoryRecursive, removeFile)
import System.FilePath (isAbsolute, (</>))

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Registry as Registry
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Deferred as Deferred
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (contramap, reportPrint, runReporter)

import qualified SreBox.TunnelEdge as Edge
import qualified SreBox.WireGuardMesh as Mesh

-------------------------------------------------------------------------------
-- the directive

{- | What @config host-follow@ makes, on the host. The registry is the
loop's @--follow@ address, verbatim (a directory, @git+@, @http(s):\/\/@,
@dns:@, @s3:\/\/@, @gs:\/\/@: "Salmon.Actions.Follow.Registry"); the key a
public JWK (@salmon-fleet keygen@'s @.pub@, the turnup's
@hosts_signing_key@ plus @.pub@). Paths are absolute ('hostFollowProblems').
-}
data HostFollow = HostFollow
    { follow_peer :: Text
    -- ^ the host peer's name in the turnup file, which is its document's label
    , follow_registry :: Text
    , follow_key :: Maybe FilePath
    -- ^ unset: documents are not required to be signed
    , follow_base_seconds :: Maybe Int
    -- ^ the loop's @--follow-base@; unset, the loop's own default (30 s)
    , follow_state_dir :: FilePath
    }
    deriving (Eq, Show)

-- | @\/var\/lib\/salmon-tunnel-host\/PEER@.
defaultHostStateDir :: Text -> FilePath
defaultHostStateDir peer = "/var/lib/salmon-tunnel-host" </> Text.unpack peer

-- | A directive with the default state directory and loop schedule.
hostFollow :: Text -> Text -> Maybe FilePath -> HostFollow
hostFollow peer registry key = HostFollow peer registry key Nothing (defaultHostStateDir peer)

instance ToJSON HostFollow where
    toJSON h =
        object . catMaybes $
            [ Just ("peer" .= h.follow_peer)
            , Just ("registry" .= h.follow_registry)
            , ("follow_key" .=) <$> h.follow_key
            , ("follow_base_seconds" .=) <$> h.follow_base_seconds
            , Just ("state_dir" .= h.follow_state_dir)
            ]

instance FromJSON HostFollow where
    parseJSON = withObject "host_follow" $ \o ->
        case map Key.toText (KeyMap.keys o) \\ ["peer", "registry", "follow_key", "follow_base_seconds", "state_dir"] of
            [] ->
                HostFollow
                    <$> o .: "peer"
                    <*> o .: "registry"
                    <*> o .:? "follow_key"
                    <*> o .:? "follow_base_seconds"
                    <*> o .: "state_dir"
            unknown -> fail ("host_follow: unknown key " <> Text.unpack (Text.intercalate ", " unknown))

{- | Everything wrong with a directive, as sentences; empty when it can be
installed. A path or address with whitespace or @%@ is refused because the
unit's @ExecStart=@ would split or expand it; the socket path must fit a
unix socket address.
-}
hostFollowProblems :: HostFollow -> [Text]
hostFollowProblems h =
    mconcat
        [ ["peer name " <> q h.follow_peer <> " is not 1 to 32 of [a-z0-9-] starting with a letter or digit" | not (peerName h.follow_peer)]
        , [ "registry " <> q shown <> " carries a password in its URL, which the unit's ExecStart=, the journal and the checkout's configuration would show: give the URL without it and keep the credential on the host (a git credential helper, or ~/.netrc)"
          | Just _ <- [registryWithoutPassword h.follow_registry]
          ]
        , ["registry " <> q shown <> ": " <> redact why | Left why <- [Registry.parseAddress h.follow_registry]]
        , ["registry " <> q shown <> " has whitespace or a %, which the unit's ExecStart= would split or expand" | unsafeArg h.follow_registry]
        , ["the registry, a directory, is not an absolute path: " <> q shown | Right (Registry.Directory d) <- [Registry.parseAddress h.follow_registry], not (isAbsolute d)]
        , concat [pathProblems "follow_key" k | Just k <- [h.follow_key]]
        , pathProblems "state_dir" h.follow_state_dir
        , ["follow_base_seconds " <> Text.pack (show n) <> " is not 1 to 3600" | Just n <- [h.follow_base_seconds], n < 1 || n > 3600]
        , [ "the loop's socket " <> q (Text.pack sock) <> " is longer than a unix socket path may be (100 bytes here)"
          | let sock = (hostPaths h).host_socket
          , LByteString.length (LByteString.fromStrict (Text.encodeUtf8 (Text.pack sock))) > 100
          ]
        ]
  where
    -- a refusal is public text: a registry carrying a password is never quoted with it
    shown = maybe h.follow_registry id (registryWithoutPassword h.follow_registry)
    redact t = case registryWithoutPassword h.follow_registry of
        Nothing -> t
        Just r -> Text.replace h.follow_registry r t
    pathProblems what p =
        [what <> " " <> q (Text.pack p) <> " is not an absolute path" | not (isAbsolute p)]
            <> [what <> " " <> q (Text.pack p) <> " has whitespace or a %, which the unit's ExecStart= would split or expand" | unsafeArg (Text.pack p)]
    unsafeArg t = Text.any Char.isSpace t || Text.any (== '%') t || Text.null t
    peerName n =
        Text.length n >= 1
            && Text.length n <= 32
            && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') n
            && not (Text.isPrefixOf "-" n)

{- | The registry with the password of its URL's userinfo replaced by
@REDACTED@, when it has one (@scheme:\/\/user:password\@host\/...@, any
scheme, @git+@ included); 'Nothing' otherwise. A user name alone
(@git+ssh:\/\/git\@host\/...@) is not a password. 'hostFollowProblems'
refuses a registry for which this is 'Just', and quotes it only this way.
-}
registryWithoutPassword :: Text -> Maybe Text
registryWithoutPassword t
    | (scheme, rest) <- Text.breakOn "://" t
    , not (Text.null rest)
    , let afterScheme = Text.drop 3 rest
    , (authority, path) <- Text.break (`elem` ("/?#" :: String)) afterScheme
    , (userinfoAt, hostPort) <- Text.breakOnEnd "@" authority
    , not (Text.null userinfoAt)
    , (user, password) <- Text.breakOn ":" (Text.dropEnd 1 userinfoAt)
    , not (Text.null password) =
        Just (scheme <> "://" <> user <> ":REDACTED@" <> hostPort <> path)
    | otherwise = Nothing

q :: Text -> Text
q t = "\"" <> t <> "\""

-------------------------------------------------------------------------------
-- paths and the unit

data HostPaths = HostPaths
    { host_dir :: FilePath
    , host_binary :: FilePath
    -- ^ the copy of this binary the unit runs
    , host_cache :: FilePath
    -- ^ the loop's @--follow-cache@
    , host_socket :: FilePath
    -- ^ the loop's @--listen@ socket (created owner-only by @run serve@)
    }
    deriving (Eq, Show)

hostPaths :: HostFollow -> HostPaths
hostPaths h =
    HostPaths
        { host_dir = d
        , host_binary = d </> "salmon-tunnel"
        , host_cache = d </> "cache"
        , host_socket = d </> "serve.sock"
        }
  where
    d = h.follow_state_dir

-- | @salmon-tunnel-host-PEER.service@ (an edge's unit is @salmon-tunnel-NAME.service@, and an edge name has no hyphen).
hostServeUnit :: HostFollow -> Systemd.UnitTarget
hostServeUnit h = "salmon-tunnel-host-" <> h.follow_peer <> ".service"

-- | The loop's arguments, after the binary.
hostServeArgs :: HostFollow -> [Text]
hostServeArgs h =
    ["run", "serve", "--follow", h.follow_registry, "--label", h.follow_peer]
        <> concat [["--follow-key", h.follow_peer <> "=" <> Text.pack k] | Just k <- [h.follow_key]]
        <> concat [["--follow-base", Text.pack (show n)] | Just n <- [h.follow_base_seconds]]
        <> ["--follow-cache", Text.pack p.host_cache, "--listen", Text.pack p.host_socket]
  where
    p = hostPaths h

{- | The unit: the loop as root, enabled for @multi-user.target@, restarted
on failure. @--listen@ is what keeps the loop alive with systemd's
@\/dev\/null@ on stdin, as on the edge ('Edge.serveUnitConfig'). The key
given to @--follow-key@ speaks for this peer's label only.
-}
hostServeUnitConfig :: HostFollow -> Systemd.Config
hostServeUnitConfig h = Systemd.Config Systemd.System "/etc/systemd/system" (hostServeUnit h) unit svc install
  where
    p = hostPaths h
    unit = Systemd.Unit ("salmon-tunnel host " <> h.follow_peer <> ": its spoke document under run serve --follow (from Salmon)") "network-online.target"
    svc = Systemd.Service Systemd.Simple "root" "root" "0022" start Systemd.OnFailure Systemd.Process p.host_dir Systemd.noHardening
    start = Systemd.Start p.host_binary (hostServeArgs h)
    install = Systemd.Install "multi-user.target"

-------------------------------------------------------------------------------
-- the graph

{- | The @host_follow@ directive's graph (see the module's header). The
argument is how a @spoke@ directive becomes a graph: "SreBox.TunnelTurnup"'s
@spokeOp@, the graph the loop builds for the same document, so the teardown
walks down exactly what the loop brought up. A directive with problems is a
node that fails at @up@ naming them, and tears nothing down.
-}
hostFollowOp :: (Mesh.HostSpec -> Op) -> HostFollow -> Op
hostFollowOp spokeOf h
    | (x : xs) <- hostFollowProblems h =
        op "tunnel-host-follow-refused" nodeps $ \actions ->
            actions
                { help = "host " <> h.follow_peer <> " under systemd: refused"
                , notes = x : xs
                , ref = mkRef "tunnel-host-follow-refused" h.follow_peer
                , up = throwIO (userError (Text.unpack ("salmon-tunnel host-follow: " <> Text.intercalate "; " (x : xs))))
                }
    | otherwise =
        Edge.packagesKept $ op "tunnel-host-follow" (deps [fresh]) $ \actions ->
            actions
                { help = "host " <> h.follow_peer <> " following its document under systemd (" <> unit <> ")"
                , notes =
                    [ "the loop: " <> Text.unwords (Text.pack p.host_binary : hostServeArgs h)
                    , "run down stops the loop, then walks down the spoke it applied, from its cache: the link to the edge goes; the interface, the private key and the packages stay"
                    ]
                , ref = mkRef "tunnel-host-follow" h.follow_peer
                }
  where
    p = hostPaths h
    unit = hostServeUnit h
    cfg = hostServeUnitConfig h
    sysR = reportPrint

    stateDir :: Op
    stateDir = FS.dir (FS.Directory p.host_dir)

    cacheDir :: Op
    cacheDir = FS.dir (FS.Directory p.host_cache) `inject` stateDir

    binary :: Op
    binary = Edge.serveBinaryCopy (Edge.ServePaths p.host_dir p.host_binary (p.host_dir </> "unused") p.host_socket)

    teardown :: Op
    teardown = spokeTeardown spokeOf h `inject` cacheDir

    service :: Op
    service =
        Systemd.systemdService
            sysR
            Debian.systemctl
            (Track $ const (op "tunnel-host-follow-prerequisites" (deps [teardown, binary]) id))
            cfg

    fresh :: Op
    fresh =
        Edge.restartWhenStale
            sysR
            Debian.systemctl
            unit
            ([Systemd.config_unit_dir cfg </> Text.unpack unit, p.host_binary] <> [k | Just k <- [h.follow_key]])
            service

{- | The node whose @down@ walks down the spoke the loop applied
('cachedSpoke'), after the unit is stopped (it stands under the unit, so
@run down@ reaches it after the unit's own @down@; it also stops the unit
itself if it is still active, so a loop never puts the link back). Then it
removes the cache entry, so that a second @run down@ has nothing to name.
Its @up@ does nothing.
-}
spokeTeardown :: (Mesh.HostSpec -> Op) -> HostFollow -> Op
spokeTeardown spokeOf h =
    op "tunnel-host-spoke-teardown" nodeps $ \actions ->
        actions
            { help = "host " <> h.follow_peer <> "'s spoke, walked down at run down from the last document the loop applied"
            , notes = spokeTeardownNotes h
            , ref = mkRef "tunnel-host-spoke-teardown" h.follow_peer
            , up = pure ()
            , down = do
                Systemd.stopIfActive Systemd.System (hostServeUnit h)
                cachedSpoke h >>= \case
                    Left why -> throwIO (userError (Text.unpack ("salmon-tunnel host-follow: " <> why <> "; the cache is left as it is")))
                    Right Nothing -> runReporter reportPrint (Deferred.NothingToTearDown name)
                    Right (Just spoke) -> do
                        ok <- UpDown.downTree (contramap (Deferred.Nested name) reportPrint) (pure . runIdentity) (spokeOf spoke)
                        unless ok (throwIO (Deferred.NestedWalkFailed name "down"))
                        let path = Follow.cachePath p.host_cache lbl
                        present <- doesFileExist path
                        when present (removeFile path)
                -- the git registry's checkout lives in the cache directory,
                -- whose own down removes it only when empty
                case hostGitCheckout h of
                    Nothing -> pure ()
                    Just checkout -> do
                        there <- doesDirectoryExist checkout
                        when there (removeDirectoryRecursive checkout)
            , -- borderline, kept at shutdown too (owner's answer on #442)
              dynamics = [keptAtShutdown]
            }
  where
    p = hostPaths h
    lbl = either (const (error "hostFollowProblems refuses a peer name that is not a label")) id (Follow.mkLabel h.follow_peer)
    name = "salmon-tunnel host-follow " <> h.follow_peer

{- | The teardown's notes. A git registry's checkout is named (it is
removed at @down@); for every other kind they are what they were before
git registries were run under the unit, so those declarations render
unchanged.
-}
spokeTeardownNotes :: HostFollow -> [Text]
spokeTeardownNotes h =
    [ "reads " <> Text.pack (Follow.cachePath p.host_cache lbl) <> " at down" <> maybe "" (\k -> ", verified for label " <> h.follow_peer <> " under " <> Text.pack k) h.follow_key
    , "does nothing at up: the loop applies the document"
    ]
        <> ["removes the git registry's checkout " <> Text.pack c <> " at down, after the cache entry" | Just c <- [hostGitCheckout h]]
  where
    p = hostPaths h
    lbl = either (const (error "hostFollowProblems refuses a peer name that is not a label")) id (Follow.mkLabel h.follow_peer)

{- | Where the loop checks a git registry out: @checkout@ under its
@--follow-cache@ ('Registry.defaultWorkdir'; the unit passes no
@--follow-workdir@). 'Nothing' for every other kind of registry. The
cache directory's own @down@ removes it only when empty, so the teardown
removes the checkout.
-}
hostGitCheckout :: HostFollow -> Maybe FilePath
hostGitCheckout h = case Registry.parseAddress h.follow_registry of
    Right (Registry.Git _) -> Just ((hostPaths h).host_cache </> "checkout")
    _ -> Nothing

{- | The spoke the loop last applied, from its cache: 'Nothing' when there
is no cache entry, a reason when there is one that cannot be used (its
digest, the follow key, the signature, or not exactly one @spoke@
directive).
-}
cachedSpoke :: HostFollow -> IO (Either Text (Maybe Mesh.HostSpec))
cachedSpoke h = case Follow.mkLabel h.follow_peer of
    Left why -> pure (Left why)
    Right lbl ->
        Follow.readCacheEntry (hostPaths h).host_cache lbl >>= \case
            Left why -> pure (Left ("the cache entry for " <> h.follow_peer <> " cannot be read: " <> why))
            Right Nothing -> pure (Right Nothing)
            Right (Just c) -> do
                verified <- case h.follow_key of
                    Nothing -> pure (Right (Follow.cachedBytes c))
                    Just k ->
                        Signature.readPublicKeyFile k >>= \case
                            Left why -> pure (Left ("the follow key " <> Text.pack k <> " cannot be read: " <> why))
                            Right pub -> pure (Signature.verifyEnvelopeFor Signature.RefuseUnlabelled [Signature.trustsOnly lbl pub] lbl (Follow.cachedBytes c))
                pure $ case verified of
                    Left why -> Left ("the cached document for " <> h.follow_peer <> " does not verify: " <> why)
                    Right bytes -> Just <$> spokeOfDocument bytes

{- | The one @spoke@ directive of a host document (what
"SreBox.TunnelTurnup"'s @renderHostDocument@ writes), or why not.
-}
spokeOfDocument :: LByteString.ByteString -> Either Text Mesh.HostSpec
spokeOfDocument bytes = case eitherDecode bytes of
    Left err -> Left ("not a salmon document: " <> Text.pack err)
    Right doc -> case Follow.docSeeds doc of
        [Follow.SeedDirective v] -> either (Left . ("its seed is not a spoke directive: " <>) . Text.pack) Right (parseEither spoke v)
        seeds -> Left ("a host document has exactly one spoke directive, this one has " <> Text.pack (show (length seeds)) <> " seed(s)")
  where
    spoke :: Value -> Parser Mesh.HostSpec
    spoke = withObject "spoke directive" $ \o -> case KeyMap.toList o of
        [("spoke", s)] -> parseJSON s
        _ -> fail "expected {\"spoke\": ...}"
