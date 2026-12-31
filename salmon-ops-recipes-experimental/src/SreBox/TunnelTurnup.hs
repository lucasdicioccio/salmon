{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The self-hosted tunnel's turnup (@specs\/self-hosted-tunnel.md@,
section 5, F6): one JSON file, the @salmon-tunnel@ binary's seeds, and the
graph each directive becomes.

> salmon-tunnel config --file tunnel.json | salmon-tunnel run tree
> salmon-tunnel config --file tunnel.json | salmon-tunnel run up
> salmon-tunnel config kit-issue --file tunnel.json --peer blog | salmon-tunnel run up
> salmon-tunnel config kit-rotate --file tunnel.json --peer blog | salmon-tunnel run up
> salmon-tunnel config host-push --file tunnel.json --peer nas | salmon-tunnel run up
> salmon-tunnel config host-follow --peer nas --registry DIR --follow-key KEY.pub | salmon-tunnel run up   # on the host ("SreBox.TunnelHost")

== The file

Parsed by hand: __an unknown key is refused__, and 'turnupProblems' collects
every refusal before anything is printed. The directive @config@ prints is
the file with every default written out and every relative path made
absolute from the file's own directory.

== What @run up@ of the turnup does, on the control machine

1. For each @kit@ peer, its key pair under @kits_dir\/PEER\/@ when it is not
   there yet ('kitPrivateKey', 'kitPublicKey'): @private.key@ is created
   0600 and exclusively, never overwritten; one that exists already must not
   be readable by group or others.
   With @edge.gcp@ (F7), the edge is made first ('gcpEdgeCall'): a reserved
   static address, two firewall rules and an instance through
   "SreBox.Gcp.VmProvision"; the address GCP picked goes into
   @kits_dir\/edge.address@ ('edgeAddressFile'), and steps 2 to 5 reach the
   edge there. The instance carries the label @salmon-tunnel=NAME@ and both
   rules the description @salmon:tunnel:NAME@ ('gcpOwnerLabel',
   'gcpOwnerMarker'): @run down@ deletes those three, and only when they
   carry that mark.
2. The edge call ('edgeCall'): a "Salmon.Builtin.Nodes.Deferred" node that
   reads the kits' public keys at @up@, builds the edge directive
   ("SreBox.TunnelEdge") with every public key inline, uploads this binary
   over ssh and runs it there under sudo. With @edge.microdns_upload@, a
   microdns binary from the control machine is uploaded first, beside this
   one ('microdnsUpload'), and the edge installs it under its state
   directory; without it, microdns must already be at @edge.microdns_bin@.
3. The edge's public key, read back once over ssh (@sudo wg show IFACE
   public-key@) into @kits_dir\/edge.pub@ ('edgePublicKeyReadback').
4. For each @kit@ peer, @join.json@ beside its keys ('joinFile', the shape
   of @rs\/fixtures\/join.json@): no secret is in it. A kit route's optional
   @local_port@ is the port the service listens on beside the kit when it is
   not the route's @port@ (the one the edge dials on the tunnel): its entry
   in @ports@ is then @{"port": P, "local_port": L}@
   (@rs\/fixtures\/join-remap.json@); without it, a bare number, as before.
5. For each @host@ peer, a pull-mode document under @hosts_dir\/PEER.json@
   ('hostDocumentFile'): the host's view of the hub ("SreBox.WireGuardMesh"),
   as a @spoke@ directive of this same binary, for the host's
   @salmon-tunnel run serve --follow@. With @hosts_signing_key@ (a JWK
   private key, as @salmon-fleet keygen@ writes), the document is a signed
   envelope ("Salmon.Actions.Follow.Signature") naming the peer as its
   label ('signHostDocument'), and the host verifies it before applying
   anything with @--follow-key PEER=KEY.pub@ ('verifyHostDocument' is that
   check); unset, it is unsigned, as before.
   A host peer with its own @ssh@ (host, port, user, identity, known hosts,
   as the edge's) is also reached directly ('hostCall'): @~\/tmp@ made over
   ssh, this binary uploaded there over rsync, then @sudo tmp\/salmon-tunnel
   run up@ with the same @spoke@ directive on its standard input. The
   @host-push@ seed does that for one host alone, from the keys a turnup
   left on the control machine ('hostPushOp').
6. For each route with @"probe": true@, a "Salmon.Builtin.Nodes.Readiness"
   wait for @https:\/\/NAME.DOMAIN\/@ to answer below 500 ('routeReadiness').

== What @run down@ does

With @edge.ssh@, the edge call uploads this binary again and runs the edge
directive's @run down@ there ('edgeTeardown'): routes, the proxy, the
peers, the interface, microdns and the serve unit go; the edge keeps its
WireGuard key and its ACME account ("SreBox.TunnelEdge".'Edge.keptOnDown').
With @edge.gcp@ the edge is not called: the instance is deleted, then its two
firewall rules, each only if it carries this tunnel's ownership mark
('gcpEdgeCall'); one without it is somebody else's and is left where it is.
The static address, the CA's key, its project metadata and the client key are
kept. A host peer with @ssh@ gets its spoke directive's @run down@ over ssh
('hostTeardown'), before the edge's: its link to the edge goes, its
interface, key and packages stay ('spokeOp'). Every
local file this graph writes is kept, and says so in its notes: the kits'
keys (an issued kit points at them), @join.json@, @edge.pub@ and the host
documents.

== Secrets

No secret is in the file, the directive, a @help@, a @notes@, an argv or a
failure text. A kit's private key is made by @wg genkey@ writing straight
into its 0600 file and is read only by @wg pubkey@ at @up@; public keys are
not secrets and are inline in the edge directive. @hosts_signing_key@ is read
at @up@ and @check@ only, refused when group or others may read it, and must
not be under @hosts_dir@ (what is published); the notes name its path only.
-}
module SreBox.TunnelTurnup (
    -- * The binary
    main,
    Seed (..),
    configure,
    program,
    Directive (..),

    -- * The file
    Tunnel (..),
    AcmeDecl (..),
    EdgeDecl (..),
    EdgeReach (..),
    SshDecl (..),
    GcpDecl (..),
    Peer (..),
    PeerKind (..),
    Route (..),
    parseTunnel,
    loadTunnel,
    withDefaults,
    turnupProblems,

    -- * Pure parts
    edgeSpecOf,
    edgeEndpoint,
    kitEndpoint,
    sshClientOpts,
    KitPaths (..),
    kitPaths,
    edgePublicKeyPath,
    edgeAddressPath,
    hostDocumentPath,
    gcpAddressOf,
    gcpFirewallsOf,
    gcpInstanceOf,
    gcpEdgeTag,
    gcpPublicAllow,
    gcpOwnerLabel,
    gcpOwnerMarker,
    gcpOwnedRefs,
    JoinDoc (..),
    joinDocOf,
    renderJoin,
    hostSpecOf,
    renderHostDocument,
    hostDocumentLabel,
    readHostsSigningKey,
    signHostDocument,
    verifyHostDocument,
    hostDocumentNotes,
    isWireGuardKey,
    looseMode,

    -- * Nodes
    turnupOp,
    kitIssueOp,
    kitRotateOp,
    kitPrivateKey,
    kitPublicKey,
    joinFile,
    edgePublicKeyReadback,
    edgeAddressFile,
    hostDocumentFile,
    routeReadiness,
    keptNote,
    edgeDownNote,
    sshEdgeCall,
    hostCall,
    hostCallNotes,
    sshHostCall,
    hostTeardown,
    hostPushOp,
    spokeOp,
    readHostSpec,
    microdnsUpload,
    microdnsRemotePath,
    edgeTeardown,
    InvalidTunnel (..),
) where

import Control.Exception (Exception, SomeException, bracketOnError, throwIO, try)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value, eitherDecode, object, withObject, withText, (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Map as Map
import Data.Aeson.Types (Object, Pair, Parser)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (isPrefixOf, nub, (\\))
import Data.Functor.Identity (runIdentity)
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import Data.Time.Clock (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.TLS as HTTPS
import qualified Network.HTTP.Types.Status as Status
import Numeric (showOct)
import Options.Applicative (command, fullDesc, header, helper, hsubparser, info, long, metavar, progDesc, strOption, (<**>), (<|>))
import qualified Options.Applicative as Opt
import Options.Generic (ParseRecord (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, makeAbsolute, removeFile, renameFile)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, takeDirectory, (</>))
import qualified System.FilePath as FilePath
import System.IO (Handle, IOMode (..), hClose, withFile)
import System.Posix.Files (fileMode, fileSize, getFileStatus)
import qualified System.Posix.Directory as Posix
import qualified System.Posix.IO as Posix
import System.Posix.Types (FileMode)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, readCreateProcessWithExitCode, waitForProcess)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Registry as Registry
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKeptTrack)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Deferred as Deferred
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import qualified Salmon.Builtin.Nodes.Keys as Keys
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import qualified Salmon.Builtin.Nodes.Rsync as Rsync
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..), Tracked (..), bindTracked, trackedGraph)
import Salmon.Reporter (ReporterM (..), contramap, reportPrint)

import qualified SreBox.Gcp.VmProvision as VmProvision
import SreBox.TunnelEdge (EdgeSpec (..), Spoke (..), SpokeRoute (..))
import qualified SreBox.TunnelEdge as Edge
import qualified SreBox.TunnelHost as Host
import SreBox.TunnelKitJoin (JoinDoc (..), forwardNote, isWireGuardKey, renderJoin)
import qualified SreBox.TunnelKitJoin as KitJoin
import qualified SreBox.WireGuardMesh as Mesh

-------------------------------------------------------------------------------
-- the binary

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "a self-hosted tunnel: a WireGuard edge with wildcard HTTPS, its host spokes and join kits, from one file"
                <> header "salmon-tunnel"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeedWith Serve.reportText reportPrint configure program cmd

-- | What an operator types after @config@.
data Seed
    = -- | @--file F@: the whole turnup
      SeedTurnup FilePath
    | -- | @kit-issue --file F --peer P@: one kit's key pair and @join.json@
      SeedKitIssue FilePath Text
    | -- | @kit-rotate --file F --peer P@: the key moved aside, a new pair issued
      SeedKitRotate FilePath Text
    | -- | @host-push --file F --peer P@: one host's spoke directive applied over ssh
      SeedHostPush FilePath Text
    | -- | @host-follow --peer P --registry R [--follow-key K] [--follow-base N] [--state-dir D]@,
      -- on the host: its document followed under systemd ("SreBox.TunnelHost")
      SeedHostFollow Text Text (Maybe FilePath) (Maybe Int) (Maybe FilePath)
    | -- | @kit-join --join F --key-file K [--name N] [--iface I] [--listen-port P]@,
      -- in the kit's network namespace: the salmon-binary kit ("SreBox.TunnelKitJoin")
      SeedKitJoin FilePath FilePath (Maybe Text) (Maybe Text) (Maybe Int)

instance ParseRecord Seed where
    parseRecord = (kits <|> turnup) <**> helper
      where
        file = strOption (long "file" <> metavar "PATH" <> Opt.help "the tunnel's declaration, as JSON")
        peer = strOption (long "peer" <> metavar "NAME" <> Opt.help "a peer of the declaration (a kit, or for host-push a host with ssh)")
        turnup = SeedTurnup <$> file
        kits =
            hsubparser
                ( command "kit-issue" (info (SeedKitIssue <$> file <*> peer) (progDesc "issue a kit's key pair (if absent) and write its join.json"))
                    <> command "kit-rotate" (info (SeedKitRotate <$> file <*> peer) (progDesc "move a kit's key aside and issue a new pair"))
                    <> command "host-push" (info (SeedHostPush <$> file <*> peer) (progDesc "apply one host's spoke directive over ssh, from the edge key and kit keys the turnup kept"))
                    <> command "host-follow" (info hostFollowSeed (progDesc "on a host: follow its spoke document under systemd (salmon-tunnel-host-PEER.service, run serve --follow); run down stops it and walks down the spoke it applied"))
                    <> command "kit-join" (info kitJoinSeed (progDesc "in a service's network namespace: join the tunnel with kernel WireGuard from a kit's join.json and key (the salmon-binary kit); needs NET_ADMIN"))
                )
        kitJoinSeed =
            SeedKitJoin
                <$> strOption (long "join" <> metavar "PATH" <> Opt.help "the kit's join.json, as kit-issue wrote it")
                <*> strOption (long "key-file" <> metavar "PATH" <> Opt.help "the kit's private key file (read by wg at run time, never by config)")
                <*> Opt.optional (strOption (long "name" <> metavar "NAME" <> Opt.help "the kit's name, for help and notes (default kit)"))
                <*> Opt.optional (strOption (long "iface" <> metavar "IFACE" <> Opt.help "the WireGuard interface (default wg-tun)"))
                <*> Opt.optional (Opt.option Opt.auto (long "listen-port" <> metavar "PORT" <> Opt.help "the interface's UDP port (default 51820)"))
        hostFollowSeed =
            SeedHostFollow
                <$> strOption (long "peer" <> metavar "NAME" <> Opt.help "this host's peer name in the turnup file: its document's label")
                <*> strOption (long "registry" <> metavar "REGISTRY" <> Opt.help "where its document is, as run serve --follow takes it (a directory: the turnup's hosts_dir, copied or mounted here)")
                <*> Opt.optional (strOption (long "follow-key" <> metavar "PATH" <> Opt.help "the public key (JWK) its document must be signed by: hosts_signing_key's .pub"))
                <*> Opt.optional (Opt.option Opt.auto (long "follow-base" <> metavar "SECONDS" <> Opt.help "the loop's base delay between two looks at the registry (its default: 30)"))
                <*> Opt.optional (strOption (long "state-dir" <> metavar "PATH" <> Opt.help "where the unit's binary, cache and socket live (default /var/lib/salmon-tunnel-host/PEER)"))

{- | What @run@ reads. The turnup and the kit seeds run on the control
machine; @edge@ is what the turnup sends to the edge, and @spoke@ is what a
host document carries to a host spoke.
-}
data Directive
    = DirTurnup Tunnel Self.SelfPath
    | DirKitIssue Tunnel Text
    | -- | the peer, its public key when @config@ ran (what is rotated away),
      -- and the stamp the old files are moved aside under
      DirKitRotate Tunnel Text Text Text
    | DirEdge EdgeSpec
    | DirSpoke Mesh.HostSpec
    | -- | one host peer (with @ssh@), reached as the turnup reaches it
      DirHostPush Tunnel Self.SelfPath Text
    | -- | on a host: its document followed under systemd ("SreBox.TunnelHost")
      DirHostFollow Host.HostFollow
    | -- | in a kit's network namespace: the salmon-binary kit ("SreBox.TunnelKitJoin")
      DirKitJoin KitJoin.KitJoin
    deriving (Eq, Show)

instance ToJSON Directive where
    toJSON = \case
        DirTurnup t self -> object ["turnup" .= object ["tunnel" .= t, "self" .= self]]
        DirKitIssue t p -> object ["kit_issue" .= object ["tunnel" .= t, "peer" .= p]]
        DirKitRotate t p prev stamp -> object ["kit_rotate" .= object ["tunnel" .= t, "peer" .= p, "previous_public_key" .= prev, "stamp" .= stamp]]
        DirEdge s -> object ["edge" .= s]
        DirSpoke h -> object ["spoke" .= h]
        DirHostPush t self p -> object ["host_push" .= object ["tunnel" .= t, "self" .= self, "peer" .= p]]
        DirHostFollow h -> object ["host_follow" .= h]
        DirKitJoin k -> object ["kit_join" .= k]

instance FromJSON Directive where
    parseJSON = withObject "salmon-tunnel directive" $ \o ->
        case KeyMap.toList o of
            [("turnup", v)] -> objectOf "turnup" ["tunnel", "self"] (\i -> DirTurnup <$> i .: "tunnel" <*> i .: "self") v
            [("kit_issue", v)] -> objectOf "kit_issue" ["tunnel", "peer"] (\i -> DirKitIssue <$> i .: "tunnel" <*> i .: "peer") v
            [("kit_rotate", v)] ->
                objectOf
                    "kit_rotate"
                    ["tunnel", "peer", "previous_public_key", "stamp"]
                    (\i -> DirKitRotate <$> i .: "tunnel" <*> i .: "peer" <*> i .: "previous_public_key" <*> i .: "stamp")
                    v
            [("edge", v)] -> DirEdge <$> parseJSON v
            [("spoke", v)] -> DirSpoke <$> parseJSON v
            [("host_push", v)] -> objectOf "host_push" ["tunnel", "self", "peer"] (\i -> DirHostPush <$> i .: "tunnel" <*> i .: "self" <*> i .: "peer") v
            [("host_follow", v)] -> DirHostFollow <$> parseJSON v
            [("kit_join", v)] -> DirKitJoin <$> parseJSON v
            _ -> fail "salmon-tunnel directive: exactly one of turnup, kit_issue, kit_rotate, edge, spoke, host_push, host_follow, kit_join"

program :: Track' Directive
program = packagesKeptTrack $ Track $ \case
    DirTurnup t self -> turnupOp self t
    DirKitIssue t p -> kitIssueOp t p
    DirKitRotate t p prev stamp -> kitRotateOp t p prev stamp
    DirEdge s -> Edge.edgeOp reportPrint Edge.debianBinaries s
    DirSpoke h -> spokeOp h
    DirHostPush t self p -> hostPushOp self t p
    DirHostFollow h -> Host.hostFollowOp spokeOp h
    DirKitJoin k -> KitJoin.kitJoinOp k

{- | The @spoke@ directive's graph: the mesh host ("SreBox.WireGuardMesh"),
with every Debian package node's @down@ a no-op ('Edge.packagesKept', as
on the edge). Only @down@ changes: help, notes and refs are the mesh's, so
a host already following its document re-applies nothing. Found by the
first @run down@ of a spoke over ssh ("Test.TunnelSshDeliverySpec"): it ran
@apt-get remove -q@ for @wireguard@, @iproute2@ and @nftables@ (which
failed only because apt asked for confirmation) and tried to remove the
directory holding the key the host keeps; a pull-mode host dropping its
document would have done the same under @serve@. What @run down@ removes
is the host's peers.

The key's directory used to be kept here too, by blanking the @down@ of
the mesh's @directory@ node. Since feature @4c2a80a0@ the mesh itself
keeps it ('Mesh.hostOp' gives @WG.privateKeyKept@, a @shared-directory@
node with no @down@), so there is nothing left to blank.
-}
spokeOp :: Mesh.HostSpec -> Op
spokeOp h = Edge.packagesKept (Mesh.hostOp reportPrint (Edge.debianBinaries.bin_mesh) h)

{- | Reads the file, refuses a declaration with anything wrong in it, and for
the kit seeds refuses a peer that is not a @kit@ peer of it.
-}
configure :: Configure IO Seed Directive
configure = Configure $ \case
    SeedTurnup path -> do
        t <- loaded path
        self <- Self.readSelfPath_linux
        pure (DirTurnup t self)
    SeedKitIssue path p -> do
        t <- loaded path
        _ <- kitPeer t p
        pure (DirKitIssue t p)
    SeedKitRotate path p -> do
        t <- loaded path
        _ <- kitPeer t p
        let paths = kitPaths t p
        present <- doesFileExist paths.kit_public_key
        unless present $
            throwIO (userError ("salmon-tunnel: " <> paths.kit_public_key <> " does not exist: nothing to rotate (kit-issue makes the first pair)"))
        prev <- Text.strip . Text.decodeUtf8With Text.lenientDecode <$> ByteString.readFile paths.kit_public_key
        unless (isWireGuardKey prev) $
            throwIO (userError ("salmon-tunnel: " <> paths.kit_public_key <> " does not hold a WireGuard public key"))
        stamp <- Text.pack . formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" <$> getCurrentTime
        pure (DirKitRotate t p prev stamp)
    SeedHostPush path p -> do
        t <- loaded path
        case [x | x <- t.tunnelPeers, x.peerName == p] of
            [x] | x.peerKind == HostPeer, isJust x.peerSsh -> pure ()
            [x] | x.peerKind == HostPeer -> throwIO (userError ("salmon-tunnel: host peer " <> Text.unpack p <> " has no ssh: the turnup cannot reach it (it follows its document under hosts_dir)"))
            [_] -> throwIO (userError ("salmon-tunnel: peer " <> Text.unpack p <> " is a kit, not a host"))
            _ -> throwIO (userError ("salmon-tunnel: no peer " <> Text.unpack p <> " in the declaration"))
        self <- Self.readSelfPath_linux
        pure (DirHostPush t self p)
    SeedHostFollow p registry key base stateDir -> do
        absKey <- traverse makeAbsolute key
        absState <- traverse makeAbsolute stateDir
        absRegistry <- case Registry.parseAddress registry of
            Right (Registry.Directory d) -> Text.pack <$> makeAbsolute d
            _ -> pure registry
        let h =
                (Host.hostFollow p absRegistry absKey)
                    { Host.follow_base_seconds = base
                    , Host.follow_state_dir = maybe (Host.defaultHostStateDir p) id absState
                    }
        case Host.hostFollowProblems h of
            [] -> pure ()
            ps -> throwIO (userError (Text.unpack ("salmon-tunnel: " <> Text.intercalate "; " ps)))
        -- a key the loop cannot load would only make the unit fail at start
        -- and a private key has no business on a host: the signing key stays on the control machine
        forM_ absKey $ \k -> do
            Signature.readPublicKeyFile k >>= \case
                Left why -> throwIO (userError ("salmon-tunnel: --follow-key " <> k <> ": " <> Text.unpack why))
                Right _ -> pure ()
            Signature.readPrivateKeyFile k >>= \case
                Right _ -> throwIO (userError ("salmon-tunnel: --follow-key " <> k <> " holds a private key: give its public half (the .pub beside it); the signing key stays on the control machine"))
                Left _ -> pure ()
        pure (DirHostFollow h)
    SeedKitJoin joinPath key name iface port -> do
        -- join.json holds no secret; the key is not read here (wg reads it at up)
        j <-
            either (\ps -> throwIO (userError (Text.unpack ("salmon-tunnel: " <> Text.pack joinPath <> ": " <> Text.intercalate "; " ps)))) pure
                . KitJoin.parseJoin
                =<< LByteString.readFile joinPath
        absKey <- makeAbsolute key
        let k0 = KitJoin.kitJoin absKey j
            k =
                k0
                    { KitJoin.kit_name = maybe k0.kit_name id name
                    , KitJoin.kit_iface = maybe k0.kit_iface id iface
                    , KitJoin.kit_listen_port = maybe k0.kit_listen_port id port
                    }
        case KitJoin.kitJoinProblems k of
            [] -> pure (DirKitJoin k)
            ps -> throwIO (userError (Text.unpack ("salmon-tunnel: " <> Text.intercalate "; " ps)))
  where
    loaded path = either (throwIO . userError . ("salmon-tunnel: " <>)) pure =<< loadTunnel path
    kitPeer t p = case [x | x <- t.tunnelPeers, x.peerName == p] of
        [x] | x.peerKind == KitPeer -> pure x
        [_] -> throwIO (userError ("salmon-tunnel: peer " <> Text.unpack p <> " is a host peer, not a kit"))
        _ -> throwIO (userError ("salmon-tunnel: no peer " <> Text.unpack p <> " in the declaration"))

-------------------------------------------------------------------------------
-- the file

data Tunnel = Tunnel
    { tunnelName :: Text
    -- ^ 1 to 12 lowercase letters or digits: names the interface and the nft table
    , tunnelDomain :: Text
    , tunnelAcme :: AcmeDecl
    , tunnelEdge :: EdgeDecl
    , tunnelSubnet :: Text
    , tunnelKitsDir :: FilePath
    -- ^ on the control machine: each kit's keys and @join.json@, and @edge.pub@
    , tunnelHostsDir :: FilePath
    -- ^ on the control machine: one pull-mode document per host peer
    , tunnelKeepalive :: Int
    -- ^ what a kit's @join.json@ carries unless the peer says otherwise; 0 is off
    , tunnelProbeSeconds :: Int
    -- ^ how long a route's probe waits
    , tunnelPeers :: [Peer]
    , tunnelHostsSigningKey :: Maybe FilePath
    -- ^ on the control machine: a JWK private key (@salmon-fleet keygen@)
    -- that signs every host document for its peer's label
    -- ('signHostDocument'). Unset, host documents are unsigned, as before.
    }
    deriving (Eq, Show)

data AcmeDecl = AcmeDecl
    { acmeDirectory :: Text
    , acmeEmail :: Text
    , acmeRenewDays :: Maybe Int
    -- ^ @renew_days@: how many days before expiry the edge renews its
    -- certificate ('EdgeSpec'.@edge_acme_renew_days@). Absent, 14
    -- ('Acme.defaultRenewalWindow'), and not written out.
    }
    deriving (Eq, Show)

data EdgeDecl = EdgeDecl
    { edgeReach :: EdgeReach
    , edgePublicAddress :: Maybe Text
    -- ^ written out by 'withDefaults' (the ssh host, when it is an IPv4 literal)
    , edgeWgPort :: Int
    , edgeAddress :: Text
    , edgeWgIface :: Maybe Text
    -- ^ written out by 'withDefaults': @wg-NAME@
    , edgeStateDir :: Maybe FilePath
    -- ^ on the edge; written out by 'withDefaults': @\/var\/lib\/salmon-tunnel\/NAME@
    , edgeMicrodnsBin :: FilePath
    -- ^ on the edge, already there; not used (nor written out) with
    -- 'edgeMicrodnsUpload'
    , edgeMicrodnsWebPort :: Int
    , edgeEndpointName :: Maybe Text
    -- ^ a DNS name for the edge, written into every @join.json@ instead of
    -- its address; the kit looks it up again while its session is stale
    -- (spec 7.6). Unset, @join.json@ carries the address, as before.
    , edgeMicrodnsUpload :: Maybe FilePath
    -- ^ a microdns binary on the control machine (anchored to the file's
    -- directory by 'loadTunnel'), which the turnup uploads to the edge's
    -- @~\/tmp\/microdns@ before the edge call, and the edge installs
    -- under its state directory ('Edge.microdnsInstallPath'). Unset, the
    -- binary must already be at 'edgeMicrodnsBin', as before.
    , edgeMicrodnsTcp :: Bool
    -- ^ DNS over TCP too ('Edge.edge_microdns_tcp'); it needs a microdns that
    -- knows @--dnsTcp@. Unset, UDP only, and not written out.
    }
    deriving (Eq, Show)

data EdgeReach
    = ReachSsh SshDecl
    | -- | a VM made for the edge (F7): a reserved static address, two
      -- firewall rules and an instance, through "SreBox.Gcp.VmProvision"
      ReachGcp GcpDecl
    deriving (Eq, Show)

{- | @edge.gcp@: where and how the edge's VM is made. The names (instance,
firewall rules, network tag) all derive from the tunnel's name
(@salmon-tunnel-NAME@); the address's is 'gcpAddressName'. Local paths
('gcpKeysDir') are on the control machine.
-}
data GcpDecl = GcpDecl
    { gcpProject :: Text
    , gcpZone :: Text
    -- ^ the address is reserved in this zone's region
    , gcpMachineType :: Text
    , gcpImage :: Maybe Text
    -- ^ exactly one of this and 'gcpImageFamily'
    , gcpImageFamily :: Maybe Text
    , gcpImageProject :: Maybe Text
    , gcpAddressName :: Maybe Text
    -- ^ written out by 'withDefaults': @salmon-tunnel-NAME@
    , gcpNetwork :: Text
    , gcpSubnet :: Maybe Text
    -- ^ written out by 'withDefaults': the network's name
    , gcpUser :: Text
    -- ^ the login the ssh CA's certificate names; created by the start-up script
    , gcpKeysDir :: FilePath
    -- ^ on the control machine: the ssh CA, the signed client key, its
    -- known-hosts file and the start-up script
    , gcpSshSourceRanges :: [Text]
    -- ^ who may reach the edge's sshd (tcp/22, for the hand-off): no default
    , gcpDiskGb :: Int
    }
    deriving (Eq, Show)

data SshDecl = SshDecl
    { sshHost :: Text
    , sshPort :: Int
    , sshUser :: Text
    , sshIdentity :: Maybe FilePath
    , sshKnownHosts :: Maybe FilePath
    }
    deriving (Eq, Show)

data PeerKind = HostPeer | KitPeer
    deriving (Eq, Show)

data Peer = Peer
    { peerName :: Text
    , peerKind :: PeerKind
    , peerAddress :: Text
    , peerPublicKey :: Maybe Text
    -- ^ a host's, collected out of band; a kit's is issued, never declared
    , peerKeepalive :: Maybe Int
    -- ^ this peer's override of 'tunnelKeepalive' (@0@: none), for a kit in
    -- its @join.json@ and for a host on its link to the edge
    , peerRoutes :: [Route]
    , peerSsh :: Maybe SshDecl
    -- ^ a host's: how the turnup reaches it to apply its @spoke@ directive
    -- itself ('hostCall'), as it reaches the edge. Unset, the host follows
    -- its pull-mode document only, as before. Refused on a kit.
    }
    deriving (Eq, Show)

data Route = Route
    { routeLabel :: Text
    , routePort :: Int
    , routeProbe :: Bool
    -- ^ wait for @https:\/\/LABEL.DOMAIN\/@ at the end of @run up@
    , routeLocalPort :: Maybe Int
    -- ^ a kit's: the port the service listens on beside the kit, when it
    -- is not 'routePort' (the kit forwards tunnel port 'routePort' to
    -- @127.0.0.1:LOCAL@); refused on a host's route
    }
    deriving (Eq, Show)

-- | An object with these keys and no other (a misspelt key is a setting silently not applied).
objectOf :: String -> [Text] -> (Object -> Parser a) -> Value -> Parser a
objectOf what allowed f = withObject what $ \o ->
    case map Key.toText (KeyMap.keys o) \\ allowed of
        [] -> f o
        unknown -> fail (what <> ": unknown key " <> Text.unpack (Text.intercalate ", " unknown))

objectWith :: [Maybe Pair] -> Value
objectWith = object . catMaybes

always :: (ToJSON v) => Text -> v -> Maybe Pair
always k v = Just (Key.fromText k .= v)

whenSet :: (ToJSON v) => Text -> Maybe v -> Maybe Pair
whenSet k = fmap (Key.fromText k .=)

instance FromJSON Tunnel where
    parseJSON =
        objectOf "tunnel" ["name", "domain", "acme", "edge", "subnet", "kits_dir", "hosts_dir", "keepalive_seconds", "probe_seconds", "peers", "hosts_signing_key"] $ \o ->
            Tunnel
                <$> o .: "name"
                <*> o .: "domain"
                <*> o .: "acme"
                <*> o .: "edge"
                <*> o .:? "subnet" .!= "10.77.0.0/24"
                <*> o .:? "kits_dir" .!= "kits"
                <*> o .:? "hosts_dir" .!= "hosts"
                <*> o .:? "keepalive_seconds" .!= 25
                <*> o .:? "probe_seconds" .!= 60
                <*> o .:? "peers" .!= []
                <*> o .:? "hosts_signing_key"

instance ToJSON Tunnel where
    toJSON t =
        objectWith
            [ always "name" t.tunnelName
            , always "domain" t.tunnelDomain
            , always "acme" t.tunnelAcme
            , always "edge" t.tunnelEdge
            , always "subnet" t.tunnelSubnet
            , always "kits_dir" t.tunnelKitsDir
            , always "hosts_dir" t.tunnelHostsDir
            , always "keepalive_seconds" t.tunnelKeepalive
            , always "probe_seconds" t.tunnelProbeSeconds
            , always "peers" t.tunnelPeers
            , whenSet "hosts_signing_key" t.tunnelHostsSigningKey
            ]

instance FromJSON AcmeDecl where
    parseJSON =
        objectOf "acme" ["directory", "email", "renew_days"] $ \o ->
            AcmeDecl
                <$> o .:? "directory" .!= "https://acme-v02.api.letsencrypt.org/directory"
                <*> o .: "email"
                <*> o .:? "renew_days"

instance ToJSON AcmeDecl where
    toJSON a =
        objectWith
            [ always "directory" a.acmeDirectory
            , always "email" a.acmeEmail
            , whenSet "renew_days" a.acmeRenewDays
            ]

instance FromJSON EdgeDecl where
    parseJSON =
        objectOf "edge" ["ssh", "gcp", "public_address", "wg_port", "address", "wg_iface", "state_dir", "microdns_bin", "microdns_upload", "microdns_web_port", "microdns_tcp", "endpoint_name"] $ \o -> do
            ssh <- o .:? "ssh" :: Parser (Maybe Value)
            gcp <- o .:? "gcp" :: Parser (Maybe Value)
            reach <- case (ssh, gcp) of
                (Just _, Nothing) -> ReachSsh <$> o .: "ssh"
                (Nothing, Just _) -> ReachGcp <$> o .: "gcp"
                _ -> fail "edge: exactly one of ssh (an existing box) and gcp (a VM made for it)"
            bin <- o .:? "microdns_bin" :: Parser (Maybe FilePath)
            upload <- o .:? "microdns_upload" :: Parser (Maybe FilePath)
            case (bin, upload) of
                (Just _, Just _) -> fail "edge: microdns_bin names a binary already on the edge, microdns_upload one the turnup uploads: not both"
                (_, Just "") -> fail "edge: microdns_upload is empty"
                _ -> pure ()
            EdgeDecl reach
                <$> o .:? "public_address"
                <*> o .:? "wg_port" .!= 51820
                <*> o .:? "address" .!= "10.77.0.1"
                <*> o .:? "wg_iface"
                <*> o .:? "state_dir"
                <*> pure (maybe "/usr/local/bin/microdns" id bin)
                <*> o .:? "microdns_web_port" .!= 8053
                <*> o .:? "endpoint_name"
                <*> pure upload
                <*> o .:? "microdns_tcp" .!= False

instance ToJSON EdgeDecl where
    toJSON e =
        objectWith
            [ case e.edgeReach of
                ReachSsh s -> always "ssh" s
                ReachGcp g -> always "gcp" g
            , whenSet "public_address" e.edgePublicAddress
            , always "wg_port" e.edgeWgPort
            , always "address" e.edgeAddress
            , whenSet "wg_iface" e.edgeWgIface
            , whenSet "state_dir" e.edgeStateDir
            , -- with an upload, the binary is the edge's own copy: microdns_bin is not used
              if isJust e.edgeMicrodnsUpload then Nothing else always "microdns_bin" e.edgeMicrodnsBin
            , whenSet "microdns_upload" e.edgeMicrodnsUpload
            , whenSet "microdns_tcp" (if e.edgeMicrodnsTcp then Just True else Nothing)
            , always "microdns_web_port" e.edgeMicrodnsWebPort
            , whenSet "endpoint_name" e.edgeEndpointName
            ]

instance FromJSON SshDecl where
    parseJSON =
        objectOf "ssh" ["host", "port", "user", "identity", "known_hosts"] $ \o ->
            SshDecl
                <$> o .: "host"
                <*> o .:? "port" .!= 22
                <*> o .: "user"
                <*> o .:? "identity"
                <*> o .:? "known_hosts"

instance ToJSON SshDecl where
    toJSON s =
        objectWith
            [ always "host" s.sshHost
            , always "port" s.sshPort
            , always "user" s.sshUser
            , whenSet "identity" s.sshIdentity
            , whenSet "known_hosts" s.sshKnownHosts
            ]

instance FromJSON GcpDecl where
    parseJSON =
        objectOf
            "gcp"
            ["project", "zone", "machine_type", "image", "image_family", "image_project", "address_name", "network", "subnet", "user", "keys_dir", "ssh_source_ranges", "disk_gb"]
            $ \o ->
                GcpDecl
                    <$> o .: "project"
                    <*> o .: "zone"
                    <*> o .:? "machine_type" .!= "e2-small"
                    <*> o .:? "image"
                    <*> o .:? "image_family"
                    <*> o .:? "image_project"
                    <*> o .:? "address_name"
                    <*> o .:? "network" .!= "default"
                    <*> o .:? "subnet"
                    <*> o .:? "user" .!= "salmon"
                    <*> o .:? "keys_dir" .!= "gcp"
                    <*> o .:? "ssh_source_ranges" .!= []
                    <*> o .:? "disk_gb" .!= 10

instance ToJSON GcpDecl where
    toJSON g =
        objectWith
            [ always "project" g.gcpProject
            , always "zone" g.gcpZone
            , always "machine_type" g.gcpMachineType
            , whenSet "image" g.gcpImage
            , whenSet "image_family" g.gcpImageFamily
            , whenSet "image_project" g.gcpImageProject
            , whenSet "address_name" g.gcpAddressName
            , always "network" g.gcpNetwork
            , whenSet "subnet" g.gcpSubnet
            , always "user" g.gcpUser
            , always "keys_dir" g.gcpKeysDir
            , always "ssh_source_ranges" g.gcpSshSourceRanges
            , always "disk_gb" g.gcpDiskGb
            ]

instance FromJSON PeerKind where
    parseJSON = withText "peer kind" $ \case
        "host" -> pure HostPeer
        "kit" -> pure KitPeer
        other -> fail ("peer kind: host or kit, not " <> Text.unpack other)

instance ToJSON PeerKind where
    toJSON = \case
        HostPeer -> "host"
        KitPeer -> "kit"

instance FromJSON Peer where
    parseJSON =
        objectOf "peer" ["name", "kind", "address", "public_key", "keepalive_seconds", "routes", "ssh"] $ \o ->
            Peer
                <$> o .: "name"
                <*> o .: "kind"
                <*> o .: "address"
                <*> o .:? "public_key"
                <*> o .:? "keepalive_seconds"
                <*> o .:? "routes" .!= []
                <*> o .:? "ssh"

instance ToJSON Peer where
    toJSON p =
        objectWith
            [ always "name" p.peerName
            , always "kind" p.peerKind
            , always "address" p.peerAddress
            , whenSet "public_key" p.peerPublicKey
            , whenSet "keepalive_seconds" p.peerKeepalive
            , always "routes" p.peerRoutes
            , whenSet "ssh" p.peerSsh
            ]

instance FromJSON Route where
    parseJSON =
        objectOf "route" ["name", "port", "probe", "local_port"] $ \o ->
            Route <$> o .: "name" <*> o .: "port" <*> o .:? "probe" .!= False <*> o .:? "local_port"

-- | @local_port@ only when set: a route without it renders as it did.
instance ToJSON Route where
    toJSON r = objectWith [always "name" r.routeLabel, always "port" r.routePort, always "probe" r.routeProbe, whenSet "local_port" r.routeLocalPort]

-- | The declaration in some JSON, defaults not yet written out.
parseTunnel :: LByteString.ByteString -> Either String Tunnel
parseTunnel = eitherDecode

{- | The defaults that depend on other fields: the edge's public address
(the ssh host, when it is an IPv4 literal), its interface (@wg-NAME@) and
its state directory (@\/var\/lib\/salmon-tunnel\/NAME@).
-}
withDefaults :: Tunnel -> Tunnel
withDefaults t = t{tunnelEdge = e{edgeReach = reach, edgePublicAddress = addr, edgeWgIface = iface, edgeStateDir = state}}
  where
    e = t.tunnelEdge
    reach = case e.edgeReach of
        ReachSsh s -> ReachSsh s
        ReachGcp g ->
            ReachGcp
                g
                    { gcpAddressName = Just (maybe (gcpBaseName t) id g.gcpAddressName)
                    , gcpSubnet = Just (maybe g.gcpNetwork id g.gcpSubnet)
                    }
    probe = Edge.edgeSpec t.tunnelName "" "" ""
    addr = case (e.edgePublicAddress, e.edgeReach) of
        (Just a, _) -> Just a
        (Nothing, ReachSsh s) | isJust (Mesh.parseIpv4 s.sshHost) -> Just s.sshHost
        _ -> Nothing
    iface = Just (maybe probe.edge_wg_iface id e.edgeWgIface)
    state = Just (maybe probe.edge_state_dir id e.edgeStateDir)

{- | The file, with its defaults written out and its local paths made
absolute from the file's directory, or every refusal.
-}
loadTunnel :: FilePath -> IO (Either String Tunnel)
loadTunnel path = do
    bytes <- LByteString.readFile path
    home <- takeDirectory <$> makeAbsolute path
    pure $ do
        t <- anchored home . withDefaults <$> parseTunnel bytes
        case turnupProblems t of
            [] -> Right t
            ps -> Left (Text.unpack (Text.intercalate "; " ps))
  where
    anchored home t =
        t
            { tunnelKitsDir = anchor home t.tunnelKitsDir
            , tunnelHostsDir = anchor home t.tunnelHostsDir
            , tunnelHostsSigningKey = anchor home <$> t.tunnelHostsSigningKey
            , tunnelPeers = [p{peerSsh = sshAnchored <$> p.peerSsh} | p <- t.tunnelPeers]
            , tunnelEdge = case t.tunnelEdge.edgeReach of
                ReachSsh s -> edgeAnchored{edgeReach = ReachSsh (sshAnchored s)}
                ReachGcp g -> edgeAnchored{edgeReach = ReachGcp g{gcpKeysDir = anchor home g.gcpKeysDir}}
            }
      where
        edgeAnchored = t.tunnelEdge{edgeMicrodnsUpload = anchor home <$> t.tunnelEdge.edgeMicrodnsUpload}
        sshAnchored s = s{sshIdentity = anchor home <$> s.sshIdentity, sshKnownHosts = anchor home <$> s.sshKnownHosts}
    anchor home f = if isAbsolute f then f else home </> f

-------------------------------------------------------------------------------
-- pure parts

kitPeers, hostPeers :: Tunnel -> [Peer]
kitPeers t = [p | p <- t.tunnelPeers, p.peerKind == KitPeer]
hostPeers t = [p | p <- t.tunnelPeers, p.peerKind == HostPeer]

-- | @HOST:PORT@ of the edge's WireGuard listener ('Nothing' without a public address).
edgeEndpoint :: Tunnel -> Maybe Text
edgeEndpoint t = (\a -> a <> ":" <> tshow t.tunnelEdge.edgeWgPort) <$> t.tunnelEdge.edgePublicAddress

{- | What a spoke dials: @edge.endpoint_name@ with the WireGuard port when
it is set, else 'edgeEndpoint'. A kit's @join.json@ carries it and the kit
follows the name (spec 7.6); a host spoke's link to the edge carries it with
'Mesh.peer_follow_endpoint' (see 'hostSpecOf'), since kernel WireGuard looks
a name up only when it is set.
-}
kitEndpoint :: Tunnel -> Maybe Text
kitEndpoint t = case t.tunnelEdge.edgeEndpointName of
    Just n -> Just (n <> ":" <> tshow t.tunnelEdge.edgeWgPort)
    Nothing -> edgeEndpoint t

{- | The edge directive, given each kit's public key by peer name (a kit
with none gets an empty key, which the mesh then refuses as shared when
there are two: only 'turnupProblems' calls it without the keys).
-}
edgeSpecOf :: Tunnel -> [(Text, Text)] -> EdgeSpec
edgeSpecOf t kitKeys =
    base
        { edge_wg_iface = maybe ("wg-" <> t.tunnelName) id e.edgeWgIface
        , edge_wg_port = e.edgeWgPort
        , edge_address = e.edgeAddress
        , edge_subnet = t.tunnelSubnet
        , edge_microdns_bin = case e.edgeMicrodnsUpload of
            Nothing -> e.edgeMicrodnsBin
            Just _ -> Edge.microdnsInstallPath base
        , edge_microdns_upload = microdnsRemotePath <$ e.edgeMicrodnsUpload
        , edge_microdns_web_port = e.edgeMicrodnsWebPort
        , edge_microdns_tcp = if e.edgeMicrodnsTcp then Just True else Nothing
        , edge_acme_directory = t.tunnelAcme.acmeDirectory
        , edge_acme_renew_days = t.tunnelAcme.acmeRenewDays
        , edge_spokes = spoke <$> t.tunnelPeers
        , -- F10: the edge keeps itself running under @run serve@ (reboots, renewal)
          edge_serve = Just Edge.ServeInstall
        }
  where
    e = t.tunnelEdge
    base =
        (Edge.edgeSpec t.tunnelName t.tunnelDomain (maybe "" id e.edgePublicAddress) t.tunnelAcme.acmeEmail)
            { edge_state_dir = maybe ("/var/lib/salmon-tunnel" </> Text.unpack t.tunnelName) id e.edgeStateDir
            }
    spoke p =
        Spoke
            { spoke_name = p.peerName
            , spoke_address = p.peerAddress
            , spoke_public_key = case p.peerKind of
                HostPeer -> maybe "" id p.peerPublicKey
                KitPeer -> maybe "" id (lookup p.peerName kitKeys)
            , spoke_routes = [SpokeRoute r.routeLabel r.routePort | r <- p.peerRoutes]
            }

-- | The ssh options for the edge: identity, known hosts, and a port only when it is not 22.
sshClientOpts :: SshDecl -> Ssh.ClientOpts
sshClientOpts s =
    Ssh.noClientOpts
        { Ssh.optIdentity = s.sshIdentity
        , Ssh.optKnownHosts = s.sshKnownHosts
        , Ssh.optExtra = [("Port", show s.sshPort) | s.sshPort /= 22]
        }

-- | Where a kit's files are, on the control machine.
data KitPaths = KitPaths
    { kit_dir :: FilePath
    , kit_private_key :: FilePath
    , kit_public_key :: FilePath
    , kit_join :: FilePath
    }
    deriving (Eq, Show)

kitPaths :: Tunnel -> Text -> KitPaths
kitPaths t p =
    KitPaths
        { kit_dir = d
        , kit_private_key = d </> "private.key"
        , kit_public_key = d </> "public.key"
        , kit_join = d </> "join.json"
        }
  where
    d = t.tunnelKitsDir </> Text.unpack p

-- | The edge's public key, read back once (a peer name never has a dot).
edgePublicKeyPath :: Tunnel -> FilePath
edgePublicKeyPath t = t.tunnelKitsDir </> "edge.pub"

{- | With @edge.gcp@, the reserved address GCP picked, read once the
address is there (a peer name never has a dot). It is also the address the
operator's glue record points at.
-}
edgeAddressPath :: Tunnel -> FilePath
edgeAddressPath t = t.tunnelKitsDir </> "edge.address"

-- | @salmon-tunnel-NAME@: the instance, the default address, the firewall rules' prefix and the network tag.
gcpBaseName :: Tunnel -> Text
gcpBaseName t = "salmon-tunnel-" <> t.tunnelName

-- | The network tag both firewall rules target and only the edge's instance carries.
gcpEdgeTag :: Tunnel -> Text
gcpEdgeTag = gcpBaseName

-- | The zone's region: @europe-west1-b@ is in @europe-west1@.
gcpRegion :: GcpDecl -> Text
gcpRegion g = Text.intercalate "-" (dropLast (Text.splitOn "-" g.gcpZone))
  where
    dropLast xs = take (length xs - 1) xs

-- | The reserved static address. Kept by @run down@: the delegation's glue record points at it.
gcpAddressOf :: Tunnel -> GcpDecl -> Compute.Address
gcpAddressOf t g =
    Compute.Address
        (maybe (gcpBaseName t) id g.gcpAddressName)
        (Core.Project g.gcpProject)
        (Core.Region (gcpRegion g))
        Compute.ExternalAddress

{- | What the public rule opens, and nothing more (spec 4.1): the WireGuard
port over UDP, DNS over UDP and TCP, HTTP and HTTPS. microdns's web port is
not in it (the edge's nft chain drops it as well).
-}
gcpPublicAllow :: Tunnel -> Text
gcpPublicAllow t = "udp:" <> tshow t.tunnelEdge.edgeWgPort <> ",udp:53,tcp:53,tcp:80,tcp:443"

{- | The two ingress rules, both on the edge's tag only: @-public@ from
anywhere (browsers, resolvers and spokes are anywhere) for 'gcpPublicAllow',
and @-ssh@ for tcp/22 from 'gcpSshSourceRanges' only, which the hand-off and
the public key's read-back need.
-}
gcpFirewallsOf :: Tunnel -> GcpDecl -> [Compute.FirewallRule]
gcpFirewallsOf t g =
    [ rule "-public" (gcpPublicAllow t) ["0.0.0.0/0"]
    , rule "-ssh" "tcp:22" g.gcpSshSourceRanges
    ]
  where
    rule suffix allow ranges =
        Compute.FirewallRule
            { Compute.firewallName = gcpBaseName t <> suffix
            , Compute.firewallProject = Core.Project g.gcpProject
            , Compute.firewallNetwork = g.gcpNetwork
            , Compute.firewallAllow = allow
            , Compute.firewallSourceRanges = ranges
            , Compute.firewallTargetTags = [gcpEdgeTag t]
            , Compute.firewallOwner = Just (gcpOwnerMarker t)
            }

{- | The label the edge's instance is created with, and without which
@run down@ does not delete an instance of its name: @salmon-tunnel=NAME@
(the name is a GCP name, so a label value: 'gcpProblems').
-}
gcpOwnerLabel :: Tunnel -> Core.OwnerLabel
gcpOwnerLabel t = Core.OwnerLabel{Core.ownerKey = "salmon-tunnel", Core.ownerValue = t.tunnelName}

{- | The description both firewall rules are created with (GCP firewall
rules have no labels), and without which @run down@ does not delete a rule
of their names: @salmon:tunnel:NAME@, as @salmon:lb:NAME@ marks a balancer's.
-}
gcpOwnerMarker :: Tunnel -> Text
gcpOwnerMarker t = "salmon:tunnel:" <> t.tunnelName

{- | The nodes of the GCP edge whose @down@ is kept: the instance and the two
rules, each guarded by its mark. Every other node of 'gcpEdgeCall''s
sub-graph has its @down@ removed.
-}
gcpOwnedRefs :: Tunnel -> GcpDecl -> [Ref]
gcpOwnedRefs t g = Compute.instanceRef (gcpInstanceOf t g) : map Compute.firewallRuleRef (gcpFirewallsOf t g)

-- | The local file the instance's @startup-script@ metadata is read from.
gcpStartupScriptPath :: GcpDecl -> FilePath
gcpStartupScriptPath g = g.gcpKeysDir </> "startup-script.sh"

gcpCaKey, gcpClientKey :: GcpDecl -> Keys.SSHKeyPair
gcpCaKey g = Keys.SSHKeyPair Keys.ED25519 g.gcpKeysDir "ca"
gcpClientKey g = Keys.SSHKeyPair Keys.ED25519 g.gcpKeysDir "client"

-- | How the control machine reaches the GCP edge: the CA-signed client key, and a known-hosts file beside it (as "SreBox.Gcp.VmProvision" does).
gcpClientOpts :: GcpDecl -> Ssh.ClientOpts
gcpClientOpts g =
    Ssh.noClientOpts
        { Ssh.optIdentity = Just (Keys.privateKeyPath (gcpClientKey g))
        , Ssh.optKnownHosts = Just (g.gcpKeysDir </> "known_hosts")
        }

{- | The edge's instance: on the reserved address, carrying the edge's tag
and 'gcpOwnerLabel', its sshd made to trust the CA by the start-up script.
No service account choice, scopes, run limit or resize permission: each
renders nothing.
-}
gcpInstanceOf :: Tunnel -> GcpDecl -> Compute.Instance
gcpInstanceOf t g =
    VmProvision.withStartupScriptFile (gcpStartupScriptPath g) $
        Compute.Instance
            { Compute.instanceName = gcpBaseName t
            , Compute.instancePower = Compute.PoweredOn
            , Compute.instanceProject = Core.Project g.gcpProject
            , Compute.instanceZone = Core.Zone g.gcpZone
            , Compute.instanceMachineType = Compute.Custom g.gcpMachineType
            , Compute.instanceBootDisk =
                Compute.BootDisk
                    { Compute.bootDiskSizeGb = g.gcpDiskGb
                    , Compute.bootDiskImage = g.gcpImage
                    , Compute.bootDiskImageFamily = g.gcpImageFamily
                    , Compute.bootDiskImageProject = g.gcpImageProject
                    }
            , Compute.instanceNetwork = g.gcpNetwork
            , Compute.instanceSubnet = maybe g.gcpNetwork id g.gcpSubnet
            , Compute.instanceServiceAccount = Nothing
            , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
            , Compute.instanceMetadataFiles = Map.empty
            , Compute.instanceExternalAddress = Compute.ReservedExternal (gcpAddressOf t g).addressName
            , Compute.instanceInternalAddress = Compute.EphemeralInternal
            , Compute.instanceTags = [gcpEdgeTag t]
            , Compute.instanceScopes = Compute.DefaultScopes
            , Compute.instanceScopeChange = Compute.RefuseScopeChange
            , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
            , Compute.instanceRunLimit = Compute.NoRunLimit
            , Compute.instanceOwner = Just (gcpOwnerLabel t)
            , Compute.instanceGpu = Compute.NoGpu
            , Compute.instanceTermination = Compute.defaultTermination
            }

{- | The tunnel with the edge's public address filled in: as declared with
@edge.ssh@, read from 'edgeAddressPath' with @edge.gcp@ (written by
'edgeAddressFile' once the address is reserved).
-}
resolvedTunnel :: Tunnel -> IO (Either Text Tunnel)
resolvedTunnel t = case t.tunnelEdge.edgeReach of
    ReachSsh _ -> pure (Right t)
    ReachGcp _ -> do
        present <- doesFileExist (edgeAddressPath t)
        ip <- if present then Text.strip . Text.decodeUtf8With Text.lenientDecode <$> ByteString.readFile (edgeAddressPath t) else pure ""
        pure $
            if isJust (Mesh.parseIpv4 ip)
                then Right (withPublicAddress ip t)
                else Left ("the edge's reserved address is not read yet (" <> Text.pack (edgeAddressPath t) <> ")")

withPublicAddress :: Text -> Tunnel -> Tunnel
withPublicAddress ip t = t{tunnelEdge = t.tunnelEdge{edgePublicAddress = Just ip}}

-- | The edge's ssh login, host and options, for the public key's read-back.
edgeSshTarget :: Tunnel -> IO (Either Text (Text, Text, Ssh.ClientOpts))
edgeSshTarget t = case t.tunnelEdge.edgeReach of
    ReachSsh s -> pure (Right (s.sshUser, s.sshHost, sshClientOpts s))
    ReachGcp g -> fmap (\r -> (g.gcpUser, maybe "" id r.tunnelEdge.edgePublicAddress, gcpClientOpts g)) <$> resolvedTunnel t

hostDocumentPath :: Tunnel -> Text -> FilePath
hostDocumentPath t p = t.tunnelHostsDir </> (Text.unpack p <> ".json")

joinDocOf :: Tunnel -> Peer -> Text -> JoinDoc
joinDocOf t p edgeKey =
    JoinDoc
        { join_endpoint = maybe "" id (kitEndpoint t)
        , join_edge_public_key = edgeKey
        , join_address = p.peerAddress
        , join_subnet = t.tunnelSubnet
        , join_keepalive = keepaliveOf t p
        , join_ports = nub [(r.routePort, maybe r.routePort id r.routeLocalPort) | r <- p.peerRoutes]
        }


{- | A host peer's view of the hub, given the edge's and the kits' public
keys: what its pull-mode document carries. Its link to the edge keeps alive
every 'keepaliveOf' seconds (spec 6.1): only the host's own mesh peer
carries it ('Mesh.peer_keepalive'), so the edge directive and the edge's view
are the same whatever the keepalive.

With @edge.endpoint_name@, the host's link to the edge dials the name
('kitEndpoint') and follows it ('Mesh.peer_follow_endpoint': looked up again
while the session is stale, spec 7.9). Only the host's view of the edge
peer changes; the edge directive and the edge's own view are the same.
Unset, the document is what it was.
-}
hostSpecOf :: Tunnel -> Text -> [(Text, Text)] -> Text -> Either [Text] Mesh.HostSpec
hostSpecOf t edgeKey kitKeys p =
    either (Left . fmap Mesh.renderError) Right (Mesh.genHost seed p)
  where
    seed0 = Edge.meshSeedFor edgeKey (edgeSpecOf t kitKeys)
    seed = seed0{Mesh.mesh_peers = [withFollow (withKeepalive d) | d <- seed0.mesh_peers]}
    withKeepalive d = case [x | x <- hostPeers t, x.peerName == d.peer_name] of
        (x : _) -> d{Mesh.peer_keepalive = Just (keepaliveOf t x)}
        [] -> d
    withFollow d = case t.tunnelEdge.edgeEndpointName of
        Just _
            | d.peer_name == Edge.edgePeerName ->
                d{Mesh.peer_endpoint = kitEndpoint t, Mesh.peer_follow_endpoint = Just True}
        _ -> d

{- | A peer's keepalive: its own @keepalive_seconds@, else the file's
(default 25, which is what the mesh sets on its own; @0@ turns it off).
-}
keepaliveOf :: Tunnel -> Peer -> Int
keepaliveOf t p = maybe t.tunnelKeepalive id p.peerKeepalive

-- | The host's pull-mode document: one inline @spoke@ directive.
renderHostDocument :: Tunnel -> Mesh.HostSpec -> LByteString.ByteString
renderHostDocument t h =
    Aeson.encode
        Follow.Document
            { Follow.docId = "salmon-tunnel " <> t.tunnelName <> " " <> h.host_name
            , Follow.docSeeds = [Follow.SeedDirective (toJSON (DirSpoke h))]
            , Follow.docPublished = Nothing
            }

{- | The label a host's document is signed for and followed under: the
peer's name, so that @hosts_dir\/PEER.json@ is that label's address in a
directory registry (@--follow hosts_dir --label PEER@).
-}
hostDocumentLabel :: Text -> Either Text Follow.Label
hostDocumentLabel = Follow.mkLabel

{- | @hosts_signing_key@, read at @up@ or @check@: the key, or why it cannot
be used. A key group or others may read is refused, as a kit's is, and so
is one that cannot sign what a host verifies ('Signature.signingAlgorithm':
a symmetric key, an RSA key under 2048 bits, a key-agreement key). Ed25519,
ECDSA and RSA keys are used as they are. No byte of the file is in a reason ('Signature.readPrivateKeyFile''s parse errors
may quote what they could not parse, so they are not passed on).
-}
readHostsSigningKey :: FilePath -> IO (Either Text Signature.PrivateKey)
readHostsSigningKey path = do
    present <- doesFileExist path
    if not present
        then pure (Left (Text.pack path <> " does not exist (salmon-fleet keygen --out " <> Text.pack path <> " writes a pair)"))
        else do
            m <- fileMode <$> getFileStatus path
            if looseMode m
                then pure (Left (Text.pack (path <> " has mode " <> showOct (m .&. 0o777) "" <> ": group or others may read the signing key; chmod 600 it")))
                else either (const (Left (Text.pack path <> " is not a JWK private key (salmon-fleet keygen writes one)"))) usable <$> Signature.readPrivateKeyFile path
  where
    -- an Ed25519, ECDSA (P-256, P-384, P-521) or RSA (2048 bits and up) key
    -- signs what the host verifies; an HMAC key would sign documents no
    -- host can verify, so it is refused here rather than at every pass
    usable k = case Signature.signingAlgorithm k of
        Right _ -> Right k
        Left why -> Left (Text.pack path <> " cannot sign host documents: " <> why <> " (salmon-fleet keygen --alg ed25519|p256|p384|p521|rsa2048|rsa3072|rsa4096 writes one that can)")

{- | A host document in a signed envelope ("Salmon.Actions.Follow.Signature"),
for the peer's label ('hostDocumentLabel'): the @label@ member is inside
what is signed, so the document is refused at any other address.
-}
signHostDocument :: Signature.PrivateKey -> Text -> LByteString.ByteString -> IO (Either Text LByteString.ByteString)
signHostDocument key peer doc = case hostDocumentLabel peer of
    Left why -> pure (Left why)
    Right lbl -> Signature.signDocumentFor key (Just lbl) doc

{- | What the host's @run serve --follow ... --follow-key PEER=KEY.pub@
does with what it fetched for label @PEER@: the inner document (canonical
bytes) when a signature by the key verifies and the document names that
label, else why not.
-}
verifyHostDocument :: Signature.PublicKey -> Text -> LByteString.ByteString -> Either Text LByteString.ByteString
verifyHostDocument pub peer bytes = do
    lbl <- hostDocumentLabel peer
    Signature.verifyEnvelopeFor Signature.RefuseUnlabelled [Signature.trustsOnly lbl pub] lbl bytes

{- | The host document node's notes. Unsigned, what they always were; signed,
the label, where the key is, and what the host runs to verify it (paths,
never key material).
-}
hostDocumentNotes :: Tunnel -> Text -> [Text]
hostDocumentNotes t name =
    signing
        <> [ "the host dials the edge at " <> e <> " and looks the name up again while its session is stale"
           | Just _ <- [t.tunnelEdge.edgeEndpointName]
           , Just e <- [kitEndpoint t]
           ]
        <> [keptNote]
  where
    signing = case t.tunnelHostsSigningKey of
        Nothing -> ["a pull-mode document with one spoke directive, for salmon-tunnel run serve --follow on the host; not signed here"]
        Just k ->
            [ "a pull-mode document with one spoke directive, signed for label " <> name <> " with the key at " <> Text.pack k
            , "on the host: salmon-tunnel run serve --follow REGISTRY --label " <> name <> " --follow-key " <> name <> "=" <> Text.pack k <> ".pub"
            ]

-- | Group or other may read or write the file.
looseMode :: FileMode -> Bool
looseMode m = m .&. 0o077 /= 0

-------------------------------------------------------------------------------
-- validation

{- | Every refusal at once; empty when the file is sound. The edge's own
('Edge.problems', with a stand-in key per kit) are included.
-}
turnupProblems :: Tunnel -> [Text]
turnupProblems t =
    mconcat
        [ case e.edgeReach of
            ReachGcp g -> gcpProblems t g
            ReachSsh s -> sshProblems "edge.ssh" s
        , ["edge.public_address is missing and edge.ssh.host is not an IPv4 address" | e.edgePublicAddress == Nothing, not gcp]
        , ["edge.public_address is set: with edge.gcp it is the reserved address, read at up" | isJust e.edgePublicAddress, gcp]
        , ["edge.endpoint_name " <> q n <> " is not a DNS name (letters, digits and hyphens in dot-separated labels, not an address)" | Just n <- [e.edgeEndpointName], not (dnsName n)]
        , ["peer name " <> q p.peerName <> " is not 1 to 32 of [a-z0-9-] starting with a letter or digit" | p <- t.tunnelPeers, not (peerName p.peerName)]
        , ["kit peer " <> q p.peerName <> " declares a public_key: a kit's key is issued (kit-issue), not declared" | p <- kitPeers t, isJust p.peerPublicKey]
        , ["host peer " <> q p.peerName <> " has no public_key" | p <- hostPeers t, p.peerPublicKey == Nothing]
        , ["kit peer " <> q p.peerName <> " has ssh: a kit is a container the operator runs, the turnup reaches only hosts" | p <- kitPeers t, isJust p.peerSsh]
        , concat [sshProblems ("host peer " <> q p.peerName <> "'s ssh") s | p <- hostPeers t, Just s <- [p.peerSsh]]
        , ["host peer " <> q p.peerName <> "'s public_key is not a WireGuard key (base64 of 32 bytes)" | p <- hostPeers t, Just k <- [p.peerPublicKey], not (isWireGuardKey k)]
        , ["keepalive_seconds " <> tshow k <> " is not 0 to 65535" | k <- t.tunnelKeepalive : [k | p <- t.tunnelPeers, Just k <- [p.peerKeepalive]], k < 0 || k > 65535]
        , ["probe_seconds " <> tshow t.tunnelProbeSeconds <> " is below 1" | t.tunnelProbeSeconds < 1]
        , ["host peer " <> q p.peerName <> "'s route " <> q r.routeLabel <> " has a local_port: the edge dials the host's port itself, only a kit forwards" | p <- hostPeers t, r <- p.peerRoutes, isJust r.routeLocalPort]
        , ["route " <> q r.routeLabel <> "'s local_port " <> tshow l <> " is not a port" | p <- t.tunnelPeers, r <- p.peerRoutes, Just l <- [r.routeLocalPort], not (port l)]
        , [ "kit peer " <> q p.peerName <> " forwards tunnel port " <> tshow tp <> " to " <> Text.intercalate " and " (tshow <$> ls) <> ": one port goes to one local port"
          | p <- kitPeers t
          , let fs = nub [(r.routePort, maybe r.routePort id r.routeLocalPort) | r <- p.peerRoutes]
          , tp <- nub (fst <$> fs)
          , let ls = [l | (tp', l) <- fs, tp' == tp]
          , length ls > 1
          ]
        , ["kits_dir and hosts_dir are the same directory" | t.tunnelKitsDir == t.tunnelHostsDir]
        , ["hosts_signing_key is empty" | Just k <- [t.tunnelHostsSigningKey], null k]
        , [ "hosts_signing_key " <> q (Text.pack k) <> " is under hosts_dir: the host documents are what gets published, the private key must not be beside them"
          | Just k <- [t.tunnelHostsSigningKey]
          , not (null k)
          , under t.tunnelHostsDir k
          ]
        , ["host peer " <> q p.peerName <> " is not a follow label: " <> why | isJust t.tunnelHostsSigningKey, p <- hostPeers t, Left why <- [Follow.mkLabel p.peerName]]
        , -- with an empty address the edge would repeat the one above
          -- with edge.gcp the address is read at up: the edge is judged with a stand-in (TEST-NET-1)
          [x | x <- Edge.problems (edgeSpecOf (if gcp then withPublicAddress "192.0.2.1" t else t) standIns), not (e.edgePublicAddress == Nothing && not gcp && "public address" `Text.isPrefixOf` x)]
        ]
  where
    e = t.tunnelEdge
    gcp = case e.edgeReach of
        ReachGcp _ -> True
        ReachSsh _ -> False
    q x = "\"" <> x <> "\""
    port n = n >= 1 && n <= 65535
    -- the edge's and a host's: the paths go into rsync's --rsh, split on whitespace
    sshProblems what s =
        mconcat
            [ [what <> ".host is empty" | Text.null (Text.strip s.sshHost)]
            , [what <> ".user is empty" | Text.null (Text.strip s.sshUser)]
            , [what <> ".port " <> tshow s.sshPort <> " is not a port" | not (port s.sshPort)]
            , [what <> "." <> k <> " " <> q (Text.pack f) <> " has a comma or whitespace" | (k, Just f) <- [("identity", s.sshIdentity), ("known_hosts", s.sshKnownHosts)], any (\c -> Char.isSpace c || c == ',') f]
            ]
    -- lexically (both are absolute after 'loadTunnel'), with @..@ taken
    -- back, so @hosts\/..\/hosts\/k@ is under and @hosts\/..\/k@ is not
    under dir f = lexical dir `isPrefixOf` lexical f
    lexical = reverse . foldl step [] . FilePath.splitDirectories . FilePath.normalise
    step (x : acc) ".." | x /= "/" = acc
    step acc "." = acc
    step acc c = c : acc
    peerName n =
        not (Text.null n)
            && Text.length n <= 32
            && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') n
            && Text.head n /= '-'
    -- a host name a resolver will look up: labels of 1 to 63 of [a-z0-9-],
    -- not at either end of one, at most 253 in all, a trailing dot allowed,
    -- and not all digits and dots (that is an address, which needs no name)
    dnsName n0 =
        let n = maybe n0 id (Text.stripSuffix "." n0)
            labels = Text.splitOn "." n
            label l =
                not (Text.null l)
                    && Text.length l <= 63
                    && Text.all (\c -> Char.isAsciiLower c || Char.isAsciiUpper c || Char.isDigit c || c == '-') l
                    && Text.head l /= '-'
                    && Text.last l /= '-'
         in not (Text.null n)
                && Text.length n <= 253
                && all label labels
                && not (Text.all (\c -> Char.isDigit c || c == '.') n)
    -- one distinct stand-in per kit, so the mesh does not see them as shared
    standIns = [(p.peerName, "(kit " <> p.peerName <> ": issued)") | p <- kitPeers t]

-- | @edge.gcp@'s refusals.
gcpProblems :: Tunnel -> GcpDecl -> [Text]
gcpProblems t g =
    mconcat
        [ ["edge.gcp.project is empty" | Text.null (Text.strip g.gcpProject)]
        , ["edge.gcp.zone " <> q g.gcpZone <> " is not a zone (REGION-LETTER, e.g. europe-west1-b)" | not zoneLike]
        , ["edge.gcp.machine_type is empty" | Text.null (Text.strip g.gcpMachineType)]
        , case (g.gcpImage, g.gcpImageFamily) of
            (Just _, Nothing) -> []
            (Nothing, Just _) -> []
            _ -> ["edge.gcp: exactly one of image and image_family"]
        , ["edge.gcp." <> what <> " " <> q n <> " is not a GCP name (a lowercase letter, then up to 62 of [a-z0-9-], not ending in -)" | (what, Just n) <- [("address_name", g.gcpAddressName), ("network", Just g.gcpNetwork), ("subnet", g.gcpSubnet)], not (gcpName n)]
        , -- spliced unquoted into the start-up script ('VmProvision.caTrustStartupScript')
          ["edge.gcp.user " <> q g.gcpUser <> " is not 1 to 32 of [a-z0-9_-] starting with a letter or _" | not (account g.gcpUser)]
        , ["edge.gcp.ssh_source_ranges is empty: name who may reach the edge's sshd (the hand-off needs tcp/22)" | null g.gcpSshSourceRanges]
        , ["edge.gcp.ssh_source_ranges: " <> q r <> " is not an IPv4 CIDR" | r <- g.gcpSshSourceRanges, Mesh.parseCidr r == Nothing]
        , ["edge.gcp.keys_dir " <> q (Text.pack g.gcpKeysDir) <> " has a comma or whitespace" | any (\c -> Char.isSpace c || c == ',') g.gcpKeysDir]
        , ["edge.gcp.disk_gb " <> tshow g.gcpDiskGb <> " is below 10" | g.gcpDiskGb < 10]
        , ["edge.gcp.keys_dir is kits_dir or hosts_dir" | g.gcpKeysDir `elem` [t.tunnelKitsDir, t.tunnelHostsDir]]
        , -- the instance's and rules' names, and the owner label's value
          ["name " <> q t.tunnelName <> " makes " <> q (gcpBaseName t) <> ", which is not a GCP name (a lowercase letter, then up to 62 of [a-z0-9-], not ending in -)" | not (gcpName (gcpBaseName t <> "-public"))]
        ]
  where
    q x = "\"" <> x <> "\""
    zoneLike = case Text.splitOn "-" g.gcpZone of
        parts@(_ : _ : _ : _) -> all (not . Text.null) parts && Text.length (last parts) == 1 && Text.all Char.isAsciiLower (last parts)
        _ -> False
    gcpName n =
        not (Text.null n)
            && Text.length n <= 63
            && Char.isAsciiLower (Text.head n)
            && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') n
            && Text.last n /= '-'
    account n =
        not (Text.null n)
            && Text.length n <= 32
            && (Char.isAsciiLower (Text.head n) || Text.head n == '_')
            && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '_' || c == '-') n

newtype InvalidTunnel = InvalidTunnel [Text]
    deriving (Show)

instance Exception InvalidTunnel

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------
-- graphs

keptNote :: Text
keptNote = "kept by `run down`: an issued kit, a host spoke or the delegation points at it"

refused :: Tunnel -> [Text] -> Op
refused t ps =
    op "salmon-tunnel-refused" nodeps $ \actions ->
        actions
            { help = "refuses an invalid tunnel declaration " <> t.tunnelName
            , notes = ps
            , ref = mkRef "salmon-tunnel-refused" t.tunnelName
            , up = throwIO (InvalidTunnel ps)
            }

guarded :: Tunnel -> Op -> Op
guarded t ok = case turnupProblems t of
    [] -> ok
    ps -> refused t ps

-- | The whole turnup, on the control machine.
turnupOp :: Self.SelfPath -> Tunnel -> Op
turnupOp self t =
    guarded t $
        op "salmon-tunnel" (deps (edgeKey : joins <> hostDocs <> hostCalls <> probes)) $ \actions ->
            actions
                { help = "tunnel " <> t.tunnelName <> " for *." <> t.tunnelDomain
                , ref = mkRef "salmon-tunnel" t.tunnelName
                }
  where
    keyPairs = [kitPublicKey t p.peerName | p <- kitPeers t]
    call = edgeCall self t keyPairs
    edgeKey = case t.tunnelEdge.edgeReach of
        ReachSsh _ -> edgePublicKeyReadback t `inject` call
        -- the read-back reaches the edge at the address the file holds
        ReachGcp g -> edgePublicKeyReadback t `inject` (edgeAddressFile t g `inject` call)
    joins = [joinFile t p `inject` edgeKey | p <- kitPeers t]
    hostDocs = [hostDocumentFile t p.peerName `inject` edgeKey `inject` call | p <- hostPeers t]
    -- only hosts with ssh; the edge first (the call reads edge.pub, which the read-back writes)
    hostCalls = [hostCall self t p s `inject` edgeKey `inject` call | p <- hostPeers t, Just s <- [p.peerSsh]]
    probes = [foldl inject (routeReadiness t r) (call : joins <> hostDocs <> hostCalls) | p <- t.tunnelPeers, r <- p.peerRoutes, r.routeProbe]

-- | One kit's key pair (if absent) and its @join.json@; the edge is reached only to read its public key once.
kitIssueOp :: Tunnel -> Text -> Op
kitIssueOp t name =
    guarded t $ case [p | p <- kitPeers t, p.peerName == name] of
        [p] ->
            op "salmon-tunnel-kit-issue" (deps [kitPublicKey t name, joinFile t p `inject` edgePublicKeyReadback t]) $ \actions ->
                actions
                    { help = "kit " <> name <> " of tunnel " <> t.tunnelName
                    , ref = mkRef "salmon-tunnel-kit-issue" (t.tunnelName, name)
                    }
        _ -> refused t ["no kit peer " <> name]

{- | Moves the kit's pair aside (when its public key is still the one
@config@ saw), then issues a new one. A second @run up@ of the same
directive finds another key there and moves nothing.
-}
kitRotateOp :: Tunnel -> Text -> Text -> Text -> Op
kitRotateOp t name prev stamp =
    guarded t $ case [p | p <- kitPeers t, p.peerName == name] of
        [p] ->
            op "salmon-tunnel-kit-rotate" (deps [kitPublicKeyAfter t name [aside], joinFile t p `inject` edgePublicKeyReadback t]) $ \actions ->
                actions
                    { help = "rotates kit " <> name <> " of tunnel " <> t.tunnelName
                    , ref = mkRef "salmon-tunnel-kit-rotate" (t.tunnelName, name)
                    }
        _ -> refused t ["no kit peer " <> name]
  where
    paths = kitPaths t name
    suffix = "." <> Text.unpack stamp
    aside =
        op "tunnel-kit-key-aside" nodeps $ \actions ->
            actions
                { help = "moves kit " <> name <> "'s key pair aside"
                , notes =
                    [ "moves private.key and public.key to *" <> Text.pack suffix <> " when public.key is still " <> prev
                    , "a second run finds another key and moves nothing"
                    , "the container must be restarted with the new key: until then it is cut off"
                    ]
                , ref = mkRef "tunnel-kit-key-aside" (paths.kit_dir, prev)
                , check = do
                    current <- readKey paths.kit_public_key
                    pure (if current == Just prev then Failure "the key config saw is still in place" else Success)
                , up = do
                    current <- readKey paths.kit_public_key
                    when (current == Just prev) $ do
                        clash <- or <$> mapM (doesFileExist . (<> suffix)) [paths.kit_private_key, paths.kit_public_key]
                        when clash $ throwIO (userError ("salmon-tunnel: a key already moved aside under " <> suffix <> " in " <> paths.kit_dir))
                        hasPrivate <- doesFileExist paths.kit_private_key
                        when hasPrivate $ renameFile paths.kit_private_key (paths.kit_private_key <> suffix)
                        renameFile paths.kit_public_key (paths.kit_public_key <> suffix)
                }

-- | A WireGuard key in a file, if the file holds one.
readKey :: FilePath -> IO (Maybe Text)
readKey path = do
    present <- doesFileExist path
    if not present
        then pure Nothing
        else do
            k <- Text.strip . Text.decodeUtf8With Text.lenientDecode <$> ByteString.readFile path
            pure (if isWireGuardKey k then Just k else Nothing)

{- | A kit's private key: created 0600 and exclusively (@O_EXCL@), then
@wg genkey@ writes into it. A file already there is kept as it is (a key
provisioned by hand is fine) but refused if group or others may read it.
The directory is created 0700 if absent. Kept by @run down@.
-}
kitPrivateKey :: Tunnel -> Text -> Op
kitPrivateKey t name =
    op "tunnel-kit-private-key" nodeps $ \actions ->
        actions
            { help = "kit " <> name <> "'s private key at " <> Text.pack paths.kit_private_key
            , notes = ["made by wg genkey into a new 0600 file, never overwritten", keptNote]
            , ref = mkRef "tunnel-kit-private-key" paths.kit_private_key
            , check = verdict
            , up = do
                present <- doesFileExist paths.kit_private_key
                if present
                    then
                        verdict >>= \case
                            Failure why -> throwIO (userError (Text.unpack why))
                            _ -> pure ()
                    else generate
            }
  where
    paths = kitPaths t name
    verdict = do
        present <- doesFileExist paths.kit_private_key
        if not present
            then pure (Failure "absent")
            else do
                m <- fileMode <$> getFileStatus paths.kit_private_key
                size <- ByteString.length <$> ByteString.readFile paths.kit_private_key
                pure $
                    if looseMode m
                        then Failure (Text.pack (paths.kit_private_key <> " has mode " <> showOct (m .&. 0o777) "" <> ": group or others may read it; chmod 600 it"))
                        else if size == 0 then Failure (Text.pack (paths.kit_private_key <> " is empty")) else Success
    generate = do
        createDirectoryIfMissing True t.tunnelKitsDir
        dirThere <- doesDirectoryExist paths.kit_dir
        unless dirThere $ Posix.createDirectory paths.kit_dir 0o700
        let flags = Posix.defaultFileFlags{Posix.creat = Just 0o600, Posix.exclusive = True}
        result <-
            try $
                bracketOnError
                    (Posix.openFd paths.kit_private_key Posix.WriteOnly flags >>= Posix.fdToHandle)
                    hClose
                    (\h -> genkeyInto h >> hClose h >> nonEmpty)
        case result of
            Right () -> pure ()
            Left (err :: SomeException) -> do
                -- an empty or partial file would pass for a key next time
                _ <- try (removeFile paths.kit_private_key) :: IO (Either SomeException ())
                throwIO err
    -- wg genkey exits 0 when it cannot write its key (Layer 2 saw EBADF),
    -- so an empty file is a failure here, not a key
    nonEmpty :: IO ()
    nonEmpty = do
        size <- fileSize <$> getFileStatus paths.kit_private_key
        when (size == 0) $ throwIO (userError (paths.kit_private_key <> ": wg genkey wrote nothing"))
    genkeyInto :: Handle -> IO ()
    genkeyInto h = do
        (_, _, _, ph) <- Binary.detachedStdin ((proc "wg" ["genkey"]){std_out = UseHandle h}) createProcess
        waitForProcess ph >>= Binary.checkExitCode "wg genkey"

-- | A kit's public key, from its private key by @wg pubkey@. Kept by @run down@.
kitPublicKey :: Tunnel -> Text -> Op
kitPublicKey t name = kitPublicKeyAfter t name []

-- | 'kitPublicKey', its private key standing on these (the rotation's move aside).
kitPublicKeyAfter :: Tunnel -> Text -> [Op] -> Op
kitPublicKeyAfter t name before =
    op "tunnel-kit-public-key" (deps [foldl inject (kitPrivateKey t name) before]) $ \actions ->
        actions
            { help = "kit " <> name <> "'s public key at " <> Text.pack paths.kit_public_key
            , notes = ["wg pubkey of the private key beside it", keptNote]
            , ref = mkRef "tunnel-kit-public-key" paths.kit_public_key
            , check = maybe (Failure "absent or not a key") (const Success) <$> readKey paths.kit_public_key
            , up =
                withFile paths.kit_private_key ReadMode $ \hIn ->
                    withFile paths.kit_public_key WriteMode $ \hOut -> do
                        (_, _, _, ph) <- createProcess ((proc "wg" ["pubkey"]){std_in = UseHandle hIn, std_out = UseHandle hOut})
                        waitForProcess ph >>= Binary.checkExitCode "wg pubkey"
            }
  where
    paths = kitPaths t name

-- | Every kit's public key, or 'Nothing' while one is missing.
readKitKeys :: Tunnel -> IO (Maybe [(Text, Text)])
readKitKeys t = do
    keys <- forM (kitPeers t) $ \p -> fmap ((,) p.peerName) <$> readKey (kitPaths t p.peerName).kit_public_key
    pure (sequence keys)

{- | The edge call: built at @up@ from the kits' public keys (read then),
this binary uploaded to the edge's @~\/tmp@ and run there under sudo with
the edge directive. The kits' key pairs are given so that the call waits
for them.

Its @down@ ('edgeTeardown') uploads the binary again and runs the same
directive there under @run down@: the edge removes its peers, interface,
routes, zone, microdns, nginx, nft rule and serve unit, and keeps its
WireGuard key and ACME account ('Edge.keptOnDown').
-}
edgeCall :: Self.SelfPath -> Tunnel -> [Op] -> Op
edgeCall self t keyPairs = case t.tunnelEdge.edgeReach of
    ReachGcp g -> gcpEdgeCall self t g keyPairs
    ReachSsh s ->
        flip (foldl inject) keyPairs $
            amendNode (\ext -> ext{notes = ext.notes <> [edgeDownNote], down = edgeTeardown self t s}) $
                Deferred.deferred
                    reportPrint
                    Deferred.Deferred
                        { Deferred.deferredName = edgeCallName t
                        , Deferred.deferredHelp = "tunnel " <> t.tunnelName <> "'s edge directive, over ssh to " <> s.sshUser <> "@" <> s.sshHost
                        , Deferred.deferredRead = readKitKeys t
                        , Deferred.deferredGraph = sshEdgeCall self t s CLI.Up
                        }

-- | Said in the ssh edge call's notes.
edgeDownNote :: Text
edgeDownNote = "`run down` runs the edge directive's `run down` on the edge: the edge keeps its WireGuard key and ACME account"

edgeCallName :: Tunnel -> Text
edgeCallName t = "salmon-tunnel edge " <> t.tunnelName

{- | What the ssh edge call walks: this binary uploaded to the edge's
@~\/tmp@, then @sudo BINARY run up@ (or @run down@) with the edge directive
built from the kits' public keys on its standard input.
-}
sshEdgeCall :: Self.SelfPath -> Tunnel -> SshDecl -> CLI.BaseCommand -> [(Text, Text)] -> Op
sshEdgeCall self t s base keys =
    flip (foldl inject) [microdnsUpload (sshClientOpts s) s.sshUser s.sshHost f `inject` remoteTmp (sshClientOpts s) s.sshUser s.sshHost | CLI.Up <- [base], Just f <- [t.tunnelEdge.edgeMicrodnsUpload]] $
        uploadAndCallSelf self s base (DirEdge (edgeSpecOf t keys))

{- | This binary uploaded into the login's @~\/tmp@, then run there under
sudo with the directive on its standard input:
"Salmon.Builtin.Nodes.Self".'Self.uploadAndCallSelfAsSudoWith', which
makes the directory before the upload since feature @9314ab24@ (this module
made it itself first, feature @f9c8d9ba@; the graph is the same node for
node).
-}
uploadAndCallSelf :: Self.SelfPath -> SshDecl -> CLI.BaseCommand -> Directive -> Op
uploadAndCallSelf self s base d =
    trackedGraph $
        Self.uploadAndCallSelfAsSudoWith opts reportPrint reportPrint "tmp" (Self.Remote s.sshUser s.sshHost) self Ssh.preExistingRemoteMachine program base d
  where
    opts = sshClientOpts s

{- | @mkdir -p tmp@ over ssh, in the login's home
('Self.remoteDirectory', the node the upload of this binary stands on): the
microdns upload goes into the same directory.
-}
remoteTmp :: Ssh.ClientOpts -> Text -> Text -> Op
remoteTmp opts user host = Self.remoteDirectory opts reportPrint (Self.Remote user host) "tmp"

{- | Where the turnup uploads @edge.microdns_upload@ on the edge: beside
this binary, relative to the ssh login's home, as the edge directive's
@edge_microdns_upload@ names it.
-}
microdnsRemotePath :: FilePath
microdnsRemotePath = "tmp/microdns"

{- | @edge.microdns_upload@ copied over rsync to 'microdnsRemotePath' on the
edge, with the edge's ssh options; the edge call stands on it, so the edge
directive finds the file when it runs. Declared only on the way up: the
edge's @run down@ removes its installed copy and needs no upload. No
@check@ (rsync itself sends only what differs), as for this binary's own
upload. A binary is not a secret.
-}
microdnsUpload :: Ssh.ClientOpts -> Text -> Text -> FilePath -> Op
microdnsUpload opts user host local =
    Rsync.sendFileWith opts reportPrint Debian.rsync (FS.PreExisting local) (Rsync.Remote user host) microdnsRemotePath

{- | The edge call's @down@: reads the kits' public keys, then walks
'sshEdgeCall' with 'CLI.Down' __up__ (the upload must happen, and the
remote's teardown is the call's effect). The edge's peers are removed by
public key, so every kit's @public.key@ must still be there (@run down@
keeps them): a missing one is refused, naming its path, rather than leave a
peer on the edge that nothing names any more. Throws when the walk fails.
-}
edgeTeardown :: Self.SelfPath -> Tunnel -> SshDecl -> IO ()
edgeTeardown self t s = do
    found <- readKitKeys t
    case found of
        Just keys -> do
            ok <- UpDown.upTree (contramap (Deferred.Nested name) reportPrint) (pure . runIdentity) (sshEdgeCall self t s CLI.Down keys)
            unless ok (throwIO (Deferred.NestedWalkFailed name "down"))
        Nothing -> do
            missing <- filterM (fmap not . hasKey) [(kitPaths t p.peerName).kit_public_key | p <- kitPeers t]
            throwIO
                ( userError
                    ( "salmon-tunnel: the edge's run down needs every kit's public key to remove its peer; missing or unreadable: "
                        <> unwords missing
                    )
                )
  where
    name = edgeCallName t
    hasKey path = isJust <$> readKey path

{- | The GCP edge (F7, spec 4.1): "SreBox.Gcp.VmProvision" with the
reserved static address, the two firewall rules ('gcpFirewallsOf'), the
start-up script and the kits' key pairs before the instance; then, once the
instance is up, a hand-off that reads the address GCP picked and the kits'
public keys, waits for ssh and runs the edge directive there, as the ssh
case does.

__What @run down@ takes down__ is the instance and the two firewall rules
('gcpOwnedRefs'), each through its own guarded @down@: the instance only if
it carries 'gcpOwnerLabel', a rule only if its description is
'gcpOwnerMarker' (a resource of the name without the mark is left, as
"Salmon.Builtin.Nodes.Gcp.Compute"'s 'Compute.ownedDown' does; a describe
that could not tell fails the node). The instance goes first (the rules are
its prerequisites). Every other node of this sub-graph has its @down@
removed, and the root says so: the address must outlive the VM (the glue
record points at it); the CA's key, its project metadata (project-wide), the
client key, the start-up script and the hand-off are kept; the edge is not
called, since deleting the VM takes its state with it.
-}
gcpEdgeCall :: Self.SelfPath -> Tunnel -> GcpDecl -> [Op] -> Op
gcpEdgeCall self t g keyPairs =
    amendNode (\ext -> ext{notes = ext.notes <> gcpKeptNotes t g}) $
        fmap (fmap (\ext -> if ext.ref `elem` owned then ext else keptDown ext)) $
            VmProvision.provisionedVmReading
                reportPrint
                Core.gcloud
                Debian.sshClient
                readForHandOff
                fst
                ( \(ip, keys) cfg ->
                    cfg
                        { VmProvision.vmp_directive = DirEdge (edgeSpecOf (withPublicAddress ip t) keys)
                        , VmProvision.vmp_beforeCall = \opts -> [microdnsUpload opts g.gcpUser ip f | Just f <- [t.tunnelEdge.edgeMicrodnsUpload]]
                        }
                )
                VmProvision.VmProvisionConfig
                    { VmProvision.vmp_name = gcpBaseName t
                    , VmProvision.vmp_instance = gcpInstanceOf t g
                    , VmProvision.vmp_ca = gcpCaKey g
                    , VmProvision.vmp_clientIdentity = gcpClientKey g
                    , VmProvision.vmp_sshUser = g.gcpUser
                    , -- overwritten with the address read
                      VmProvision.vmp_sshHost = ""
                    , VmProvision.vmp_sshPort = 22
                    , VmProvision.vmp_prerequisites =
                        Compute.address reportPrint Core.gcloud (gcpAddressOf t g)
                            : [Compute.firewallRule reportPrint Core.gcloud fw | fw <- gcpFirewallsOf t g]
                            <> [VmProvision.caTrustStartupScriptFile (gcpStartupScriptPath g) g.gcpUser]
                            -- local files the hand-off reads; before the instance so that they are there when it is
                            <> keyPairs
                    , VmProvision.vmp_beforeCall = const []
                    , VmProvision.vmp_remoteDir = "tmp"
                    , VmProvision.vmp_selfPath = self
                    , VmProvision.vmp_directiveTrack = program
                    , -- overwritten with the edge directive, once the address and the kits' keys are read
                      VmProvision.vmp_directive = DirEdge (edgeSpecOf t [])
                    }
  where
    readForHandOff = do
        ip <- Compute.readAddress (gcpAddressOf t g)
        keys <- readKitKeys t
        pure ((,) <$> ip <*> keys)
    keptDown ext = ext{down = pure ()}
    owned = gcpOwnedRefs t g

gcpKeptNotes :: Tunnel -> GcpDecl -> [Text]
gcpKeptNotes t g =
    [ "edge.gcp: project " <> g.gcpProject <> ", zone " <> g.gcpZone <> ", address " <> (gcpAddressOf t g).addressName <> ", tag " <> gcpEdgeTag t
    , "opens " <> gcpPublicAllow t <> " from anywhere and tcp:22 from " <> Text.intercalate "," g.gcpSshSourceRanges <> ", to the tag only"
    , "`run down` deletes the instance if it carries the label " <> Core.renderOwnerLabel (gcpOwnerLabel t) <> " and each firewall rule if its description is " <> gcpOwnerMarker t <> "; one without the mark is left"
    , "kept by `run down`: the static address (the glue record points at it), the CA's key and its project metadata, the client key and the start-up script"
    ]

{- | With @edge.gcp@, the reserved address GCP picked, written into
'edgeAddressPath' (the glue record's address, and the endpoint of every
@join.json@ and host document). Its check compares the file with the
address. Kept by @run down@.
-}
edgeAddressFile :: Tunnel -> GcpDecl -> Op
edgeAddressFile t g =
    op "tunnel-edge-address" nodeps $ \actions ->
        actions
            { help = "tunnel " <> t.tunnelName <> "'s reserved edge address " <> addr.addressName <> ", into " <> Text.pack path
            , notes = ["the address the glue record for ns." <> t.tunnelDomain <> " must point at", keptNote]
            , ref = mkRef "tunnel-edge-address" path
            , check = do
                live <- Compute.readAddress addr
                present <- doesFileExist path
                have <- if present then Just . Text.strip . Text.decodeUtf8With Text.lenientDecode <$> ByteString.readFile path else pure Nothing
                pure $ case live of
                    Nothing -> Failure ("address " <> addr.addressName <> " is not reserved, or gcloud could not tell")
                    Just ip
                        | have == Just ip -> Success
                        | otherwise -> Failure (if present then "differs from the reserved address" else "absent")
            , up =
                Compute.readAddress addr >>= \case
                    Nothing -> throwIO (userError ("salmon-tunnel: address " <> Text.unpack addr.addressName <> " is not reserved, or gcloud could not tell"))
                    Just ip -> do
                        createDirectoryIfMissing True (takeDirectory path)
                        ByteString.writeFile path (Text.encodeUtf8 (ip <> "\n"))
            }
  where
    path = edgeAddressPath t
    addr = gcpAddressOf t g

{- | The edge's WireGuard public key, read once over ssh (@sudo wg show
IFACE public-key@; ssh's stdin is a pipe, never ours) into
@kits_dir\/edge.pub@. Skipped while that file holds a key: delete it after
rebuilding an edge. Kept by @run down@.
-}
edgePublicKeyReadback :: Tunnel -> Op
edgePublicKeyReadback t =
    op "tunnel-edge-public-key" nodeps $ \actions ->
        actions
            { help = "tunnel " <> t.tunnelName <> "'s edge public key, read back into " <> Text.pack path
            , notes = ["over ssh (BatchMode, no prompt): sudo wg show " <> iface <> " public-key", "skipped while the file holds a key: delete it after rebuilding the edge", keptNote]
            , ref = mkRef "tunnel-edge-public-key" path
            , check = maybe (Failure "absent or not a key") (const Success) <$> readKey path
            , up =
                edgeSshTarget t >>= \case
                  Left why -> throwIO (userError ("salmon-tunnel: " <> Text.unpack why))
                  Right (user, host, opts) -> do
                    let args = ["-o", "BatchMode=yes"] <> Ssh.clientArgs opts <> [Text.unpack (user <> "@" <> host), "sudo", "wg", "show", Text.unpack iface, "public-key"]
                    (code, out, err) <- readCreateProcessWithExitCode (proc "ssh" args) ""
                    let k = Text.strip (Text.pack out)
                    case code of
                        ExitSuccess | isWireGuardKey k -> do
                            createDirectoryIfMissing True (takeDirectory path)
                            ByteString.writeFile path (Text.encodeUtf8 (k <> "\n"))
                        ExitSuccess -> throwIO (userError "salmon-tunnel: the edge did not print a WireGuard public key")
                        ExitFailure n -> throwIO (userError ("salmon-tunnel: reading the edge's public key failed (" <> show n <> "): " <> err))
            }
  where
    path = edgePublicKeyPath t
    iface = maybe ("wg-" <> t.tunnelName) id t.tunnelEdge.edgeWgIface

-- | A kit's @join.json@, rendered at @up@ from the edge's public key. Kept by @run down@.
joinFile :: Tunnel -> Peer -> Op
joinFile t p =
    op "tunnel-kit-join" nodeps $ \actions ->
        actions
            { help = "kit " <> p.peerName <> "'s join.json at " <> Text.pack paths.kit_join
            , notes =
                [ "endpoint " <> endpointNote <> ", address " <> j0.join_address <> ", subnet " <> j0.join_subnet <> ", keepalive " <> tshow j0.join_keepalive <> ", ports " <> Text.intercalate "," (forwardNote <$> j0.join_ports)
                , "the edge's public key is read from " <> Text.pack (edgePublicKeyPath t) <> " at up"
                , keptNote
                ]
            , ref = mkRef "tunnel-kit-join" paths.kit_join
            , check = do
                want <- rendered
                present <- doesFileExist paths.kit_join
                case want of
                    Left why -> pure (Failure why)
                    Right w
                        | present -> do
                            have <- ByteString.readFile paths.kit_join
                            pure (if have == Text.encodeUtf8 w then Success else Failure "differs")
                        | otherwise -> pure (Failure "absent")
            , up =
                rendered >>= \case
                    Left why
                        | isJust t.tunnelEdge.edgePublicAddress -> throwIO (userError ("salmon-tunnel: no edge public key in " <> edgePublicKeyPath t <> ": run the turnup's run up first"))
                        | otherwise -> throwIO (userError ("salmon-tunnel: " <> Text.unpack why <> ": run the turnup's run up first"))
                    Right w -> do
                        createDirectoryIfMissing True paths.kit_dir
                        ByteString.writeFile paths.kit_join (Text.encodeUtf8 w)
            }
  where
    paths = kitPaths t p.peerName
    j0 = joinDocOf t p ""
    -- with edge.gcp the address is GCP's, known at up only
    endpointNote = case t.tunnelEdge.edgeReach of
        _ | isJust t.tunnelEdge.edgeEndpointName -> j0.join_endpoint <> " (a name, looked up again by the kit)"
        ReachSsh _ -> j0.join_endpoint
        ReachGcp _ -> "(the reserved address in " <> Text.pack (edgeAddressPath t) <> "):" <> tshow t.tunnelEdge.edgeWgPort
    rendered = do
        resolved <- resolvedTunnel t
        key <- readKey (edgePublicKeyPath t)
        pure $ case resolved of
            Left why -> Left why
            Right r -> maybe (Left "the edge's public key is not read back yet") (Right . renderJoin . joinDocOf r p) key

-- | A host peer's pull-mode document, rendered at @up@ from the edge's and kits' public keys. Kept by @run down@.
hostDocumentFile :: Tunnel -> Text -> Op
hostDocumentFile t name =
    op "tunnel-host-document" nodeps $ \actions ->
        actions
            { help = "host " <> name <> "'s spoke document at " <> Text.pack path
            , notes = hostDocumentNotes t name
            , ref = mkRef "tunnel-host-document" path
            , check = do
                want <- rendered
                present <- doesFileExist path
                case want of
                    Left why -> pure (Failure why)
                    Right w
                        | present -> do
                            have <- LByteString.fromStrict <$> ByteString.readFile path
                            pure (if same w have then Success else Failure "differs")
                        | otherwise -> pure (Failure "absent")
            , up =
                rendered >>= \case
                    Left why -> throwIO (userError ("salmon-tunnel: host " <> Text.unpack name <> ": " <> Text.unpack why))
                    Right w -> do
                        createDirectoryIfMissing True t.tunnelHostsDir
                        -- beside it, then renamed: a host following the
                        -- directory never reads half a document
                        LByteString.writeFile (path <> ".tmp") (fst w)
                        renameFile (path <> ".tmp") path
            }
  where
    path = hostDocumentPath t name
    -- the bytes to write, and what a host verifying them would apply
    -- (Nothing when unsigned: the bytes themselves). Signed, the check
    -- compares what the host would apply, not the envelope's bytes: a
    -- signature need not come out the same twice (only Ed25519's does).
    same (w, Nothing) have = have == w
    same (_, Just (pub, inner)) have = verifyHostDocument pub name have == Right inner
    rendered = do
        doc <- renderedDocument
        case (doc, t.tunnelHostsSigningKey) of
            (Left why, _) -> pure (Left why)
            (Right d, Nothing) -> pure (Right (d, Nothing))
            (Right d, Just keyPath) ->
                readHostsSigningKey keyPath >>= \case
                    Left why -> pure (Left ("hosts_signing_key: " <> why))
                    Right key -> do
                        signed <- signHostDocument key name d
                        let pub = Signature.publicKey key
                        pure $ do
                            s <- either (Left . ("cannot sign: " <>)) Right signed
                            inner <- either (Left . ("the document just signed does not verify: " <>)) Right (verifyHostDocument pub name s)
                            Right (s, Just (pub, inner))
    renderedDocument = fmap (renderHostDocument t) <$> readHostSpec t name

{- | A host's @spoke@ directive, built at @up@ from what the turnup keeps on
the control machine: the edge's public key (@kits_dir\/edge.pub@), every
kit's public key and, with @edge.gcp@, the edge's address. What the host
document carries, and what 'hostCall' sends.
-}
readHostSpec :: Tunnel -> Text -> IO (Either Text Mesh.HostSpec)
readHostSpec t name = do
    resolved <- resolvedTunnel t
    edgeKey <- readKey (edgePublicKeyPath t)
    kitKeys <- readKitKeys t
    pure $ case (resolved, edgeKey, kitKeys) of
        (Left why, _, _) -> Left why
        (_, Nothing, _) -> Left "the edge's public key is not read back yet"
        (_, _, Nothing) -> Left "a kit's public key is missing"
        (Right r, Just ek, Just ks) -> either (Left . Text.intercalate "; ") Right (hostSpecOf r ek ks name)

{- | A host peer with @ssh@, reached as the edge is: this binary uploaded to
the host's @~\/tmp@ over rsync, then @sudo tmp\/salmon-tunnel run up@ with
the host's @spoke@ directive ('readHostSpec', built at @up@ from
@kits_dir\/edge.pub@ and the kits' public keys) on its standard input, under
the peer's identity, known-hosts file and port. A
"Salmon.Builtin.Nodes.Deferred" node, opaque to @run tree@ like the edge call.

The host makes its own private key, as every mesh host does: nothing secret
goes over the wire, and the directive holds only public keys. Its @down@
('hostTeardown') runs the same directive's @run down@ there, which removes
the host's peers (its link to the edge); the interface, its private key,
the routes and the nft rules stay ("SreBox.WireGuardMesh").
-}
hostCall :: Self.SelfPath -> Tunnel -> Peer -> SshDecl -> Op
hostCall self t p s =
    amendNode
        ( \ext ->
            ext
                { notes = hostCallNotes t p s
                , up = readHostSpec t p.peerName >>= either (\why -> throwIO (userError ("salmon-tunnel: host " <> Text.unpack p.peerName <> ": " <> Text.unpack why))) (const ext.up)
                , down = hostTeardown self t p s
                }
        )
        $ Deferred.deferred
            reportPrint
            Deferred.Deferred
                { Deferred.deferredName = hostCallName t p.peerName
                , Deferred.deferredHelp = "host " <> p.peerName <> "'s spoke directive, over ssh to " <> s.sshUser <> "@" <> s.sshHost
                , Deferred.deferredRead = either (const Nothing) Just <$> readHostSpec t p.peerName
                , Deferred.deferredGraph = sshHostCall self s CLI.Up
                }

hostCallName :: Tunnel -> Text -> Text
hostCallName t name = "salmon-tunnel host " <> t.tunnelName <> " " <> name

-- | The host call's notes: where it goes and what it runs there (paths and names, no key).
hostCallNotes :: Tunnel -> Peer -> SshDecl -> [Text]
hostCallNotes t p s =
    [ "uploads this binary to " <> s.sshUser <> "@" <> s.sshHost <> ":tmp/ over rsync and runs sudo tmp/salmon-tunnel run up with host " <> p.peerName <> "'s spoke directive on stdin"
    , "the directive is built at up from " <> Text.pack (edgePublicKeyPath t) <> " and the kits' public keys; the host makes its own private key"
    , "`run down` runs the spoke directive's `run down` on the host: its link to the edge goes; its interface, key and packages stay"
    ]

{- | What the host call walks: this binary uploaded to the host's @~\/tmp@,
then @sudo BINARY run up@ (or @run down@) with the spoke directive on its
standard input.
-}
sshHostCall :: Self.SelfPath -> SshDecl -> CLI.BaseCommand -> Mesh.HostSpec -> Op
sshHostCall self s base h = uploadAndCallSelf self s base (DirSpoke h)

{- | The host call's @down@: the spoke directive rebuilt from the kept keys,
then 'sshHostCall' with 'CLI.Down' walked __up__ (the upload must happen,
and the remote's teardown is the call's effect), as 'edgeTeardown' does.
When the keys are not there to build it from (a turnup that never came up),
nothing can name the host's peers and nothing is reached: a no-op that
says so, not a failure (which would block the edge's own teardown).
-}
hostTeardown :: Self.SelfPath -> Tunnel -> Peer -> SshDecl -> IO ()
hostTeardown self t p s =
    readHostSpec t p.peerName >>= \case
        Left _ -> runReporter reportPrint (Deferred.NothingToTearDown name)
        Right h -> do
            ok <- UpDown.upTree (contramap (Deferred.Nested name) reportPrint) (pure . runIdentity) (sshHostCall self s CLI.Down h)
            unless ok (throwIO (Deferred.NestedWalkFailed name "down"))
  where
    name = hostCallName t p.peerName

{- | @host-push@: one host peer's call ('hostCall') alone, without the edge.
It reads the edge's public key and the kits' public keys that the turnup's
@run up@ left on the control machine, and fails naming what is missing.
For a host added or rebuilt after the turnup, or to push again by hand.
-}
hostPushOp :: Self.SelfPath -> Tunnel -> Text -> Op
hostPushOp self t name =
    guarded t $ case [p | p <- hostPeers t, p.peerName == name] of
        [p] | Just s <- p.peerSsh ->
            op "salmon-tunnel-host-push" (deps [hostCall self t p s]) $ \actions ->
                actions
                    { help = "host " <> name <> " of tunnel " <> t.tunnelName <> ", over ssh"
                    , ref = mkRef "salmon-tunnel-host-push" (t.tunnelName, name)
                    }
        [_] -> refused t ["host peer " <> name <> " has no ssh"]
        _ -> refused t ["no host peer " <> name]

{- | Waits, from the control machine, for @https:\/\/LABEL.DOMAIN\/@ to
answer with a status below 500 (nginx answers 502 while the spoke is down).
The certificate is verified as any client would.
-}
routeReadiness :: Tunnel -> Route -> Op
routeReadiness t r =
    Readiness.waitUntil
        (Readiness.untilIO ("tunnel-route " <> url) ("GET " <> url <> " answers below 500") answers t.tunnelProbeSeconds)
  where
    url = "https://" <> r.routeLabel <> "." <> t.tunnelDomain <> "/"
    answers = do
        manager <- HTTPS.newTlsManager
        req <- HTTP.parseRequest (Text.unpack url)
        rsp <- HTTP.httpNoBody req{HTTP.redirectCount = 0} manager
        pure (Status.statusCode (HTTP.responseStatus rsp) < 500)
