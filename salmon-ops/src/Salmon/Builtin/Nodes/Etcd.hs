{-# LANGUAGE OverloadedStrings #-}

{- | etcd, as one member of a cluster: its config file, its systemd unit, and
a check that asks the cluster rather than the disk.

Only the v3 API is spoken (@etcdctl@ with @ETCDCTL_API=3@, which is what
Patroni's @etcd3:@ section wants too); there is no v2 option on purpose.
TLS material is taken as /paths/ to pre-provisioned files -- minting
certificates is a recipe's choice, not this builtin's.

__The trap is bootstrap.__ @initial-cluster-state@ is @new@ exactly once in a
cluster's life. This module implements the /seed/ phase: every member of the
declared cluster is started with @new@ and the same @initial-cluster@. What
it must never do is start a member with @new@ against a cluster that already
exists and does not list it -- that member would either refuse to start or,
worse, found a second cluster. 'seedGuard' is the node that stops this: it
asks every other member, and if one answers and its member list does not
contain this member, it throws 'ClusterExists' instead of letting the unit
start. Joining a member to a running cluster (@etcdctl member add@, then
start with @existing@) is the /join/ phase, 'etcdJoinMember': 'joinGuard'
asks the running members, adds this one to the list if it is not there yet,
and the config it writes says @initial-cluster-state: existing@.

A member whose data directory already holds a bootstrapped member (a restart)
is never re-seeded: etcd ignores @initial-cluster*@ once it has data, and the
guard does not even ask.

The cluster-level 'check' compares /membership/ -- the declared peer URLs
against @etcdctl member list@ -- and not the config file, which says what was
intended and not what is.
-}
module Salmon.Builtin.Nodes.Etcd where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (Exception, IOException, SomeException, bracket, throwIO, try)
import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), eitherDecodeStrict, withObject, (.!=), (.:?))
import qualified Data.ByteString as ByteString
import Data.List (nub, sort, sortOn, (\\))
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Clock (getMonotonicTime)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))
import System.IO (hClose, hGetLine)
import System.Posix.Signals (signalProcess, sigINT)
import qualified System.Posix.Types as Posix
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, getProcessExitCode, terminateProcess, waitForProcess)
import System.Process.ListLike (proc)
import System.Timeout (timeout)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.NodeLog as NodeLog
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), justInstall)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

-- | A member as the cluster declares it. Every member must be listed in every member's config.
data Member
    = Member
    { member_name :: Text
    , member_peer_url :: Text
    -- ^ e.g. @https://10.0.0.1:2380@; identifies the member in the member list
    , member_client_url :: Text
    -- ^ e.g. @https://10.0.0.1:2379@; where @etcdctl@ reaches it
    }
    deriving (Eq, Show)

-- | Paths of pre-provisioned TLS files (the CA that signs the peers, a certificate and its key).
data TlsFiles
    = TlsFiles
    { tls_ca :: FilePath
    , tls_cert :: FilePath
    , tls_key :: FilePath
    }
    deriving (Eq, Show)

data EtcdConfig
    = EtcdConfig
    { etcd_self :: Member
    , etcd_cluster :: [Member]
    -- ^ every member, this one included
    , etcd_cluster_token :: Text
    , etcd_data_dir :: FilePath
    , etcd_config_file :: FilePath
    , etcd_user :: Text
    -- ^ the system user the unit runs as (must be able to read the TLS files and own the data dir)
    , etcd_client_tls :: TlsFiles
    , etcd_peer_tls :: TlsFiles
    , etcd_ready_timeout_seconds :: Int
    -- ^ how long 'etcdMember''s @up@ waits for health; in a seed it must cover the other members coming up
    }
    deriving (Show)

-------------------------------------------------------------------------------

-- | Which phase of a cluster's life a member is started in.
data Phase = Seed | Join
    deriving (Eq, Show)

phaseState :: Phase -> Text
phaseState Seed = "new"
phaseState Join = "existing"

{- | The config file etcd reads with @--config-file@, in the seed phase:
@initial-cluster-state: new@. Harmless on a restart, since etcd ignores it
once the data directory is bootstrapped.
-}
renderConfig :: EtcdConfig -> Text
renderConfig = renderConfigFor Seed

-- | The config for a phase; only @initial-cluster-state@ differs.
renderConfigFor :: Phase -> EtcdConfig -> Text
renderConfigFor phase cfg =
    Text.unlines
        [ "name: " <> self.member_name
        , "data-dir: " <> Text.pack cfg.etcd_data_dir
        , "listen-peer-urls: " <> self.member_peer_url
        , "listen-client-urls: " <> self.member_client_url
        , "advertise-client-urls: " <> self.member_client_url
        , "initial-advertise-peer-urls: " <> self.member_peer_url
        , "initial-cluster: " <> renderInitialCluster cfg.etcd_cluster
        , "initial-cluster-state: " <> phaseState phase
        , "initial-cluster-token: " <> cfg.etcd_cluster_token
        , "client-transport-security:"
        , "  trusted-ca-file: " <> Text.pack cfg.etcd_client_tls.tls_ca
        , "  cert-file: " <> Text.pack cfg.etcd_client_tls.tls_cert
        , "  key-file: " <> Text.pack cfg.etcd_client_tls.tls_key
        , "  client-cert-auth: true"
        , "peer-transport-security:"
        , "  trusted-ca-file: " <> Text.pack cfg.etcd_peer_tls.tls_ca
        , "  cert-file: " <> Text.pack cfg.etcd_peer_tls.tls_cert
        , "  key-file: " <> Text.pack cfg.etcd_peer_tls.tls_key
        , "  client-cert-auth: true"
        ]
  where
    self = cfg.etcd_self

-- | @name=peerurl,...@, in a stable (name) order so equal clusters render equally.
renderInitialCluster :: [Member] -> Text
renderInitialCluster ms =
    Text.intercalate "," [m.member_name <> "=" <> m.member_peer_url | m <- sortOn (.member_name) ms]

unitConfig :: EtcdConfig -> Systemd.Config
unitConfig cfg =
    Systemd.Config Systemd.System "/etc/systemd/system" "etcd.service" unit svc install
  where
    unit = Systemd.Unit "etcd (from Salmon)" "network-online.target"
    svc =
        Systemd.Service
            Systemd.Simple
            cfg.etcd_user
            cfg.etcd_user
            "0027"
            (Systemd.Start "/usr/bin/etcd" ["--config-file", Text.pack cfg.etcd_config_file])
            Systemd.OnFailure
            Systemd.Process
            cfg.etcd_data_dir
            Systemd.noHardening
    install = Systemd.Install "multi-user.target"

-------------------------------------------------------------------------------

-- | What we ask of @etcdctl@; always against one endpoint, over the client TLS files.
data EtcdctlCall
    = EndpointHealth TlsFiles Text
    | MemberList TlsFiles Text
    | MemberAdd TlsFiles Text Member
    -- ^ against this endpoint, add this member
    | -- | @etcdctl lock --ttl=N NAME@ against these endpoints: holds the lock
      -- (printing its key once taken) until interrupted, in a session whose
      -- lease expires N seconds after the process stops keeping it alive
      RestartLock TlsFiles [Text] Text Int
    deriving (Show)

etcdctl :: Command "etcdctl" EtcdctlCall
etcdctl = Command go
  where
    go (EndpointHealth tls ep) = proc "etcdctl" (common tls ep <> ["endpoint", "health"])
    go (MemberList tls ep) = proc "etcdctl" (common tls ep <> ["member", "list", "-w", "json"])
    go (MemberAdd tls ep m) =
        proc "etcdctl" (common tls ep <> ["member", "add", Text.unpack m.member_name, "--peer-urls=" <> Text.unpack m.member_peer_url])
    -- no --command-timeout: the lock is held for as long as the process runs
    go (RestartLock tls eps name ttl) =
        proc "etcdctl" (take 4 (common tls (Text.intercalate "," eps)) <> ["lock", "--ttl=" <> show ttl, Text.unpack name])
    common :: TlsFiles -> Text -> [String]
    common tls ep =
        [ "--endpoints=" <> Text.unpack ep
        , "--cacert=" <> tls.tls_ca
        , "--cert=" <> tls.tls_cert
        , "--key=" <> tls.tls_key
        , "--command-timeout=5s"
        ]

-- | One member as @etcdctl member list -w json@ reports it. A member that was added but has not started has no name.
data Listed = Listed {listed_name :: Text, listed_peer_urls :: [Text]}
    deriving (Eq, Show)

newtype MemberList = MemberList' [Listed]
    deriving (Eq, Show)

instance FromJSON Listed where
    parseJSON = withObject "member" $ \o ->
        Listed <$> o .:? "name" .!= "" <*> o .:? "peerURLs" .!= []

instance FromJSON MemberList where
    parseJSON = withObject "member list" $ \o -> MemberList' <$> o .:? "members" .!= []

parseMemberList :: ByteString.ByteString -> Either Text [Listed]
parseMemberList bs = case eitherDecodeStrict bs of
    Left e -> Left (Text.pack e)
    Right (MemberList' ms) -> Right ms

{- | The membership verdict, pure: the declared peer URLs against the listed
ones. Names are not compared (an unstarted member has none); URLs are what
identify a member.
-}
interpretMembers :: [Member] -> [Listed] -> CheckResult
interpretMembers declared listed
    | null missing && null extra = Success
    | otherwise =
        Failure . Text.intercalate "; " $
            ["not in the cluster: " <> Text.intercalate "," missing | not (null missing)]
                <> ["unexpected in the cluster: " <> Text.intercalate "," extra | not (null extra)]
  where
    want = sort (fmap (.member_peer_url) declared)
    have = sort (concatMap (.listed_peer_urls) listed)
    missing = want \\ have
    extra = have \\ want

-- | Health and membership, as asked of the member itself.
checkMember :: EtcdConfig -> IO CheckResult
checkMember cfg = do
    h <- try (askHealth cfg cfg.etcd_self.member_client_url)
    case h of
        Left e -> pure (Failure ("etcdctl endpoint health: " <> shortErr e))
        Right False -> pure (Failure "endpoint is not healthy")
        Right True -> do
            l <- try (askMembers cfg cfg.etcd_self.member_client_url)
            case l of
                Left e -> pure (Failure ("etcdctl member list: " <> shortErr e))
                Right bs -> case parseMemberList bs of
                    Left e -> pure (Failure ("member list not understood: " <> e))
                    Right ms -> pure (interpretMembers cfg.etcd_cluster ms)

shortErr :: SomeException -> Text
shortErr = Text.take 200 . Text.pack . show

askHealth :: EtcdConfig -> Text -> IO Bool
askHealth cfg ep = do
    r <- try (Binary.untrackedExecOutput etcdctl (EndpointHealth cfg.etcd_client_tls ep) "" silent)
    case r of
        Right _ -> pure True
        Left (Binary.CommandFailed{}) -> pure False

askMembers :: EtcdConfig -> Text -> IO ByteString.ByteString
askMembers cfg ep = Binary.untrackedExecOutput etcdctl (MemberList cfg.etcd_client_tls ep) "" silent

-------------------------------------------------------------------------------

-- | Thrown instead of starting a member with @new@ against a cluster that does not know it.
data ClusterExists = ClusterExists {existing_endpoint :: Text, existing_member :: Text}

instance Show ClusterExists where
    show e =
        Text.unpack $
            "etcd: a cluster already answers at "
                <> e.existing_endpoint
                <> " and does not list member "
                <> e.existing_member
                <> "; starting it with initial-cluster-state=new would not join it. Use the join phase (member add) instead."

instance Exception ClusterExists

-- | Thrown when a member does not become healthy in time.
newtype NotHealthy = NotHealthy Text

instance Show NotHealthy where
    show (NotHealthy why) = "etcd: member did not become healthy: " <> Text.unpack why

instance Exception NotHealthy

{- | The seed decision, pure: given what each /other/ member said when asked
for its member list (Nothing: did not answer), may this member start with
@new@? Refuses iff somebody answered and does not list us.
-}
seedDecision :: Member -> [(Member, Maybe [Listed])] -> Either ClusterExists ()
seedDecision self answers =
    case [(m, ls) | (m, Just ls) <- answers, self.member_peer_url `notElem` concatMap (.listed_peer_urls) ls] of
        [] -> Right ()
        ((m, _) : _) -> Left (ClusterExists m.member_client_url self.member_name)

{- | Guards the seed phase. Satisfied (skipped) when the data directory
already holds a member -- a restart is not a bootstrap. Otherwise asks every
other member for its member list and throws 'ClusterExists' if the answer
says this is not a seed.
-}
seedGuard :: Track' (Binary "etcdctl") -> EtcdConfig -> Op
seedGuard etcdctlBin cfg =
    op "etcd-seed-guard" (deps [justInstall etcdctlBin]) $ \actions ->
        actions
            { help = "refuses to seed a member into a cluster that already exists"
            , notes = ["skipped when the data directory already holds a member"]
            , ref = mkRef "etcd-seed-guard" (Text.pack cfg.etcd_data_dir)
            , check = do
                bootstrapped <- isBootstrapped cfg
                pure (if bootstrapped then Success else Failure "data directory holds no member yet")
            , up = do
                answers <- mapM (askOther cfg) others
                either throwIO pure (seedDecision cfg.etcd_self answers)
            , down = pure ()
            }
  where
    others = filter (/= cfg.etcd_self) cfg.etcd_cluster

-------------------------------------------------------------------------------

-- | Thrown when a join finds no running member to join.
newtype NoClusterToJoin = NoClusterToJoin Text
    deriving (Eq)

instance Show NoClusterToJoin where
    show (NoClusterToJoin who) =
        "etcd: no other member answered, so there is no running cluster for "
            <> Text.unpack who
            <> " to join; seed the cluster first (starting it with existing would never elect anyone)"

instance Exception NoClusterToJoin

-- | What the join phase does next, given what the other members said.
data JoinStep
    = -- | already in the member list (added earlier, perhaps never started): just start
      AlreadyListed
    | -- | ask this member to add us
      AddVia Member
    deriving (Eq, Show)

{- | The join decision, pure. Nobody answering is refused (nothing to join).
Somebody answering and listing us means the add was already done; the first
answerer not listing us is the one to add through.
-}
joinDecision :: Member -> [(Member, Maybe [Listed])] -> Either NoClusterToJoin JoinStep
joinDecision self answers =
    case [(m, ls) | (m, Just ls) <- answers] of
        [] -> Left (NoClusterToJoin self.member_name)
        ((m, ls) : _)
            | self.member_peer_url `elem` concatMap (.listed_peer_urls) ls -> Right AlreadyListed
            | otherwise -> Right (AddVia m)

{- | Guards and performs the join: @etcdctl member add@ through a running
member, idempotently. Satisfied when the data directory already holds a member
(a restart), or when the cluster already lists this member's peer URL. Throws
'NoClusterToJoin' when no other member answers, and lets a failing @member
add@ throw (the unit must not start on a failed add).
-}
joinGuard :: Track' (Binary "etcdctl") -> EtcdConfig -> Op
joinGuard etcdctlBin cfg =
    op "etcd-join-guard" (deps [justInstall etcdctlBin]) $ \actions ->
        actions
            { help = "adds this member to the running cluster (member add) before it starts with existing"
            , notes = ["skipped when the data directory already holds a member"]
            , ref = mkRef "etcd-join-guard" (Text.pack cfg.etcd_data_dir)
            , check = do
                bootstrapped <- isBootstrapped cfg
                pure (if bootstrapped then Success else Failure "data directory holds no member yet")
            , up = do
                answers <- mapM (askOther cfg) others
                step <- either throwIO pure (joinDecision cfg.etcd_self answers)
                case step of
                    AlreadyListed -> pure ()
                    AddVia m ->
                        Binary.untrackedExec etcdctl (MemberAdd cfg.etcd_client_tls m.member_client_url cfg.etcd_self) "" silent
            , down = pure ()
            }
  where
    others = filter (/= cfg.etcd_self) cfg.etcd_cluster

askOther :: EtcdConfig -> Member -> IO (Member, Maybe [Listed])
askOther cfg m = do
    r <- try (askMembers cfg m.member_client_url)
    case r of
        Left (_ :: SomeException) -> pure (m, Nothing)
        Right bs -> pure (m, either (const Nothing) Just (parseMemberList bs))

-- | etcd keeps its raft state in @DATA/member@; its presence means the member has been bootstrapped.
isBootstrapped :: EtcdConfig -> IO Bool
isBootstrapped cfg = doesDirectoryExist (cfg.etcd_data_dir </> "member")

-------------------------------------------------------------------------------

{- | One etcd member: binaries, data directory, config, unit, the seed guard,
and on top a node whose @check@ is 'checkMember'.

The unit watches the config file, so a changed config restarts the service.
That restart is __rolling__ ('rollingRestart', projectz feature @3ab5b375@):
a member that is running and healthy is restarted only when the other
members keep a quorum without it, and the unit's @up@ returns only once it
is healthy again, so a driver that calls the members one after the other
(the control plane's chain) never has two of them down at once.
@down@ stops the service (through the unit node) and deliberately leaves the
data directory alone: it is the cluster's memory, and removing it is how a
member comes back claiming to be somebody else.
-}
etcdMember ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "etcd") ->
    Track' (Binary "etcdctl") ->
    EtcdConfig ->
    Op
etcdMember = etcdMemberIn Seed

{- | A member joining a running cluster: the same node as 'etcdMember' with the
join guard (@member add@) in place of the seed guard and
@initial-cluster-state: existing@ in the config. @etcdctl@ is run against the
other declared members, so at least one must be up.
-}
etcdJoinMember ::
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "etcd") ->
    Track' (Binary "etcdctl") ->
    EtcdConfig ->
    Op
etcdJoinMember = etcdMemberIn Join

etcdMemberIn ::
    Phase ->
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "etcd") ->
    Track' (Binary "etcdctl") ->
    EtcdConfig ->
    Op
etcdMemberIn = etcdMemberWith defaultMemberOptions

{- | How a member's @up@ waits once its unit has started.

'WaitForCheck' is what 'etcdMember' and 'etcdJoinMember' do: poll
'checkMember' (health /and/ the declared membership) until the deadline. It
needs every other seed member coming up in the meantime, which a driver
that calls the members one after the other (@run up@, one self-call per
machine) never gives it: the first seed member waits for a quorum that the
next call would bring.

'WaitForHealthIfOthersAnswer' waits only when waiting can end: when the
member is the cluster's only one, or when another declared member answers
@member list@ (a running cluster, which this member's start keeps or
completes). Then it polls this endpoint's health alone, not the membership:
a running member restarted because the declaration now names a newcomer is
healthy before the newcomer has joined, and the membership is the @check@'s
to report. A seed member that nobody answers returns at once (its @check@
still fails until the quorum forms, so a later pass or a dependant that
needs etcd sees it).
-}
data Wait = WaitForCheck | WaitForHealthIfOthersAnswer
    deriving (Eq, Show)

-- | What 'etcdMemberWith' adds to the plain member.
data MemberOptions
    = MemberOptions
    { mo_wait :: Wait
    , mo_own_files :: Bool
    {- ^ whether the data directory (owner recursively, mode @0700@) and the
    client and peer TLS /key/ files (mode @0600@) are given to 'etcd_user'
    before the unit starts. Without it they must already be readable by
    that user (the key files are pre-provisioned either way: this only
    changes their owner and mode, never their bytes).
    -}
    , mo_fresh_unit :: Bool
    {- ^ whether the service node is
    'Systemd.systemdServiceWatchingFresh' (its check also asks whether the
    unit file is newer than the unit's start) rather than
    'Systemd.systemdServiceWatchingAfter'. Either way the unit file is written
    after the config file whose digest it has. Needed where a distribution's package
    starts its own @etcd.service@ at installation (Debian's and Ubuntu's
    @etcd-server@ do, on @localhost@, from @\/usr\/lib\/systemd\/system@):
    the unit written in @\/etc\/systemd\/system@ then neither changes the
    running unit's file nor sets @NeedDaemonReload@, so the plain check takes
    the packaged instance for this member and never starts it (seen in the
    control plane's Layer 2 run). Systemd 248 or later.
    -}
    }
    deriving (Eq, Show)

-- | What 'etcdMember' and 'etcdJoinMember' are: 'WaitForCheck', nothing owned, the plain service check.
defaultMemberOptions :: MemberOptions
defaultMemberOptions = MemberOptions WaitForCheck False False

{- | 'etcdMemberIn' with 'MemberOptions'. With 'defaultMemberOptions' it is the
same graph ('ref', 'help', 'notes', nodes) as 'etcdMember'\/'etcdJoinMember'.
-}
etcdMemberWith ::
    MemberOptions ->
    Phase ->
    Reporter Systemd.Report ->
    Track' (Binary "systemctl") ->
    Track' (Binary "etcd") ->
    Track' (Binary "etcdctl") ->
    EtcdConfig ->
    Op
etcdMemberWith opts phase r systemctl etcdBin etcdctlBin cfg =
    op "etcd-member" (deps [service]) $ \actions ->
        actions
            { help = "an etcd cluster member, healthy and listed with the declared peers"
            , notes =
                ["v3 API only", "phase: " <> phaseState phase]
                    <> ["waits for this endpoint's health when it is alone or another member answers; the membership is the check's" | opts.mo_wait == WaitForHealthIfOthersAnswer]
            , ref = mkRef "etcd-member" cfg.etcd_self.member_peer_url
            , check = checkMember cfg
            , up = case opts.mo_wait of
                WaitForCheck -> waitHealthy cfg
                WaitForHealthIfOthersAnswer -> waitHealthyIfOthersAnswer cfg
            , down = pure ()
            }
  where
    -- the unit's @up@ (a restart once the watched config changed) goes
    -- through the quorum gate and waits for health afterwards: 'rollingRestart'.
    -- Only @up@ is amended: the node's ref, help and notes are the unit's own.
    service :: Op
    service =
        amendNode
            (\e -> e{up = rollingRestart (NodeLog.say e.ref) cfg e.up})
            (serviceNode [cfg.etcd_config_file] r systemctl (Track $ \_ -> prereqs) (unitConfig cfg))

    serviceNode
        | opts.mo_fresh_unit = Systemd.systemdServiceWatchingFresh Systemd.PlainDigest
        | otherwise = Systemd.systemdServiceWatchingAfter Systemd.PlainDigest

    prereqs :: Op
    prereqs =
        op
            "etcd-setup"
            (deps ([justInstall etcdBin, justInstall etcdctlBin, datadir, configFile, guard] <> owned))
            id

    guard = case phase of
        Seed -> seedGuard etcdctlBin cfg
        Join -> joinGuard etcdctlBin cfg

    datadir = FS.dir (FS.Directory cfg.etcd_data_dir)
    configFile = FS.filecontents (FS.FileContents cfg.etcd_config_file (renderConfigFor phase cfg))

    -- after the package (which makes the user) and, for the data directory, after it exists
    owned
        | opts.mo_own_files =
            (ownedBy 0o700 cfg.etcd_data_dir `inject` datadir `inject` justInstall etcdBin)
                : [ownedBy 0o600 k `inject` justInstall etcdBin | k <- nub [cfg.etcd_client_tls.tls_key, cfg.etcd_peer_tls.tls_key]]
        | otherwise = []
    ownedBy :: Posix.FileMode -> FilePath -> Op
    ownedBy mode path = FS.ownedFile (FS.FileOwnership path (Just cfg.etcd_user) Nothing mode)

{- | 'WaitForHealthIfOthersAnswer': when this member is the only one declared,
or another declared member answers @member list@, polls this endpoint's
health until the deadline ('NotHealthy'); otherwise returns.
-}
waitHealthyIfOthersAnswer :: EtcdConfig -> IO ()
waitHealthyIfOthersAnswer cfg = do
    answers <- mapM (askOther cfg) others
    when (shouldWait others answers) (waitEndpointHealthy cfg)
  where
    others = filter (/= cfg.etcd_self) cfg.etcd_cluster

-- | The decision of 'waitHealthyIfOthersAnswer', pure: alone, or somebody answered.
shouldWait :: [Member] -> [(Member, Maybe [Listed])] -> Bool
shouldWait others answers = null others || any (isJust . snd) answers

-- | Polls @endpoint health@ of this member until it answers healthy; throws 'NotHealthy' at the deadline.
waitEndpointHealthy :: EtcdConfig -> IO ()
waitEndpointHealthy cfg = go (max 1 cfg.etcd_ready_timeout_seconds)
  where
    go :: Int -> IO ()
    go left = do
        h <- try (askHealth cfg cfg.etcd_self.member_client_url)
        case h of
            Right True -> pure ()
            other
                | left <= 1 -> throwIO (NotHealthy (either shortErr (const "endpoint is not healthy") other))
                | otherwise -> threadDelay 1000000 >> go (left - 1)

-- | Polls until the member's check passes; throws 'NotHealthy' (with the last reason) at the deadline.
waitHealthy :: EtcdConfig -> IO ()
waitHealthy cfg = go (max 1 cfg.etcd_ready_timeout_seconds)
  where
    go :: Int -> IO ()
    go left = do
        v <- checkMember cfg
        case v of
            Success -> pure ()
            Failure why | left <= 1 -> throwIO (NotHealthy why)
            _ -> do
                when (left <= 1) $ throwIO (NotHealthy "no verdict")
                threadDelay 1000000
                go (left - 1)

-------------------------------------------------------------------------------

{- | Thrown instead of restarting a running member whose absence would cost
the cluster its quorum.
-}
newtype RestartHeld = RestartHeld Text

instance Show RestartHeld where
    show (RestartHeld why) = "etcd: restart of a running member held: " <> Text.unpack why

instance Exception RestartHeld

{- | What 'restartDecision' allows, and why. The counts are: healthy
/other/ members, the cluster's size (this member included), its quorum.
-}
data RestartVerdict
    = -- | this member is not healthy (stopped, failing, or not this unit's yet): restarting it costs no quorum
      RestartNotRunning
    | -- | the other healthy members are a quorum of the cluster without this one
      RestartKeepsQuorum Int Int Int
    | -- | a cluster of one or two members, which no restart leaves a quorum: allowed only with every other member healthy, so the quorum is lost for the restart's few seconds and no longer (size)
      RestartSmallCluster Int
    | -- | held: restarting now would leave fewer healthy members than a quorum
      RestartWouldLoseQuorum Int Int Int
    deriving (Eq, Show)

-- | Whether a verdict lets the restart go.
restartAllowed :: RestartVerdict -> Bool
restartAllowed RestartWouldLoseQuorum{} = False
restartAllowed _ = True

-- | A quorum of a cluster of @n@ members: a majority.
quorumOf :: Int -> Int
quorumOf n = n `div` 2 + 1

{- | The rolling-restart decision, pure: is this member healthy, how many
members the cluster lists (this one included, an added-but-unstarted one
included: it counts in the quorum), and how many of the /others/ answered
healthy.

Never restarts a member whose absence leaves fewer healthy members than a
quorum, so a majority is never down at once through this node; a member
that is not healthy is never held (stopping it changes nothing, and holding
it would keep a broken member down).
-}
restartDecision :: Bool -> Int -> Int -> RestartVerdict
restartDecision selfHealthy size healthyOthers
    | not selfHealthy = RestartNotRunning
    | healthyOthers >= quorumOf size = RestartKeepsQuorum healthyOthers size (quorumOf size)
    | size <= 2 && healthyOthers >= size - 1 = RestartSmallCluster size
    | otherwise = RestartWouldLoseQuorum healthyOthers size (quorumOf size)

-- | The report text of a verdict (public: counts only).
renderRestartVerdict :: RestartVerdict -> Text
renderRestartVerdict v = case v of
    RestartNotRunning -> "this member is not healthy: starting it costs no quorum"
    RestartKeepsQuorum h n q -> "restarting this running member: " <> showT h <> " other member(s) healthy, a quorum of " <> showT q <> " of " <> showT n <> " kept without it"
    RestartSmallCluster n -> "restarting this running member of a cluster of " <> showT n <> ": no restart keeps a quorum of so few, every other member is healthy, the quorum is lost until it is back"
    RestartWouldLoseQuorum h n q -> "only " <> showT h <> " other member(s) healthy, and a quorum of " <> showT n <> " members is " <> showT q <> ": restarting this one now would lose it"
  where
    showT :: Int -> Text
    showT = Text.pack . show

-- | One member as @member list -w json@ reports it, for its client URLs.
data Peer = Peer {peer_urls :: [Text], peer_client_urls :: [Text]}
    deriving (Eq, Show)

newtype Peers = Peers [Peer]

instance FromJSON Peer where
    parseJSON = withObject "member" $ \o ->
        Peer <$> o .:? "peerURLs" .!= [] <*> o .:? "clientURLs" .!= []

instance FromJSON Peers where
    parseJSON = withObject "member list" $ \o -> Peers <$> o .:? "members" .!= []

parsePeers :: ByteString.ByteString -> Either Text [Peer]
parsePeers bs = case eitherDecodeStrict bs of
    Left e -> Left (Text.pack e)
    Right (Peers ps) -> Right ps

{- | What 'restartDecision' is given, asked of the cluster: this member's
health; if healthy, the member list it serves and the health of every
other listed member at its first client URL (none, for a member added and
not started: not healthy). A member list that cannot be read while this
member is healthy is a 'Left', which holds the restart.
-}
observeRestart :: EtcdConfig -> IO (Either Text RestartVerdict)
observeRestart cfg = do
    selfHealthy <- either (\(_ :: SomeException) -> False) id <$> try (askHealth cfg selfUrl)
    if not selfHealthy
        then pure (Right (restartDecision False 0 0))
        else do
            listed <- try (askMembers cfg selfUrl)
            case either (Left . shortErr) parsePeers listed of
                Left e -> pure (Left ("member list: " <> e))
                Right peers -> do
                    let others = [p | p <- peers, cfg.etcd_self.member_peer_url `notElem` p.peer_urls]
                    healths <- mapM healthOf others
                    pure (Right (restartDecision True (length peers) (length (filter id healths))))
  where
    selfUrl = cfg.etcd_self.member_client_url
    healthOf :: Peer -> IO Bool
    healthOf p = case p.peer_client_urls of
        [] -> pure False
        (u : _) -> either (\(_ :: SomeException) -> False) id <$> try (askHealth cfg u)

{- | The unit's @up@ ('etcdMemberWith' amends the service node with it):
the cluster-wide lock, the quorum gate, the unit's own @up@ (a restart),
then, if the member was running and healthy before, a wait for its health
('waitHealthyIfOthersAnswer'), and the lock released.

__The lock__ (projectz feature @3ab5b375@, the owner's answer on PR 453:
two independent drivers must not both pass the gate). A member that is
healthy takes 'restartLockName' (scoped to the cluster by its token) with
@etcdctl lock --ttl='restartLockTtlSeconds'@ against every declared member's
client URL, so the session survives this member's own restart, before it
asks the gate, and holds it through the restart and the wait for health. A
second driver restarting another member of the same cluster waits for it,
and its gate then sees this member healthy again. The lock lives in a
lease: a driver that crashes holding it loses it 'restartLockTtlSeconds'
after its @etcdctl@ stops keeping the lease alive; one that finishes
interrupts its @etcdctl@, which releases it at once. __If the lock cannot
be taken__ (another driver holds it for 'etcd_ready_timeout_seconds', or
@etcdctl lock@ fails: TLS, no quorum), 'RestartHeld' is thrown and nothing
is restarted: the unit's @up@ fails, its dependants are blocked, and the
next pass asks again. A member that is not healthy takes no lock (stopping
it costs nothing, and a cluster without quorum could not grant one) and
goes straight to the unit's @up@, as before (a first start, a seed, a
crashed member, the packaged instance standing in for this one).

__The gate__ asks again every two seconds while it is held, until
'etcd_ready_timeout_seconds' have passed, and then throws 'RestartHeld'
with nothing restarted, as above.

@etcdctl endpoint health@ is a quorum read (a linearizable @get@ through
the leader), so a member that answers healthy also says that the cluster
has its quorum.

__A cluster of one or two members__ cannot keep a quorum through any
restart: the gate allows it when every other member is healthy
('RestartSmallCluster', the owner's answer on PR 453), and the cluster has
no quorum for the few seconds the member takes to come back.
-}
rollingRestart :: (Text -> IO ()) -> EtcdConfig -> IO () -> IO ()
rollingRestart say cfg restart = do
    selfHealthy <- either (\(_ :: SomeException) -> False) id <$> try (askHealth cfg cfg.etcd_self.member_client_url)
    if not selfHealthy
        then do
            say (renderRestartVerdict RestartNotRunning)
            restart
        else withRestartLock say cfg $ do
            t0 <- getMonotonicTime
            verdict <- gate (t0 + fromIntegral (max 1 cfg.etcd_ready_timeout_seconds)) True
            say (renderRestartVerdict verdict)
            restart
            unless (verdict == RestartNotRunning) $ do
                waitHealthyIfOthersAnswer cfg
                say "healthy again after its restart"
  where
    -- the deadline is on the clock, not a count of attempts: one observation
    -- can take several seconds when a member does not answer (etcdctl's own timeouts)
    gate :: Double -> Bool -> IO RestartVerdict
    gate deadline first = do
        o <- observeRestart cfg
        case o of
            Right v | restartAllowed v -> pure v
            _ -> do
                now <- getMonotonicTime
                if now + 2 >= deadline
                    then throwIO (RestartHeld (either id renderRestartVerdict o))
                    else do
                        when first $ say ("holding the restart: " <> either id renderRestartVerdict o)
                        threadDelay 2000000
                        gate deadline False

{- | The lock 'rollingRestart' takes: one per cluster, named after its
token, so that two clusters on the same machines do not wait for each other.
-}
restartLockName :: EtcdConfig -> Text
restartLockName cfg = "salmon/etcd-rolling-restart/" <> cfg.etcd_cluster_token

{- | The lease of 'restartLockName': how long a lock outlives a driver that
stopped keeping it alive (crashed, killed, its machine gone). Above a
member's restart (about ten seconds on the three qemu guests), so that the
lock does not lapse while the member that the session talked to restarts.
-}
restartLockTtlSeconds :: Int
restartLockTtlSeconds = 30

-- | The @etcdctl lock@ call of 'withRestartLock': every declared member's client URL, the client TLS files.
restartLockCall :: EtcdConfig -> EtcdctlCall
restartLockCall cfg = RestartLock cfg.etcd_client_tls (nub (fmap (.member_client_url) cfg.etcd_cluster <> [cfg.etcd_self.member_client_url])) (restartLockName cfg) restartLockTtlSeconds

{- | Runs the action holding 'restartLockName' ('rollingRestart' says why).
@etcdctl lock@ prints the lock's key once it holds it and keeps it until
interrupted; this waits for that line for at most
'etcd_ready_timeout_seconds', and throws 'RestartHeld' when it does not
come (the lock is held elsewhere) or @etcdctl@ exits first (it could not
ask for it). Afterwards, whatever the action did, @etcdctl@ gets a
@SIGINT@ (it releases the lock and exits), then, if it has not exited
within five seconds, is terminated (the lease then lapses by itself).
-}
withRestartLock :: (Text -> IO ()) -> EtcdConfig -> IO a -> IO a
withRestartLock say cfg =
    withLockProcess say (restartLockName cfg) (max 1 cfg.etcd_ready_timeout_seconds) (Binary.prepare etcdctl (restartLockCall cfg))

{- | 'withRestartLock' with the lock's name, how long to wait for it
(seconds) and the process that holds it given: a process that prints a line
once it holds the lock and keeps it until it gets a @SIGINT@.
-}
withLockProcess :: (Text -> IO ()) -> Text -> Int -> CreateProcess -> IO a -> IO a
withLockProcess say name waitSeconds p0 act =
    bracket start stop $ \(out, ph, errVar) -> do
        got <- timeout (waitSeconds * 1000000) (try (hGetLine out))
        case got of
            Nothing ->
                throwIO (RestartHeld ("the lock " <> name <> " is held by another driver restarting a member of this cluster; waited " <> Text.pack (show waitSeconds) <> " s"))
            Just (Left (_ :: IOException)) -> do
                _ <- timeout 5000000 (waitForProcess ph)
                -- the reader has the whole of stderr once the process is gone
                err <- timeout 2000000 (readMVar errVar)
                throwIO (RestartHeld ("etcdctl lock " <> name <> " failed: " <> Text.take 200 (Text.strip (maybe "" decodeErr err))))
            Just (Right _) -> do
                say ("holding the lock " <> name)
                act
  where
    decodeErr = Text.pack . map (toEnum . fromIntegral) . ByteString.unpack
    start = do
        (_, mout, merr, ph) <- Binary.detachedStdin p0{std_out = CreatePipe, std_err = CreatePipe, close_fds = True} createProcess
        case (mout, merr) of
            (Just out, Just err) -> do
                errVar <- newEmptyMVar
                _ <- forkIO (try (ByteString.hGetContents err) >>= putMVar errVar . either (\(_ :: IOException) -> "") id)
                pure (out, ph, errVar)
            _ -> terminateProcess ph >> throwIO (RestartHeld "etcdctl lock: no pipes")
    stop (out, ph, _) = do
        release ph
        hClose out
    release :: ProcessHandle -> IO ()
    release ph = do
        running <- getProcessExitCode ph
        case running of
            Just _ -> pure ()
            Nothing -> do
                mpid <- getPid ph
                mapM_ (\pid -> try (signalProcess sigINT pid) >>= either (\(_ :: IOException) -> pure ()) pure) mpid
                done <- timeout 5000000 (waitForProcess ph)
                case done of
                    Just _ -> pure ()
                    Nothing -> terminateProcess ph >> () <$ waitForProcess ph
