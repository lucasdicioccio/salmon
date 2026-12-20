{- | Monitoring, deliberately thin (@specs\/pg-ha-control-plane.md@, §5): a
metrics agent on each machine, and the list of scrape targets a central
collector reads. No collector, no alert rules, no dashboards: those wait on
the choice of a monitoring stack (the spec's open question).

Two pieces, each in "Salmon.Builtin.Nodes.Haproxy"'s shape (a config value, a
pure renderer, a node that refuses what it would render wrongly):

* __The agent__ is Prometheus' @node_exporter@ ('AgentConfig', 'setup'). It
  has no configuration file: everything is a flag, so the flags live in the
  unit salmon writes, and a changed flag is a changed unit, hence a restart
  ('Systemd.systemdService' already notices that). The unit has the name of
  the one Debian's @prometheus-node-exporter@ ships, so salmon's, in
  @\/etc\/systemd\/system@, takes its place rather than running a second
  exporter on the same port.

* __The scrape targets__ are a file in Prometheus' file-based service
  discovery format ('ScrapeTargets', 'scrapeTargets'): a JSON list of
  @{"labels": {...}, "targets": ["host:port", ...]}@. Prometheus re-reads
  such a file when it changes, so writing it needs no restart and no
  knowledge of how the collector runs; any collector that reads
  @file_sd_configs@ (Prometheus, VictoriaMetrics' vmagent, Grafana Agent)
  can point at it. 'agentTarget' is where one piece meets the other.

By default nothing here is secret: the agent serves plain HTTP with no
authentication, and the target file is host names, ports and labels. Where
the agent listens is the caller's decision ('nodeExporter' takes it), since a
scrape target must reach it and anything else that reaches it can read it
too.

__TLS and authentication__ are opt-in and come from files salmon never
reads. The agent's is 'agent_web_config': a pre-provisioned exporter-toolkit
web configuration (certificate and key paths, a client CA, @basic_auth_users@
bcrypt hashes), passed as @--web.config.file@; node_exporter re-reads it on
every request, so rotating what it names needs no restart. The collector's
side is a Prometheus scrape-config file ('ScrapeConfig', 'scrapeConfig',
pure 'renderScrapeConfig', for @scrape_config_files@): one job per kind of
target over the same @file_sd_configs@ file, each with its scheme, the CA
file that verifies the exporters and the username and /password file/ it
sends, all paths on the collector. The targets file itself stays host names,
ports and labels.
-}
module Salmon.Builtin.Nodes.Monitoring where

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

import Control.Exception (Exception, throwIO)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Char as Char
import Data.List (group, isPrefixOf, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import Control.Monad (unless)
import System.Directory (doesFileExist)
import System.FilePath (isAbsolute, splitDirectories)

-------------------------------------------------------------------------------
-- The agent

-- | A @node_exporter@ on one machine.
data AgentConfig
    = AgentConfig
    { agent_executable :: FilePath
    -- ^ Debian's package installs @\/usr\/bin\/prometheus-node-exporter@;
    -- upstream's tarball is usually unpacked to @\/usr\/local\/bin\/node_exporter@
    , agent_unit_name :: Text
    , agent_listen_addr :: Text
    -- ^ an address of this machine; an IPv6 one is bracketed when rendered
    , agent_listen_port :: Int
    , agent_disable_defaults :: Bool
    -- ^ @--collector.disable-defaults@: only 'agent_collectors_enabled' run
    , agent_collectors_enabled :: [Text]
    -- ^ each one @--collector.NAME@
    , agent_collectors_disabled :: [Text]
    -- ^ each one @--no-collector.NAME@
    , agent_extra_flags :: [Text]
    -- ^ anything else, verbatim, each one @--flag@ or @--flag=value@
    -- (@--collector.textfile.directory=\/var\/lib\/node-exporter@, say)
    , agent_user :: Text
    , agent_group :: Text
    , agent_hardening :: Systemd.Hardening
    , agent_web_config :: Maybe FilePath
    -- ^ @--web.config.file@: a pre-provisioned exporter-toolkit web
    -- configuration (TLS certificate and key, client CA, basic-auth bcrypt
    -- hashes), readable by 'agent_user'. Salmon never reads it: the unit
    -- names its path, and 'setup' only checks that it exists. 'Nothing'
    -- renders nothing (plain HTTP, no authentication).
    }
    deriving (Show, Eq)

{- | The exporter as Debian packages it, listening at the given address on
9100 (its registered port), as the @prometheus@ user the package creates,
with its default collectors and no sandboxing ('hardenedExporter' adds
'hardening').
-}
nodeExporter :: Text -> AgentConfig
nodeExporter addr =
    AgentConfig
        { agent_executable = "/usr/bin/prometheus-node-exporter"
        , agent_unit_name = "prometheus-node-exporter.service"
        , agent_listen_addr = addr
        , agent_listen_port = 9100
        , agent_disable_defaults = False
        , agent_collectors_enabled = []
        , agent_collectors_disabled = []
        , agent_extra_flags = []
        , agent_user = "prometheus"
        , agent_group = "prometheus"
        , agent_hardening = Systemd.noHardening
        , agent_web_config = Nothing
        }

{- | A sandbox for the exporter (@systemd.exec(5)@ directives, Tier A of
@specs\/service-sandboxing.md@), for a caller to opt into with
'hardenedExporter' or a record update of 'agent_hardening'. 'nodeExporter'
does not set it: a changed unit file restarts the exporter.

What it is, and why each of the directives a 'Systemd.Hardening' could add
is in or out:

* @ProtectSystem=strict@: the exporter writes nothing. The whole tree is
  read-only to it, the API file systems (@\/proc@, @\/sys@, @\/dev@) stay
  readable, and @statfs@ on a read-only bind of a mount still reports that
  mount's size and free space, so the filesystem collector's numbers are the
  host's. Its @node_filesystem_readonly@ comes from the mount list it reads
  (@\/proc\/1\/mounts@, the host's), not from its own view.
* @PrivateTmp=yes@, @PrivateIPC=yes@: it uses neither @\/tmp@ nor System V
  IPC. A private @\/tmp@ is a directory of the host's @\/tmp@ bound in its
  place, on the same file system, so @statfs@ there still answers for the
  host's @\/tmp@. With 'agent_web_config', the file and the certificate and
  key it names are read through the read-only tree (they stay readable to
  'agent_user'), but none can live under @\/tmp@ or @\/var\/tmp@, which the
  exporter no longer sees: 'validateAgent' refuses such a web config path;
  the paths inside the file salmon never reads, so those are the operator's.
* @NoNewPrivileges=yes@ and an empty @CapabilityBoundingSet=@: it runs as an
  unprivileged user and needs no capability; what it reads under @\/proc@
  and @\/sys@ is world-readable.
* @RestrictAddressFamilies=AF_UNIX AF_INET AF_INET6 AF_NETLINK@: @AF_INET@\/
  @AF_INET6@ to serve, @AF_UNIX@ for the systemd collector's D-Bus socket
  (@\/run\/dbus\/system_bus_socket@), @AF_NETLINK@ for the collectors that
  ask the kernel over rtnetlink rather than parse a file: @netdev@ and @arp@
  do by default (without it both fail, "address family not supported by
  protocol"), @netclass@ with @--collector.netclass.netlink@.
* __Not__ @ProtectHome=yes@: it puts an empty, inaccessible mount over
  @\/home@, @\/root@ and @\/run\/user@, so a host whose @\/home@ is its
  own file system would be reported as that empty mount by the filesystem
  collector (or not at all), with no error to say so.
* __Not__ @ProtectHostname=yes@: its own UTS namespace is a copy taken at
  start, so a hostname changed afterwards would not reach @node_uname_info@
  until the exporter restarts.
* __Not__ @PrivateNetwork=yes@ or a network namespace: it serves on the
  host's addresses and reports the host's interfaces.
-}
hardening :: Systemd.Hardening
hardening =
    Systemd.noHardening
        { Systemd.harden_protect_system = Just Systemd.ProtectStrict
        , Systemd.harden_private_tmp = True
        , Systemd.harden_no_new_privileges = True
        , Systemd.harden_capability_bounding_set = Just []
        , Systemd.harden_restrict_address_families = ["AF_UNIX", "AF_INET", "AF_INET6", "AF_NETLINK"]
        , Systemd.harden_private_ipc = True
        }

-- | The same exporter, under 'hardening'.
hardenedExporter :: AgentConfig -> AgentConfig
hardenedExporter cfg = cfg{agent_hardening = hardening}

-- | @ADDR:PORT@ as @--web.listen-address@ and a scrape target spell it.
hostPort :: Text -> Int -> Text
hostPort host port = bracketed host <> ":" <> tshow port
  where
    bracketed h
        | Text.any (== ':') h = "[" <> h <> "]"
        | otherwise = h

-- | The exporter's command line, in declared order, after the executable.
agentArgs :: AgentConfig -> [Text]
agentArgs cfg =
    mconcat
        [ ["--web.listen-address=" <> hostPort cfg.agent_listen_addr cfg.agent_listen_port]
        , ["--web.config.file=" <> Text.pack path | Just path <- [cfg.agent_web_config]]
        , ["--collector.disable-defaults" | cfg.agent_disable_defaults]
        , fmap ("--collector." <>) cfg.agent_collectors_enabled
        , fmap ("--no-collector." <>) cfg.agent_collectors_disabled
        , cfg.agent_extra_flags
        ]

{- | Everything that would give the exporter a command line it refuses, or a
unit file that does not say what was meant, collected rather than
first-found. Empty means renderable.
-}
validateAgent :: AgentConfig -> [Text]
validateAgent cfg =
    mconcat
        [ ["executable " <> quoted (Text.pack cfg.agent_executable) <> " is not an absolute path" | not (isAbsolute cfg.agent_executable)]
        , ["unit name " <> quoted cfg.agent_unit_name <> " does not end in .service" | not (".service" `Text.isSuffixOf` cfg.agent_unit_name) || not (oneWord cfg.agent_unit_name)]
        , ["listen address " <> quoted cfg.agent_listen_addr <> " is not a host" | not (validHost cfg.agent_listen_addr)]
        , ["port " <> tshow cfg.agent_listen_port <> " is not a port" | not (validPort cfg.agent_listen_port)]
        , ["collector name " <> quoted n <> " is not a collector name" | n <- collectors, not (validCollector n)]
        , ["collector " <> quoted n <> " is both enabled and disabled" | n <- dedup cfg.agent_collectors_enabled, n `elem` cfg.agent_collectors_disabled]
        , ["collector " <> quoted n <> " is named more than once" | n <- duplicates cfg.agent_collectors_enabled <> duplicates cfg.agent_collectors_disabled]
        , ["extra flag " <> quoted f <> " is not one --flag[=value] word" | f <- cfg.agent_extra_flags, not (validFlag f)]
        , ["web config " <> quoted (Text.pack path) <> " is not an absolute path" | Just path <- [cfg.agent_web_config], not (isAbsolute path)]
        , ["web config " <> quoted (Text.pack path) <> " is not a path systemd passes through untouched" | Just path <- [cfg.agent_web_config], not (validFlag ("--web.config.file=" <> Text.pack path))]
        , [ "web config " <> quoted (Text.pack path) <> " is under " <> Text.pack d <> ", which the unit's PrivateTmp=yes hides from the exporter"
          | Just path <- [cfg.agent_web_config]
          , Systemd.harden_private_tmp cfg.agent_hardening
          , d <- ["/tmp", "/var/tmp"]
          , splitDirectories d `isPrefixOf` splitDirectories path
          ]
        , ["user " <> quoted cfg.agent_user <> " is not one word" | not (oneWord cfg.agent_user)]
        , ["group " <> quoted cfg.agent_group <> " is not one word" | not (oneWord cfg.agent_group)]
        ]
  where
    collectors = cfg.agent_collectors_enabled <> cfg.agent_collectors_disabled
    validCollector n = not (Text.null n) && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '_') n
    -- a flag is a single word systemd passes through untouched: no quoting,
    -- no specifier (%), no variable ($), no escape
    validFlag f =
        "--" `Text.isPrefixOf` f
            && Text.length f > 2
            && Text.all (\c -> Char.isPrint c && not (Char.isSpace c) && c `notElem` ("\"'\\%$;" :: String)) f

newtype InvalidAgent = InvalidAgent [Text]
    deriving (Show)

instance Exception InvalidAgent

{- | Installs the exporter and runs it as a systemd service with 'agentArgs'.

A configuration 'validateAgent' objects to installs nothing and writes no
unit: a node before the unit throws every objection, since a unit whose
command line the exporter refuses is a service that restarts forever.

With 'agent_web_config', a node before the unit also refuses while the file
is missing (for the same reason). It asks only whether the path exists: the
file holds password hashes, so nothing reads it but the exporter.
-}
setup :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "prometheus-node-exporter") -> AgentConfig -> Op
setup r systemctl exporterBin cfg =
    Systemd.systemdService r systemctl trackConfig (systemdConfig cfg)
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ -> op "node-exporter-setup" (deps (refusal <> webConfig <> [justInstall exporterBin])) id

    webConfig :: [Op]
    webConfig = [webConfigInPlace path | Just path <- [cfg.agent_web_config]]

    refusal :: [Op]
    refusal = case validateAgent cfg of
        [] -> []
        problems ->
            [ op "node-exporter-invalid" nodeps $ \actions ->
                actions
                    { help = "refuses an invalid node_exporter configuration"
                    , notes = problems
                    , ref = mkRef "monitoring-invalid-agent" cfg.agent_unit_name
                    , up = throwIO (InvalidAgent problems)
                    }
            ]

{- | A pre-provisioned file the agent reads, in place. Its @check@ and @up@
ask whether the path exists and never open it; @down@ leaves it (salmon did
not make it).
-}
webConfigInPlace :: FilePath -> Op
webConfigInPlace path =
    op "node-exporter-web-config" nodeps $ \actions ->
        actions
            { help = "node_exporter's web configuration is in place"
            , notes = ["pre-provisioned, never read by salmon: " <> Text.pack path]
            , ref = mkRef "monitoring-agent-web-config" path
            , check = do
                present <- doesFileExist path
                pure (if present then Success else Failure "missing: node_exporter would refuse to start")
            , up = do
                present <- doesFileExist path
                unless present $ throwIO (MissingWebConfig path)
            }

newtype MissingWebConfig = MissingWebConfig FilePath
    deriving (Show)

instance Exception MissingWebConfig

-- | The unit 'setup' writes.
systemdConfig :: AgentConfig -> Systemd.Config
systemdConfig cfg = Systemd.Config Systemd.System "/etc/systemd/system" cfg.agent_unit_name unit svc install
  where
    unit :: Systemd.Unit
    unit = Systemd.Unit "Prometheus node_exporter (from Salmon)" "network-online.target"

    svc :: Systemd.Service
    svc = Systemd.Service Systemd.Simple cfg.agent_user cfg.agent_group "0022" start Systemd.OnFailure Systemd.Process "/" cfg.agent_hardening

    start :: Systemd.Start
    start = Systemd.Start cfg.agent_executable (agentArgs cfg)

    install :: Systemd.Install
    install = Systemd.Install "multi-user.target"

-------------------------------------------------------------------------------
-- Scrape targets

-- | One endpoint a collector scrapes.
data Target
    = Target
    { target_host :: Text
    , target_port :: Int
    }
    deriving (Show, Eq, Ord)

-- | Where the collector reaches the agent 'cfg' running on @host@.
agentTarget :: Text -> AgentConfig -> Target
agentTarget host cfg = Target host cfg.agent_listen_port

renderTarget :: Target -> Text
renderTarget t = hostPort t.target_host t.target_port

-- | Targets sharing their labels (@job@, @env@, @role@, ...).
data TargetGroup
    = TargetGroup
    { group_labels :: Map Text Text
    , group_targets :: [Target]
    }
    deriving (Show, Eq)

-- | One file a collector discovers targets in.
data ScrapeTargets
    = ScrapeTargets
    { scrape_file :: FilePath
    -- ^ in a directory the collector's @file_sd_configs@ globs, e.g.
    -- @\/etc\/prometheus\/file_sd\/salmon-nodes.json@; Prometheus reads a
    -- @.json@ file as JSON and anything else as YAML (of which JSON is a
    -- subset)
    , scrape_groups :: [TargetGroup]
    }
    deriving (Show, Eq)

{- | Everything the collector would refuse in the file, or read as something
else, collected. An empty list of groups (or of targets) is valid: it is how
a file says there is nothing to scrape.
-}
validateTargets :: ScrapeTargets -> [Text]
validateTargets st =
    mconcat
        [ ["file " <> quoted (Text.pack st.scrape_file) <> " is not an absolute path" | not (isAbsolute st.scrape_file)]
        , ["label name " <> quoted n <> " is not a label name" | n <- dedup (concatMap (Map.keys . (.group_labels)) st.scrape_groups), not (validLabel n)]
        , ["target host " <> quoted t.target_host <> " is not a host" | t <- allTargets, not (validHost t.target_host)]
        , ["target port " <> tshow t.target_port <> " is not a port" | t <- allTargets, not (validPort t.target_port)]
        , ["target " <> renderTarget t <> " is listed more than once in a group" | g <- st.scrape_groups, t <- duplicates g.group_targets]
        ]
  where
    allTargets = concatMap (.group_targets) st.scrape_groups
    validLabel n = case Text.uncons n of
        Just (c, rest) -> (Char.isAsciiUpper c || Char.isAsciiLower c || c == '_') && Text.all (\x -> Char.isAscii x && (Char.isAlphaNum x || x == '_')) rest
        Nothing -> False

newtype InvalidTargets = InvalidTargets [Text]
    deriving (Show)

instance Exception InvalidTargets

{- | The file, as Prometheus' @file_sd_configs@ reads it. Pure: groups and
targets in declared order, labels sorted by name, every string JSON-escaped,
two-space indented, so the same targets are the same bytes.
-}
renderTargets :: [TargetGroup] -> Text
renderTargets [] = "[]\n"
renderTargets groups = "[\n" <> Text.intercalate ",\n" (fmap renderGroup groups) <> "\n]\n"
  where
    renderGroup :: TargetGroup -> Text
    renderGroup g =
        "  {\n"
            <> Text.intercalate
                ",\n"
                [ field "labels" "{" "}" [jsonString k <> ": " <> jsonString v | (k, v) <- Map.toAscList g.group_labels]
                , field "targets" "[" "]" (fmap (jsonString . renderTarget) g.group_targets)
                ]
            <> "\n  }"

    field :: Text -> Text -> Text -> [Text] -> Text
    field name open close [] = "    " <> jsonString name <> ": " <> open <> close
    field name open close items =
        "    "
            <> jsonString name
            <> ": "
            <> open
            <> "\n"
            <> Text.intercalate ",\n" (fmap ("      " <>) items)
            <> "\n    "
            <> close

jsonString :: Text -> Text
jsonString = Text.decodeUtf8 . LByteString.toStrict . Aeson.encode . Aeson.String

{- | Writes the scrape-target file into its directory (a shared one: created
if missing, never removed, since the collector's own files live there too).
@down@ removes the file, which a collector reads as "these targets are gone".

An invalid list is not written: the node throws every objection, since a file
the collector refuses is one it keeps ignoring, while it goes on scraping the
targets it read last.
-}
scrapeTargets :: ScrapeTargets -> Op
scrapeTargets st = case validateTargets st of
    [] -> op "monitoring-scrape-targets" (deps [targetsFile]) id
    problems ->
        op "monitoring-scrape-targets" nodeps $ \actions ->
            actions
                { help = "refuses an invalid scrape-target list"
                , notes = problems
                , ref = mkRef "monitoring-invalid-scrape-targets" st.scrape_file
                , up = throwIO (InvalidTargets problems)
                }
  where
    targetsFile = FS.filecontentsInSharedDir $ FS.FileContents st.scrape_file (renderTargets st.scrape_groups)

-------------------------------------------------------------------------------
-- The collector's scrape configuration

{- | One Prometheus scrape job reading 'ScrapeTargets' files. Every path is
on the collector; none of them is read here.
-}
data ScrapeJob
    = ScrapeJob
    { sj_name :: Text
    -- ^ @job_name@, unique in the collector's whole configuration
    , sj_files :: [FilePath]
    -- ^ the @file_sd_configs@ files it reads
    , sj_keep_job :: Maybe Text
    -- ^ keeps only the targets whose @job@ label is this one (a file's
    -- @job@ label wins over the scrape config's), so that several jobs
    -- with different credentials can share one targets file
    , sj_ca_file :: Maybe FilePath
    -- ^ 'Just': @scheme: https@, the exporters' certificates verified
    -- against this CA file (and the target's host). 'Nothing': plain HTTP.
    , sj_basic_auth :: Maybe (Text, FilePath)
    -- ^ the username and the /file/ holding the password Prometheus sends
    -- (@password_file@, re-read at each scrape). Only over TLS.
    }
    deriving (Show, Eq)

-- | One file in a directory the collector's @scrape_config_files@ globs.
data ScrapeConfig
    = ScrapeConfig
    { scrape_config_file :: FilePath
    , scrape_jobs :: [ScrapeJob]
    }
    deriving (Show, Eq)

{- | What Prometheus would refuse in the file, or what would send a password
in clear, collected.
-}
validateScrapeConfig :: ScrapeConfig -> [Text]
validateScrapeConfig sc =
    mconcat
        [ ["file " <> quoted (Text.pack sc.scrape_config_file) <> " is not an absolute path" | not (isAbsolute sc.scrape_config_file)]
        , ["a scrape job has an empty name" | any (Text.null . (.sj_name)) sc.scrape_jobs]
        , ["scrape job " <> quoted n <> " is declared more than once" | n <- duplicates (fmap (.sj_name) sc.scrape_jobs)]
        , [ "scrape job " <> quoted j.sj_name <> " names the relative path " <> quoted (Text.pack f)
          | j <- sc.scrape_jobs
          , f <- j.sj_files <> maybe [] pure j.sj_ca_file <> maybe [] (pure . snd) j.sj_basic_auth
          , not (isAbsolute f)
          ]
        , ["scrape job " <> quoted j.sj_name <> " reads no targets file" | j <- sc.scrape_jobs, null j.sj_files]
        , ["scrape job " <> quoted j.sj_name <> " would send its password over plain HTTP" | j <- sc.scrape_jobs, Just _ <- [j.sj_basic_auth], Nothing <- [j.sj_ca_file]]
        , ["scrape job " <> quoted j.sj_name <> " has an empty username" | j <- sc.scrape_jobs, Just (u, _) <- [j.sj_basic_auth], Text.null u]
        ]

newtype InvalidScrapeConfig = InvalidScrapeConfig [Text]
    deriving (Show)

instance Exception InvalidScrapeConfig

{- | The file, as Prometheus' @scrape_config_files@ reads it (YAML; every
string a JSON-escaped double-quoted scalar, which YAML reads as the same
string). Pure: jobs in declared order.
-}
renderScrapeConfig :: [ScrapeJob] -> Text
renderScrapeConfig [] = scrapeConfigHeader <> "scrape_configs: []\n"
renderScrapeConfig jobs = scrapeConfigHeader <> "scrape_configs:\n" <> Text.concat (fmap renderJob jobs)
  where
    renderJob :: ScrapeJob -> Text
    renderJob j =
        Text.unlines $
            mconcat
                [ ["  - job_name: " <> jsonString j.sj_name]
                , case j.sj_ca_file of
                    Nothing -> []
                    Just ca ->
                        [ "    scheme: \"https\""
                        , "    tls_config:"
                        , "      ca_file: " <> jsonString (Text.pack ca)
                        ]
                , case j.sj_basic_auth of
                    Nothing -> []
                    Just (user, file) ->
                        [ "    basic_auth:"
                        , "      username: " <> jsonString user
                        , "      password_file: " <> jsonString (Text.pack file)
                        ]
                , ["    file_sd_configs:", "      - files:"]
                , ["          - " <> jsonString (Text.pack f) | f <- j.sj_files]
                , case j.sj_keep_job of
                    Nothing -> []
                    Just job ->
                        [ "    relabel_configs:"
                        , "      - source_labels: [\"job\"]"
                        , "        regex: " <> jsonString (regexQuote job)
                        , "        action: \"keep\""
                        ]
                ]
    -- Prometheus anchors the regex; a job label is matched literally
    regexQuote = Text.concatMap (\c -> if c `elem` (".+*?()|[]{}^$\\" :: String) then Text.pack ['\\', c] else Text.singleton c)

scrapeConfigHeader :: Text
scrapeConfigHeader = "# written by salmon (Salmon.Builtin.Nodes.Monitoring); edits are overwritten\n"

{- | Writes the scrape-config file into its (shared) directory; @down@
removes the file, never the directory. The collector reads it at its next
reload. An invalid configuration is not written: the node throws every
objection.
-}
scrapeConfig :: ScrapeConfig -> Op
scrapeConfig sc = case validateScrapeConfig sc of
    [] -> op "monitoring-scrape-config" (deps [file]) id
    problems ->
        op "monitoring-scrape-config" nodeps $ \actions ->
            actions
                { help = "refuses an invalid scrape configuration"
                , notes = problems
                , ref = mkRef "monitoring-invalid-scrape-config" sc.scrape_config_file
                , up = throwIO (InvalidScrapeConfig problems)
                }
  where
    file = FS.filecontentsInSharedDir $ FS.FileContents sc.scrape_config_file (renderScrapeConfig sc.scrape_jobs)

-------------------------------------------------------------------------------

validHost :: Text -> Bool
validHost h = not (Text.null h) && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("-._:" :: String))) h

validPort :: Int -> Bool
validPort p = p >= 1 && p <= 65535

oneWord :: Text -> Bool
oneWord t = not (Text.null t) && not (Text.any (\c -> Char.isSpace c || c == '#' || c == '"' || c == '\'') t)

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

duplicates :: (Ord a) => [a] -> [a]
duplicates xs = [x | (x : _ : _) <- group (sort xs)]

dedup :: (Ord a) => [a] -> [a]
dedup = Set.toList . Set.fromList

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
