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

Nothing here is secret: the agent serves plain HTTP with no authentication,
and the target file is host names, ports and labels. Where the agent listens
is the caller's decision ('nodeExporter' takes it), since a scrape target must
reach it and anything else that reaches it can read it too.
-}
module Salmon.Builtin.Nodes.Monitoring where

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
import Data.List (group, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import System.FilePath (isAbsolute)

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
    }
    deriving (Show, Eq)

{- | The exporter as Debian packages it, listening at the given address on
9100 (its registered port), as the @prometheus@ user the package creates,
with its default collectors and no sandboxing.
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
        }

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
-}
setup :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "prometheus-node-exporter") -> AgentConfig -> Op
setup r systemctl exporterBin cfg =
    Systemd.systemdService r systemctl trackConfig (systemdConfig cfg)
  where
    trackConfig :: Track' Systemd.Config
    trackConfig = Track $ \_ -> op "node-exporter-setup" (deps (refusal <> [justInstall exporterBin])) id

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
