{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

module Salmon.Builtin.CommandLine where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Control.Concurrent.STM (atomically, writeTChan)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, join, unless, void, when)
import Data.Foldable (traverse_)
import qualified Data.List.NonEmpty as NEList
import Control.Monad.Identity
import Data.Aeson (FromJSON (..), ToJSON, eitherDecode, encode)
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Lazy as LBysteString
import Data.Maybe (fromJust, fromMaybe, isJust)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (doesFileExist)
import System.Environment (getArgs, getProgName)
import System.FilePath (isAbsolute)
import Data.Either (rights)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Options.Applicative
import qualified Options.Applicative
import Options.Generic
import System.Exit (ExitCode (..), exitFailure, exitWith)
import Control.Exception (IOException, bracket, try)
import System.IO (BufferMode (..), Handle, IOMode (AppendMode), hPutStrLn, hSetBuffering, openFile, stderr, stdin, stdout)
import qualified System.Posix.IO as Posix
import qualified System.Posix.Signals as Signals

import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Concurrency as Concurrency
import Salmon.Op.Configure
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.PassPhase (PassPhase (..))
import qualified Salmon.Op.Gather as Gather
import qualified Salmon.Op.PassPhase as PassPhase
import Salmon.Op.Ref (Ref)
import Salmon.Op.Rewrite (Phase (..), Rewrite, Rewritten)
import qualified Salmon.Op.Rewrite as Rewrite
import Salmon.Op.Eval
import Salmon.Op.OpGraph
import Salmon.Op.Track

import qualified Salmon.Actions.Ask as Ask
import Salmon.Actions.Dot as Dot
import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Registry as Registry
import qualified Salmon.Actions.Follow.Registry.Http as Registry.Http
import qualified Salmon.Actions.Follow.Scheduler as Scheduler
import qualified Salmon.Actions.Follow.Signature as Signature
import qualified Salmon.Actions.Follow.Switch as Switch
import Salmon.Actions.Help as Help
import qualified Salmon.Actions.PlanRun as PlanRun
import qualified Salmon.Actions.Query as Query
import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Actions.Serve.Certificate as Certificate
import Salmon.Actions.Serve.Certificate (AcmeOptions (..))
import qualified Salmon.Actions.Serve.Events as Events
import qualified Salmon.Actions.Serve.Journal as Journal
import Salmon.Actions.Serve.Journal (Entry (..))
#ifdef SALMON_HTTP_SERVER
import qualified Salmon.Actions.Serve.Http as Http
#else
-- built with -http-server: the same names, refusing (see 'httpServerAvailable')
import qualified Salmon.Actions.Serve.NoHttp as Http
#endif
import qualified Salmon.Actions.Serve.Socket as Socket
import qualified Salmon.Actions.Serve.StatusSink as StatusSink
-- 'CheckResult' constructors are hidden: 'Success'/'Failure' collide with
-- optparse-applicative's 'ParserResult' ones, which this module pattern
-- matches on. Nothing here needs a 'CheckResult'.
import Salmon.Actions.UpDown as UpDown hiding (Failure, Success)
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Console as Console
import qualified Salmon.Builtin.Question as Question
import qualified Salmon.Op.Window as Window
import Salmon.Reporter
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Reporter.Tagged as Tagged

data Command seed
    = Config seed
    | Query QueryCommand
    | Run RunCommand
    deriving (Eq, Ord, Generic, Show)

-- | Kept for the JSON/remote-call contract in "Salmon.Builtin.Nodes.Self"
-- ('CLI.RemoteCall'/'argForBaseCommand') — a self-call is always a plain
-- 'Up' today, never plan-aware, so this never needs a plan file field.
data BaseCommand
    = Up
    | Down
    | Tree
    | DAG
    | Serve
    deriving (Eq, Ord, Generic, Show, Read)

argForBaseCommand :: BaseCommand -> Text
argForBaseCommand = \case
    Up -> "up"
    Down -> "down"
    Tree -> "tree"
    DAG -> "dag"
    Serve -> "serve"

-- | The @run@ subcommand's own subcommands. Parsed by hand (rather than via
-- 'Options.Generic''s derived 'ParseRecord', which 'BaseCommand' still uses
-- for its own, unrelated JSON contract) so that @up@ can carry an optional
-- @--plan@/@--force-stale-plan@ pair.
data RunCommand
    = -- | @run up@, optionally honoring a @query plan@-emitted 'Query.Plan' file.
      -- The windows (@--maintenance-window@) outside which 'Window.disruptive'
      -- nodes are held, and whether to ignore them (@--override-window@).
      -- Last, @--phase build@: run only the build phase of a two-phase pass
      -- ("Salmon.Op.PassPhase"); 'Nothing', the default, runs everything.
      -- And @--ask@: put the graph's open questions to a person
      -- ("Salmon.Actions.Ask"); without it they are only listed.
      RunUp !(Maybe FilePath) !Bool !ReportFormat ![Text] !Bool !(Maybe PassPhase) !(Maybe Ask.AskWith)
    | -- | @run down@, optionally honoring a plan file as 'RunUp' does: what the
      -- plan leaves out stays, and so does all that stands under it
      -- ("Salmon.Actions.PlanRun"). The 'Bool' is @--force-stale-plan@,
      -- refused without a plan.
      RunDown !(Maybe FilePath) !Bool !ReportFormat
    | RunTree
    | RunDAG
    | -- | @run questions@: what the graph asks a person, and where each
      -- question stands; @--json@ for an array of them
      RunQuestions !Bool
    | -- | @run answer NAME ...@
      RunAnswer !Ask.AnswerArgs
    | -- | @run serve@, optionally capping how many nodes converge at once
      -- per pass (R6 in @specs/per-node-state-machines-remaining.md@;
      -- 'Nothing' is unbounded, matching every version of @serve@ before
      -- this flag existed), what the loop does before reading any input
      -- ('StartupOptions': @--no-supervise@, @--up-directive FILE@), and
      -- optionally starting with @autoconverge@ off
      -- (@--no-autoconverge@; 'False' is the default, matching every
      -- version of @serve@ before the setting existed). Then pull mode
      -- ("Salmon.Actions.Follow"): a registry to follow (@--follow
      -- REGISTRY@, a directory, @git+URL@, an HTTP URL, @dns:ZONE@ or a
      -- bucket — see "Salmon.Actions.Follow.Registry"), the labels to
      -- fetch from it (@--label L@,
      -- repeatable; both or neither), and the fetcher's schedule
      -- ('FollowOptions'). Last, optionally listening for the same
      -- line protocol on a unix socket (@--listen PATH@, milestone 2 of
      -- @specs/generic-server.md@; see "Salmon.Actions.Serve.Socket"),
      -- stdin still read beside it, and for HTTP on a second unix socket
      -- (@--http PATH@, milestone 3; see "Salmon.Actions.Serve.Http").
      -- Last, the status sink ('SinkOptions', milestone 5 of
      -- @specs/pull-mode.md@; see "Salmon.Actions.Serve.StatusSink").
      -- The HTTP server's event stream keeps @--events-ring N@ events for a
      -- client to resume from (milestone 4; see "Salmon.Actions.Serve.Events").
      -- Last of all, the same HTTP over the network ('TcpOptions', milestone
      -- 8): @--http-tcp HOST:PORT@ with @--tls-cert@, @--tls-key@ and
      -- @--token-file@, all three or nothing. And whether every HTTP
      -- listener refuses @POST \/command@ (@--http-read-only@; 'False', the
      -- default, is every version before the flag; see 'Http.Access').
      -- Then the maintenance windows and @--override-window@, as for
      -- 'RunUp' (see 'Serve.serveObservedWith' for what @serve@ does with them).
      -- Finally @--once@ ('Serve.AfterFirstPass': end after the first
      -- convergence pass and exit with its verdict) and @--linger SECONDS@
      -- (keep the listeners answering reads that long before exiting; only
      -- with @--once@). And how @--http-tcp@ gets its certificate by itself
      -- ('AcmeOptions', 'validateNetworkOptions').
      RunServe !(Maybe Int) !StartupOptions !Bool !ReportFormat !(Maybe FilePath) ![Text] !FollowOptions !(Maybe FilePath) !(Maybe FilePath) !Int !SinkOptions !TcpOptions !Bool ![Text] !Bool !Bool !(Maybe Int) !AcmeOptions
    | -- | @run serve-check --nonce N@ and the flags of @run serve@: what a
      -- follower runs another binary with before it takes its place
      -- ('Switch.checkCandidate'). Reads, and answers on standard output.
      RunServeCheck !Text !RunCommand
    deriving (Eq, Ord, Generic, Show)

{- | The four flags that put the HTTP surface on a network, as typed. What
they mean together is 'validateTcpOptions': there is no way to spell a
plaintext listener, and the only accepted shapes are none of them or all of
them.
-}
data TcpOptions = TcpOptions
    { tcpBind :: !(Maybe String)
    -- ^ @--http-tcp HOST:PORT@
    , tcpCert :: !(Maybe FilePath)
    -- ^ @--tls-cert FILE@
    , tcpKey :: !(Maybe FilePath)
    -- ^ @--tls-key FILE@
    , tcpTokenFile :: !(Maybe FilePath)
    -- ^ @--token-file FILE@
    , tcpSessionLifetime :: !(Maybe Double)
    -- ^ @--session-lifetime SECONDS@, @0@ for none
    , tcpSessionIdle :: !(Maybe Double)
    -- ^ @--session-idle SECONDS@, @0@ for none
    }
    deriving (Eq, Ord, Generic, Show)

instance FromJSON TcpOptions
instance ToJSON TcpOptions

{- | Whether this @salmon-ops@ was built with its @http-server@ flag (the
default), i.e. whether @run serve --http@\/@--http-tcp@ can do anything.
Without it the library has no warp, warp-tls or wai in its plan, and the
loop runs over standard input and @--listen@ only.
-}
httpServerAvailable :: Bool
#ifdef SALMON_HTTP_SERVER
httpServerAvailable = True
#else
httpServerAvailable = False
#endif

-- | What @run serve@ says when given an HTTP flag it was built without.
httpServerUnavailable :: String
httpServerUnavailable = "this binary was built with salmon-ops -http-server: --http and --http-tcp are not available (rebuild with the flag on, its default)"

-- | No network listener at all: the default.
noTcp :: TcpOptions
noTcp = TcpOptions Nothing Nothing Nothing Nothing Nothing Nothing

-- | A validated 'TcpOptions': where to listen and the three files, all present.
data TcpListen = TcpListen
    { tcpHost :: !String
    , tcpPort :: !Int
    , tcpCertFile :: !FilePath
    , tcpKeyFile :: !FilePath
    , tcpTokenPath :: !FilePath
    , tcpSessionPolicy :: !Http.SessionPolicy
    -- ^ 'Http.defaultSessionPolicy' with whatever @--session-*@ said
    }
    deriving (Eq, Show)

{- | The loud default, as a pure function so it can be tested without a
process: 'Nothing' when none of the four is given; a 'TcpListen' when all
four are and the address parses; otherwise the message the binary exits
with, naming every flag that is missing — so an operator who typed
@--http-tcp@ alone is told about all three at once rather than one per
attempt — or, for @--tls-cert@\/@--tls-key@\/@--token-file@ without
@--http-tcp@, that they do nothing on their own. @HOST@ is never implied:
@:8443@ is refused, since listening on every address is exactly the thing
that should have to be spelled out (@0.0.0.0:8443@ does it). An IPv6 address
is written in brackets, @[::1]:8443@. @--session-lifetime@\/@--session-idle@
are the browser sign-in's limits ('Http.SessionPolicy'), @0@ turning one
off, a negative one refused, and like the files they do nothing without
@--http-tcp@.
-}
validateTcpOptions :: TcpOptions -> Either Text (Maybe TcpListen)
validateTcpOptions opts =
    case opts.tcpBind of
        Nothing
            | null given -> Right Nothing
            | otherwise -> Left (Text.intercalate ", " given <> " need --http-tcp HOST:PORT to apply to; there is no network listener without it")
        Just hostPort ->
            case missing of
                [] -> do
                    (host, port) <- parseHostPort hostPort
                    lifetime <- limit "--session-lifetime" opts.tcpSessionLifetime Http.defaultSessionPolicy.sessionLifetime
                    idle <- limit "--session-idle" opts.tcpSessionIdle Http.defaultSessionPolicy.sessionIdle
                    Right (Just (TcpListen host port (fromJust opts.tcpCert) (fromJust opts.tcpKey) (fromJust opts.tcpTokenFile) (Http.SessionPolicy lifetime idle)))
                _ ->
                    Left
                        ( "--http-tcp needs "
                            <> Text.intercalate ", " missing
                            <> ": a salmon server never listens on a network without TLS and a token"
                        )
  where
    named =
        [ ("--tls-cert", opts.tcpCert)
        , ("--tls-key", opts.tcpKey)
        , ("--token-file", opts.tcpTokenFile)
        ]
    given =
        [flag | (flag, Just _) <- named]
            ++ [flag | (flag, True) <- [("--session-lifetime", isJust opts.tcpSessionLifetime), ("--session-idle", isJust opts.tcpSessionIdle)]]
    missing = [flag | (flag, Nothing) <- named]
    limit :: Text -> Maybe Double -> Maybe Double -> Either Text (Maybe Double)
    limit flag typed dflt =
        case typed of
            Nothing -> Right dflt
            Just 0 -> Right Nothing
            Just n
                | n > 0 -> Right (Just n)
                | otherwise -> Left (flag <> ": not a number of seconds: " <> Text.pack (show n) <> " (0 turns it off)")

-- | A network listener that gets its own certificate: 'TcpListen' without the files.
data AcmeListen = AcmeListen
    { acmeTcpHost :: !String
    , acmeTcpPort :: !Int
    , acmeTokenPath :: !FilePath
    , acmeSessionPolicy :: !Http.SessionPolicy
    , acmeWanted :: !Certificate.Wanted
    }
    deriving (Eq, Show)

{- | 'validateTcpOptions' and nothing else without an @--acme-*@ flag. With
one, the certificate is ordered rather than read, so @--tls-cert@ and
@--tls-key@ are refused beside it, everything still missing is named at
once, and the listener keeps its token.
-}
validateNetworkOptions :: TcpOptions -> AcmeOptions -> Either Text (Maybe (Either TcpListen AcmeListen))
validateNetworkOptions opts acme
    | acme == Certificate.noAcme = fmap Left <$> validateTcpOptions opts
    | not (null files) =
        Left (Text.intercalate ", " files <> " and " <> given <> " are two ways to have a certificate: give the one or the other")
    | not (null missing) =
        Left (given <> ": ordering a certificate also needs " <> Text.intercalate ", " missing)
    | otherwise = do
        wanted <- Certificate.validateAcmeOptions acme
        listen <- validateTcpOptions opts{tcpCert = Just "", tcpKey = Just ""}
        forM ((,) <$> wanted <*> listen) $ \(w, t) -> do
            case w.wantedChallenge of
                Certificate.Http01 host port
                    | port /= 0 && (host, port) == (t.tcpHost, t.tcpPort) -> Left "--acme-http and --http-tcp are the same address: the challenges are answered over plain HTTP, on a port of their own"
                _ -> Right ()
            Right (Right (AcmeListen t.tcpHost t.tcpPort t.tcpTokenPath t.tcpSessionPolicy w))
  where
    given = Text.intercalate ", " (Certificate.acmeFlagsGiven acme)
    files = [flag | (flag, Just _) <- [("--tls-cert", opts.tcpCert), ("--tls-key", opts.tcpKey)]]
    missing =
        [flag | (flag, True) <- [("--http-tcp", not (isJust opts.tcpBind)), ("--token-file", not (isJust opts.tcpTokenFile))]]
            ++ Certificate.acmeFlagsMissing acme

-- | What @run serve@ says to the @--acme-*@ flags in a binary that has nobody to order with.
acmeUnavailable :: Text
acmeUnavailable = "this binary cannot order certificates: it was built without a certificate provider (CommandLine.hookCertificates; the salmon-ops-acme package has one). Give --tls-cert and --tls-key instead of the --acme-* options"

-- | @HOST:PORT@, with @[v6]:PORT@ for an IPv6 address; the port is 0..65535.
parseHostPort :: String -> Either Text (String, Int)
parseHostPort = Http.parseHostPortFor "--http-tcp"

{- | @--status-sink PATH|URL@, @--status-sink-interval SECONDS@ (default
'StatusSink.defaultInterval') and @--status-sink-host NAME@: where this
host's status document is written, how often between the writes a
convergence pass or a follow injection triggers on their own, and what the
document's @host@ says — 'StatusSink.hostName' (@uname -n@) when not given.
Naming it is for two loops on one machine (a fold shows two rows naming one
host otherwise) and for a container whose node name means nothing to the
reader. 'Nothing' for the path writes none.
-}
data SinkOptions = SinkOptions
    { sinkPath :: !(Maybe FilePath)
    , sinkInterval :: !Int
    , sinkHost :: !(Maybe Text)
    }
    deriving (Eq, Ord, Generic, Show)

instance FromJSON SinkOptions
instance ToJSON SinkOptions

{- | What @run serve@ does before it reads a line of input, so that a loop
started by a unit file or a script needs nothing typed on standard input:
@--no-supervise@ is @supervise off@ and each @--up-directive FILE@
(repeatable, in order) is @up-directive FILE@, run as the loop's first
commands under the @startup@ origin and before standard input, a socket
client, an HTTP request or the fetcher's first round is read (see
'Serve.linesProducer'). Neither changes what the commands mean: an
@--up-directive@ converges at once unless @--no-autoconverge@ holds it for a
@converge@, and a @supervise on@ typed later is obeyed. The defaults run
nothing, which is every version before the flags.
-}
data StartupOptions = StartupOptions
    { startupSupervise :: !Bool
    -- ^ 'False' with @--no-supervise@
    , startupDirectives :: ![FilePath]
    -- ^ @--up-directive FILE@, in the order given
    , startupJournal :: !(Maybe FilePath)
    -- ^ @--journal FILE@: start from the declarations in it, before any of
    -- the above, and keep it ("Salmon.Actions.Serve.Journal"). 'Nothing',
    -- the default, starts from nothing and writes nothing.
    }
    deriving (Eq, Ord, Generic, Show)

instance FromJSON StartupOptions
instance ToJSON StartupOptions

-- | Supervision on, no directive: what @run serve@ starts with by default.
noStartup :: StartupOptions
noStartup = StartupOptions True [] Nothing

{- | The serve-command lines 'StartupOptions' stands for, in the order they
run: @supervise off@ first, so that nothing a directive brings up is tended
in between, then each directive.
-}
startupLines :: StartupOptions -> [String]
startupLines o =
    ["supervise off" | not o.startupSupervise]
        <> ["up-directive " <> Serve.quoteArg path | path <- o.startupDirectives]

instance FromJSON RunCommand
instance ToJSON RunCommand

{- | The @--follow-*@ flags: the scheduler's numbers
("Salmon.Actions.Follow.Scheduler"), in seconds where they are durations,
then the cache directory (@--follow-cache DIR@; none by default, in which
case nothing survives a restart) and @--follow-refuse-older@ (see
'Follow.followRefuseOlder'). @--follow-interval@ is milestone 2's name for
the base delay, kept as a synonym of @--follow-base@; either may be given,
the base's own flag wins. Then the backends' own knobs (milestone 6):
@--follow-timeout@ for the HTTP-backed ones, @--follow-workdir@ for the git
checkout, @--follow-bucket-endpoint@ for an S3-compatible store. Last,
@--follow-key FILE@ (repeatable): the public keys a document must be signed
by ("Salmon.Actions.Follow.Signature"); with none given, documents are
taken as they come — __unsigned mode is the default__.
-}
data FollowOptions = FollowOptions
    { followBase :: !(Maybe Int)
    , followInterval :: !(Maybe Int)
    , followFactor :: !Double
    , followCap :: !Int
    , followJitter :: !Double
    , followDebounce :: !Int
    , followMaxWait :: !Int
    , followCacheDir :: !(Maybe FilePath)
    , followRefuseOlder :: !Bool
    , followTimeout :: !Int
    , followWorkdir :: !(Maybe FilePath)
    , followBucketEndpoint :: !(Maybe Text)
    , followKeys :: ![FilePath]
    -- ^ each @FILE@ (a key that speaks for any label) or @LABEL=FILE@ (one that
    -- speaks for that label only)
    , followAcceptUnlabelled :: !Bool
    -- ^ the migration flag: accept a signed document that names no label
    , followSwitch :: !(Maybe FilePath)
    -- ^ let a document name the binary that applies it, kept in this
    -- directory ("Salmon.Actions.Follow.Switch"); 'Nothing', the default,
    -- never looks at what a document names
    }
    deriving (Eq, Ord, Generic, Show)

instance FromJSON FollowOptions
instance ToJSON FollowOptions

followSchedule :: FollowOptions -> Scheduler.Config
followSchedule o =
    Scheduler.Config
        { Scheduler.schedBase = seconds (fromMaybe defaultBase (o.followBase <|> o.followInterval))
        , Scheduler.schedFactor = max 1 o.followFactor
        , Scheduler.schedCap = seconds o.followCap
        , Scheduler.schedJitter = max 0 (min 1 o.followJitter)
        , Scheduler.schedDebounce = seconds o.followDebounce
        , Scheduler.schedMaxWait = seconds o.followMaxWait
        }
  where
    defaultBase = Scheduler.defaultConfig.schedBase `div` 1000000

-- | A flag in seconds, as the microseconds the schedule and the backends take.
seconds :: Int -> Int
seconds n = max 0 n * 1000000

{- | How the commands that execute something (@run up@, @run down@, @run
serve@) report. @--json@ selects 'ReportJson': one JSON object per line on
stdout, in the encoding "Salmon.Reporter.Tagged" defines, in place of the
binary's own text reporters — so @run up --json | jq@ works, and a client
of the server @specs\/generic-server.md@ sketches reads the same objects.
Absent, 'ReportText' hands every report to the reporters the binary
passed in, untouched. @run serve --json-log FILE@ selects
'ReportTextJsonLog': the text reports on the terminal exactly as
'ReportText' prints them, and the very objects @--json@ would print
appended to FILE, one per line, flushed per report (so @tail -f FILE | jq@
follows a loop whose operator reads text). It excludes @--json@; @run
up@\/@run down@ do not take it.
-}
data ReportFormat
    = ReportText
    | ReportJson
    | ReportTextJsonLog !FilePath
    deriving (Eq, Ord, Generic, Show)

instance FromJSON ReportFormat
instance ToJSON ReportFormat

data QueryCommand
    = -- | @query show@: annotate the directive's tree with [selected]/[excluded].
      -- The 'Bool's are dedupe (print each 'Salmon.Op.Ref.Ref' only once, at
      -- its first-encountered path; on by default, @--no-dedupe@ turns it
      -- off) and descriptions (@--descriptions@: print each node's help text
      -- on an indented line below its path).
      QueryShow !QuerySelection !Bool !Bool
    | -- | @query plan@: emit a 'Query.Plan' (JSON) for @run up --plan@.
      QueryPlan !QuerySelection !Bool
    | -- | @query plan --only@: a 'Query.Plan' that names what alone to run.
      -- First the @--only@ patterns; @--select@ is refused beside them.
      QueryPlanOnly ![Text] !QuerySelection !Bool
    | -- | @query extract-directive@: recover an embedded directive from a
      -- 'Query.Plan' file made with @query plan --embed-directive@.
      QueryExtractDirective !FilePath
    deriving (Eq, Ord, Generic, Show)

instance FromJSON QueryCommand
instance ToJSON QueryCommand

data QuerySelection = QuerySelection
    { querySelect :: [Text]
    , queryExclude :: [Text]
    }
    deriving (Eq, Ord, Generic, Show)

instance FromJSON QuerySelection
instance ToJSON QuerySelection

instance (ParseRecord seed) => ParseRecord (Command seed) where
    parseRecord =
        combo <**> helper
      where
        combo =
            hsubparser $
                mconcat
                    [ command "config" (info (Config <$> parseRecord) cfg)
                    , command "query" (info (Query <$> queryCommandParser) qry)
                    , command "run" (info (Run <$> runCommandParser) run)
                    , commandGroup "Salmon Commands."
                    ]
        cfg = progDesc "Prints a config."
        qry = progDesc "Inspects a directive on stdin, or plans a run of part of it."
        run = progDesc "Runs a config."

runCommandParser :: Parser RunCommand
runCommandParser =
    hsubparser $
        mconcat
            [ command "up" (info upP (progDesc "Runs (up) the directive on stdin."))
            , command "down" (info downP (progDesc "Tears down (down) the directive on stdin."))
            , command "tree" (info (pure RunTree) (progDesc "Prints a human-readable dependency tree."))
            , command "dag" (info (pure RunDAG) (progDesc "Prints Graphviz dot output."))
            , command "questions" (info (RunQuestions <$> switch (long "json" <> Options.Applicative.help "As a JSON array.")) (progDesc "Lists what the directive on stdin asks a person, and where each question stands."))
            , command "answer" (info (RunAnswer <$> answerP) (progDesc "Answers one question of the directive on stdin."))
            , command "serve" (info serveP (progDesc "Reads a stream of seed declarations on stdin and converges."))
            , command "serve-check" (info (RunServeCheck <$> strOption (long "nonce" <> Options.Applicative.metavar "WORD" <> Options.Applicative.help "Given back in the answer.") <*> serveP) (progDesc "Says whether this binary could take the place of a `run serve` with these flags (--follow-switch runs it; changes nothing)."))
            ]
  where
    serveP =
        RunServe
            <$> optional
                ( Options.Applicative.option
                    Options.Applicative.auto
                    ( long "max-concurrency"
                        <> Options.Applicative.metavar "N"
                        <> Options.Applicative.help "Cap how many nodes converge (check/up/down) at once per pass. Omitted = unbounded."
                    )
                )
            <*> startupOptionsP
            <*> switch
                ( long "no-autoconverge"
                    <> Options.Applicative.help
                        "Start with `autoconverge off`: declarations are recorded but not converged until an explicit `converge`."
                )
            <*> (jsonLogP <|> reportFormatP)
            <*> optional
                ( strOption
                    ( long "follow"
                        <> Options.Applicative.metavar "REGISTRY"
                        <> Options.Applicative.help "Pull mode: fetch declarations (one document per --label) from a registry: a directory (DIR/<label>.json), git+URL[#BRANCH[:SUBDIR]] (SUBDIR/<label>.json in the checkout), an http(s):// URL (<base>/<label>.json, or {label} placed in it), dns:ZONE (a TXT index at <label>.ZONE naming an https URL and a sha256), or s3://BUCKET/PREFIX / gs://BUCKET/PREFIX (public or presigned object URLs; no SDK, no credentials)."
                    )
                )
            <*> many
                ( strOption
                    ( long "label"
                        <> Options.Applicative.metavar "LABEL"
                        <> Options.Applicative.help "A label to follow in the --follow registry; repeatable, the desired set is the union."
                    )
                )
            <*> followOptionsP
            <*> optional
                ( strOption
                    ( long "listen"
                        <> Options.Applicative.metavar "PATH"
                        <> Options.Applicative.help
                            "Also accept the line protocol on a unix socket at PATH (created owner-only); each client is answered on its own connection, as JSON lines. Stdin keeps working alongside."
                    )
                )
            <*> optional
                ( strOption
                    ( long "http"
                        <> Options.Applicative.metavar "PATH"
                        <> Options.Applicative.help
                            "Also serve HTTP on a unix socket at PATH (created owner-only): GET /dag, /status, /history, /help/seed and POST /command[?async]. Stdin keeps working alongside."
                    )
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "events-ring"
                    <> Options.Applicative.metavar "N"
                    <> Options.Applicative.value (Events.configRing Events.defaultConfig)
                    <> Options.Applicative.showDefault
                    <> Options.Applicative.help "How many events --http's /events keeps for a client to resume from with ?since=; a client further behind is sent a gap event."
                )
            <*> sinkOptionsP
            <*> tcpOptionsP
            <*> switch
                ( long "http-read-only"
                    <> Options.Applicative.help
                        "Spectate-only HTTP: --http and --http-tcp serve the page, the reads and /events, and answer every POST /command with 403, so no HTTP request changes the declarations, the wanted nodes or supervision, or ends the loop. Stdin and --listen are unaffected."
                )
            <*> maintenanceWindowsP "Nodes marked disruptive are brought up only inside these windows (repeatable): outside them a pass skips them without counting them converged, `status` shows until when they are held, and a tended node waits for the next opening (a `force` still goes through). Teardowns are not held. DAY is Mon..Sun; a start later than the end crosses midnight; the zone is a fixed offset, UTC by default."
            <*> overrideWindowP
            <*> switch
                ( long "once"
                    <> Options.Applicative.help
                        "End after the first convergence pass (a declaration's, an explicit `converge`'s or a fetched document's) and exit with its verdict: 0 when it converged (nothing failed, nothing left), 1 when a node failed, was blocked or remains, or when the session ended before any pass ran. Input queued behind the command that ran the pass is not read. Starts with supervision off."
                )
            <*> optional
                ( Options.Applicative.option
                    Options.Applicative.auto
                    ( long "linger"
                        <> Options.Applicative.metavar "SECONDS"
                        <> Options.Applicative.help
                            "With --once: after the pass, keep --listen, --http and --http-tcp up this long (reads answer from the final state, commands are refused) before exiting, so a client such as salmon-tui can show the end state."
                    )
                )
            <*> acmeOptionsP
    startupOptionsP =
        StartupOptions
            <$> ( not
                    <$> switch
                        ( long "no-supervise"
                            <> Options.Applicative.help
                                "Start with `supervise off`: nodes are left alone between passes until a `supervise on`."
                        )
                )
            <*> many
                ( strOption
                    ( long "up-directive"
                        <> Options.Applicative.metavar "FILE"
                        <> Options.Applicative.help
                            "Declare the directive JSON in FILE before reading any input, as a first `up-directive FILE` would (repeatable, in order; converged at once unless --no-autoconverge). The file must exist at start-up. With --once the first directive's pass is the one pass: later directives and stdin are not read."
                    )
                )
            <*> optional
                ( strOption
                    ( long "journal"
                        <> Options.Applicative.metavar "FILE"
                        <> Options.Applicative.help
                            "Remember what is declared, in FILE (made if missing, private to you, one process at a time), and start from it: declarations are up again after a restart, and one whose teardown was cut short is taken down. With --follow, what a label's document no longer has when serve comes back is retired. A FILE that cannot be read stops the start. Not remembered: supervise, autoconverge, pause, resume. Not with --follow-switch."
                    )
                )
    tcpOptionsP =
        TcpOptions
            <$> optional
                ( strOption
                    ( long "http-tcp"
                        <> Options.Applicative.metavar "HOST:PORT"
                        <> Options.Applicative.help
                            "Also serve the same HTTP over TCP at HOST:PORT, with TLS and a bearer token on every request. Requires --tls-cert, --tls-key and --token-file; there is no plaintext option. Spell the host ([::1]:8443 for IPv6)."
                    )
                )
            <*> optional
                ( strOption
                    ( long "tls-cert"
                        <> Options.Applicative.metavar "FILE"
                        <> Options.Applicative.help "The PEM certificate (with its chain, if any) --http-tcp serves."
                    )
                )
            <*> optional
                ( strOption
                    ( long "tls-key"
                        <> Options.Applicative.metavar "FILE"
                        <> Options.Applicative.help "The PEM private key for --tls-cert."
                    )
                )
            <*> optional
                ( strOption
                    ( long "token-file"
                        <> Options.Applicative.metavar "FILE"
                        <> Options.Applicative.help "A file holding the bearer token every --http-tcp request must present (surrounding whitespace ignored). Refused if readable by others."
                    )
                )
            <*> optional
                ( Options.Applicative.option
                    Options.Applicative.auto
                    ( long "session-lifetime"
                        <> Options.Applicative.metavar "SECONDS"
                        <> Options.Applicative.help "How long a browser's sign-in at /auth on --http-tcp lasts, however busy; an event stream it holds is cut at the end (default 43200, 12h; 0 for no limit)."
                    )
                )
            <*> optional
                ( Options.Applicative.option
                    Options.Applicative.auto
                    ( long "session-idle"
                        <> Options.Applicative.metavar "SECONDS"
                        <> Options.Applicative.help "How long a browser's sign-in on --http-tcp lasts with nothing using it; an open event stream counts as use (default 3600, 1h; 0 for no limit)."
                    )
                )
    acmeOptionsP =
        AcmeOptions
            <$> many
                ( strOption
                    ( long "acme-domain"
                        <> Options.Applicative.metavar "NAME"
                        <> Options.Applicative.help
                            "Get and renew a certificate for NAME from an ACME authority, in place of --tls-cert and --tls-key (repeatable, one certificate each; the first is also shown to clients that ask for another name). Needs --http-tcp, --token-file, --acme-directory, --acme-state-dir, and --acme-http for http-01. Only in a binary built with a certificate provider."
                    )
                )
            <*> many
                ( strOption
                    ( long "acme-contact"
                        <> Options.Applicative.metavar "EMAIL"
                        <> Options.Applicative.help "An address the ACME authority may write to about the account (repeatable)."
                    )
                )
            <*> optional
                ( strOption
                    ( long "acme-directory"
                        <> Options.Applicative.metavar "URL"
                        <> Options.Applicative.help "The ACME authority: letsencrypt, letsencrypt-staging, or the https:// URL of its directory. No default. Ordering accepts its terms of service."
                    )
                )
            <*> optional
                ( strOption
                    ( long "acme-state-dir"
                        <> Options.Applicative.metavar "DIR"
                        <> Options.Applicative.help "Where the account key, the certificates and their keys are kept (absolute; made for this user only if it is not there)."
                    )
                )
            <*> optional
                ( strOption
                    ( long "acme-challenge"
                        <> Options.Applicative.metavar "TYPE"
                        <> Options.Applicative.help "How the names are proven: http-01 (the default; the authority asks port 80, see --acme-http) or tls-alpn-01 (it asks port 443, which must lead to --http-tcp)."
                    )
                )
            <*> optional
                ( strOption
                    ( long "acme-http"
                        <> Options.Applicative.metavar "HOST:PORT"
                        <> Options.Applicative.help "Where http-01 challenges are answered, over plain HTTP; port 80 of every name must lead there. Anything but a challenge of an order under way is a 404."
                    )
                )
    sinkOptionsP =
        SinkOptions
            <$> optional
                ( strOption
                    ( long "status-sink"
                        <> Options.Applicative.metavar "PATH|URL"
                        <> Options.Applicative.help "Write this host's status document (JSON: host, mode, applied documents per label, the `status` object, the last converge and follow reports) to PATH, atomically, or POST it to an http(s):// URL, after every convergence pass and follow injection and on a timer; `salmon-fleet status DIR` folds a directory of the files."
                    )
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "status-sink-interval"
                    <> Options.Applicative.metavar "SECONDS"
                    <> Options.Applicative.value (StatusSink.defaultInterval `div` 1000000)
                    <> showDefault
                    <> Options.Applicative.help "Seconds between two status sink writes when nothing triggers one."
                )
            <*> optional
                ( strOption
                    ( long "status-sink-host"
                        <> Options.Applicative.metavar "NAME"
                        <> Options.Applicative.help "What the status document's `host` field says (default: this machine's node name, `uname -n`); give one when two loops on one machine write documents, or the node name means nothing to whoever folds them."
                    )
                )
    followOptionsP =
        FollowOptions
            <$> optional
                ( Options.Applicative.option
                    Options.Applicative.auto
                    ( long "follow-base"
                        <> Options.Applicative.metavar "SECONDS"
                        <> Options.Applicative.help ("Seconds between two rounds of fetching the followed labels while rounds succeed (default " <> show (defaultSecs (.schedBase)) <> ").")
                    )
                )
            <*> optional
                ( Options.Applicative.option
                    Options.Applicative.auto
                    ( long "follow-interval"
                        <> Options.Applicative.metavar "SECONDS"
                        <> Options.Applicative.help "Same as --follow-base (the older name)."
                    )
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "follow-factor"
                    <> Options.Applicative.metavar "FACTOR"
                    <> Options.Applicative.value Scheduler.defaultConfig.schedFactor
                    <> showDefault
                    <> Options.Applicative.help "How much slower each consecutive failed round makes the next one."
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "follow-cap"
                    <> Options.Applicative.metavar "SECONDS"
                    <> Options.Applicative.value (defaultSecs (.schedCap))
                    <> showDefault
                    <> Options.Applicative.help "The longest a failing registry is left alone between rounds."
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "follow-jitter"
                    <> Options.Applicative.metavar "FRACTION"
                    <> Options.Applicative.value Scheduler.defaultConfig.schedJitter
                    <> showDefault
                    <> Options.Applicative.help "Every delay is scaled by a uniform draw from [1-j, 1+j], so a fleet does not poll in step."
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "follow-debounce"
                    <> Options.Applicative.metavar "SECONDS"
                    <> Options.Applicative.value (defaultSecs (.schedDebounce))
                    <> showDefault
                    <> Options.Applicative.help "How long the registry must be quiet after a change before the change is applied; 0 applies at once."
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "follow-max-wait"
                    <> Options.Applicative.metavar "SECONDS"
                    <> Options.Applicative.value (defaultSecs (.schedMaxWait))
                    <> showDefault
                    <> Options.Applicative.help "The longest a change waits to be applied while the registry keeps changing."
                )
            <*> optional
                ( strOption
                    ( long "follow-cache"
                        <> Options.Applicative.metavar "DIR"
                        <> Options.Applicative.help "Keep each label's last applied document in DIR, and replay it at startup when the registry cannot be reached (status then says `mode: replay`). Without it a restart against an unreachable registry declares nothing."
                    )
                )
            <*> switch
                ( long "follow-refuse-older"
                    <> Options.Applicative.help "Refuse a fetched document whose `published` timestamp is older than the one already applied for its label (reported as stale, not injected). Documents without `published` are never refused."
                )
            <*> Options.Applicative.option
                Options.Applicative.auto
                ( long "follow-timeout"
                    <> Options.Applicative.metavar "SECONDS"
                    <> Options.Applicative.value (Registry.Http.defaultOptions.optTimeout `div` 1000000)
                    <> showDefault
                    <> Options.Applicative.help "The longest one HTTP fetch may take, for the http(s)://, dns: and bucket registries; longer is a failed round."
                )
            <*> optional
                ( strOption
                    ( long "follow-workdir"
                        <> Options.Applicative.metavar "DIR"
                        <> Options.Applicative.help "Where a git+ registry is checked out (cloned once, then fetched and reset every round). Default: `checkout` under --follow-cache, else a directory under the system temporary directory named by the repository."
                    )
                )
            <*> optional
                ( strOption
                    ( long "follow-bucket-endpoint"
                        <> Options.Applicative.metavar "URL"
                        <> Options.Applicative.help "For an s3:// registry, an S3-compatible endpoint (MinIO, Ceph RGW...) to address the bucket under, path-style: URL/BUCKET/PREFIX/<label>.json. Without it, https://BUCKET.s3.amazonaws.com."
                    )
                )
            <*> many
                ( strOption
                    ( long "follow-key"
                        <> Options.Applicative.metavar "[LABEL=]FILE"
                        <> Options.Applicative.help "A public key (JWK, as `salmon-fleet keygen` writes FILE.pub) every fetched or replayed document must carry a signature by; repeatable, any one suffices. LABEL=FILE makes the key speak for that label only (repeat the flag for more labels); a bare FILE speaks for any label. A signed document must also name the label it was fetched for (`salmon-fleet sign --label`). Without --follow-key documents are not required to be signed (the default). With it, an unsigned document is refused and never applied."
                    )
                )
            <*> switch
                ( long "follow-accept-unlabelled"
                    <> Options.Applicative.help "The migration flag: accept a signed document that names no label (signed before documents named theirs). Off by default; it lets a validly signed document be served at another label's address, so turn it off once documents are re-signed with --label."
                )
            <*> optional
                ( strOption
                    ( long "follow-switch"
                        <> Options.Applicative.metavar "DIR"
                        <> Options.Applicative.help "Let a signed document name the binary that applies it (its `binary` member): it is fetched into DIR, checked against the digest in the document, run once to check itself, and then takes this process's place, no service restarted; otherwise this one stays and `status` says why. Needs --follow-key and --follow-cache. DIR is absolute and nobody else's to write. SIGHUP then means `fetch`. Without this flag a `binary` member is ignored."
                    )
                )
    defaultSecs :: (Scheduler.Config -> Int) -> Int
    defaultSecs f = f Scheduler.defaultConfig `div` 1000000
    planP helpText =
        optional
            ( strOption
                ( long "plan"
                    <> Options.Applicative.metavar "FILE"
                    <> Options.Applicative.help helpText
                )
            )
    forceStalePlanP =
        switch
            ( long "force-stale-plan"
                <> Options.Applicative.help "Proceed even if the plan's directive digest doesn't match stdin."
            )
    downP =
        RunDown
            <$> planP "A `query plan`-emitted Plan: leave its excluded nodes standing, or take down only the nodes it names (`query plan --only`). A selected node that one left standing stands on stays too, and the exit code is then 1."
            <*> forceStalePlanP
            <*> reportFormatP
    upP =
        RunUp
            <$> planP "A `query plan`-emitted Plan: skip its excluded nodes, or run only the nodes it names (`query plan --only`)."
            <*> forceStalePlanP
            <*> reportFormatP
            <*> maintenanceWindowsP "Nodes marked disruptive run only inside these windows (repeatable); outside them they are skipped and reported on stderr. DAY is Mon..Sun; a start later than the end crosses midnight; the zone is a fixed offset, UTC by default."
            <*> overrideWindowP
            <*> optional
                ( option
                    (eitherReader passPhaseOnly)
                    ( long "phase"
                        <> Options.Applicative.metavar "build"
                        <> Options.Applicative.help "Run only the build phase: the nodes marked build (inBuildPhase) and what they depend on; every other node is skipped. Refuses, running nothing, when no node is marked build or when a build node depends on a node marked deploy. Omitted = everything."
                    )
                )
            <*> optional
                ( flag' Ask.AskTerminal (long "ask" <> Options.Applicative.help "Put the questions the graph asks to you, in this terminal, and carry on with what they held up. Refused without a terminal. Without --ask, open questions are listed at the end and the exit code is 75 when they are all that is left.")
                    <|> option
                        (eitherReader askWith)
                        (long "ask" <> Options.Applicative.metavar "markdown-eye" <> Options.Applicative.help "Ask in markdown-eye windows instead (written --ask=markdown-eye).")
                )
    askWith t = case t of
        "terminal" -> Right Ask.AskTerminal
        "markdown-eye" -> Right Ask.AskMarkdownEye
        _ -> Left "--ask takes nothing, or =markdown-eye"
    answerP =
        Ask.AnswerArgs
            <$> strArgument (Options.Applicative.metavar "NAME" <> Options.Applicative.help "The question, as `run questions` names it.")
            <*> many (strOption (long "value" <> Options.Applicative.metavar "FIELD=VALUE" <> Options.Applicative.help "A public value; repeatable. Refused for a secret field."))
            <*> many (strOption (long "confirm" <> Options.Applicative.metavar "FIELD" <> Options.Applicative.help "Tick a box; repeatable."))
            <*> many (strOption (long "secret" <> Options.Applicative.metavar "FIELD" <> Options.Applicative.help "Ask for a secret in this terminal, masked; repeatable."))
            <*> many (strOption (long "secret-from" <> Options.Applicative.metavar "FIELD=FILE" <> Options.Applicative.help "Read a secret from a file or a descriptor (/dev/fd/3); one line end at its end is dropped. Repeatable."))
            <*> many (strOption (long "keep" <> Options.Applicative.metavar "FIELD" <> Options.Applicative.help "Keep the secret already in the field's file; repeatable."))
            <*> switch (long "replace" <> Options.Applicative.help "Replace an answer that stands.")
    -- only the build phase runs alone: a deploy phase without its builds is
    -- what the barrier exists to prevent.
    passPhaseOnly t = case PassPhase.parsePassPhase (Text.pack t) of
        Right BuildPhase -> Right BuildPhase
        Right DeployPhase -> Left "only --phase build is supported: the deploy phase does not run without its builds"
        Left err -> Left (Text.unpack err)
    maintenanceWindowsP helpText =
        many
            ( option
                (eitherReader (\t -> either (Left . Text.unpack) (const (Right (Text.pack t))) (Window.parseWindow (Text.pack t))))
                ( long "maintenance-window"
                    <> Options.Applicative.metavar "[DAY:]HH:MM-HH:MM[@UTC|@+HH:MM]"
                    <> Options.Applicative.help helpText
                )
            )
    overrideWindowP =
        switch
            ( long "override-window"
                <> Options.Applicative.help "Run disruptive nodes whatever the maintenance windows say."
            )
    jsonLogP =
        ReportTextJsonLog
            <$> strOption
                ( long "json-log"
                    <> Options.Applicative.metavar "FILE"
                    <> Options.Applicative.help "Keep the text report on the terminal and also append every report, as the one-JSON-object-per-line --json prints, to FILE (created if missing, flushed per report). Not with --json."
                )
    reportFormatP =
        Options.Applicative.flag
            ReportText
            ReportJson
            ( long "json"
                <> Options.Applicative.help "Report as one JSON object per line on stdout (see Salmon.Reporter.Tagged) instead of text."
            )

queryCommandParser :: Parser QueryCommand
queryCommandParser =
    hsubparser $
        mconcat
            [ command "show" (info showP (progDesc "Prints the directive's tree, annotating [selected]/[excluded] nodes."))
            , command "plan" (info planP (progDesc "Emits a Plan (JSON) for `run up --plan` and `run down --plan`: everything but the --exclude matches, or only the --only ones."))
            , command "extract-directive" (info extractP (progDesc "Prints a plan file's embedded directive (see `query plan --embed-directive`)."))
            ]
  where
    selectionP =
        QuerySelection
            <$> many (Text.pack <$> strOption (long "select" <> Options.Applicative.metavar "PATTERN" <> Options.Applicative.help "May repeat; union. Omitted entirely = everything."))
            <*> many (Text.pack <$> strOption (long "exclude" <> Options.Applicative.metavar "PATTERN" <> Options.Applicative.help "May repeat; union, then subtracted from the selection."))
    showP =
        QueryShow
            <$> selectionP
            <*> (not <$> switch
                    ( long "no-dedupe"
                        <> Options.Applicative.help "Print every path a node is reachable from, instead of only its first-encountered one (dedupe is on by default)."
                    ))
            <*> switch
                ( long "descriptions"
                    <> Options.Applicative.help "Print each node's help text on an indented line (\"  # ...\") below its path."
                )
    planP =
        (\only -> if null only then QueryPlan else QueryPlanOnly only)
            <$> many (Text.pack <$> strOption (long "only" <> Options.Applicative.metavar "PATTERN" <> Options.Applicative.help "Plan to run the matching nodes and no other, not even what they stand on (/a/b/** is b and what it stands on). May repeat; union, minus --exclude. A pattern that matches nothing is an error."))
            <*> selectionP
            <*> switch
                ( long "embed-directive"
                    <> Options.Applicative.help "Embed the directive itself in the plan, so `query extract-directive` can recover it later without the original directive on hand."
                )
    extractP =
        QueryExtractDirective
            <$> Options.Applicative.strArgument (Options.Applicative.metavar "PLAN-FILE")

instance (FromJSON seed) => FromJSON (Command seed)
instance (ToJSON seed) => ToJSON (Command seed)

instance FromJSON BaseCommand
instance ToJSON BaseCommand

{- | Read the command line with this parser, after 'Console.setupConsole':
what every binary's @main@ reads its 'Command' with, in place of
'Options.Applicative.execParser'.

Setting the console up here, and not in 'execCommandOrSeed', is the point:
GHC decodes @argv@ with the file-system encoding of the moment it is read,
so under @LANG=C@ a seed argument such as @--dir \/srv\/r\233@ read before
'Console.setupConsole' is two undecodable bytes, and two U+FFFD once it is
'Text' in the directive. Here it reads as UTF-8 whatever the locale, and
stdout, stderr, stdin and file names are UTF-8 from the first line printed
(see "Salmon.Builtin.Console"). This is the only call in a binary built this
way; the role supervisor ('Salmon.Builtin.RoleSupervisor.roleMainWith') makes
its own, for the same reason.
-}
parseCommandLine :: ParserInfo a -> IO a
parseCommandLine pinfo = do
    Console.setupConsole
    execParser pinfo

{- | Function to combine a configuration system (based on a seed).
todo: consider adding some non-det when the graph depends not just on a seed but also on reading a variable in the directive
- either at the configure step: then the seed must contain enough to build the ops
- either in the expand phase from the directive

The console's encodings are set before the command line is read, by
'parseCommandLine', not here: by the time a 'Command' reaches this function
@argv@ has already been decoded.
-}
execCommandOrSeed ::
    forall directive seed.
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    Reporter (UpDown.Report Extension) ->
    Configure IO seed directive ->
    Track' directive ->
    Command seed ->
    IO ()
execCommandOrSeed = execCommandOrSeedWith Serve.reportText

{- | 'execCommandOrSeed' with a say in how @run serve@ reports its own
loop-level events (as opposed to the per-node events, which go to the same
reporter every other command uses).
-}
execCommandOrSeedWith ::
    forall directive seed.
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    Configure IO seed directive ->
    Track' directive ->
    Command seed ->
    IO ()
execCommandOrSeedWith serveR r = execCommandOrSeedWithRewrites serveR r []

{- | 'execCommandOrSeedWith' with "Salmon.Op.Rewrite" phases registered.

This is how an application asks for something like
'Salmon.Builtin.Nodes.Debian.Package.batchPackages' — a collection of many
small nodes into one bulk invocation — instead of applying an @Op -> Op@ pass
by hand inside its own 'Track''. The difference is not stylistic: a phase runs
after the fold, so it sees every declaration and which way each node is
wanted, neither of which a @directive -> Op@ can see. See "Salmon.Op.Rewrite".

The phases apply to @run up@, @run down@, @run serve@ — the commands that
execute something — and, as of (R4), @run tree@\/@run dag@: both now print
the /computed/ 'Salmon.Op.Dag.Dag' through 'Salmon.Actions.Help.printDagTree'
\/'Salmon.Actions.Dot.printDagCograph' rather than the declared @Cofree
Graph@, so a batched node shows up once, the way it will actually run.
@query@ is the one holdout still printing the /declared/ graph: it resolves
@--select@\/@--exclude@ as path globs (see 'Salmon.Actions.Query.resolveSelectors'),
and a rewritten 'Salmon.Op.Dag.Dag' has refs and edges but no paths for a
pattern to match against — fixing that needs either a path-free renderer with
its own selection language, or resolving a pattern against the declared graph
and translating the result through 'Salmon.Op.Rewrite.membersOf', neither of
which is worth doing speculatively.
-}
execCommandOrSeedWithRewrites ::
    forall directive seed.
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    [Rewrite Extension] ->
    Configure IO seed directive ->
    Track' directive ->
    Command seed ->
    IO ()
execCommandOrSeedWithRewrites = execCommandOrSeedHooked defaultServeHooks

{- | What a caller other than a command line may change about @run serve@:
the role supervisor ("Salmon.Builtin.RoleSupervisor") runs the very same
loop, listeners and fetcher, but is exec'd by PID 1 with the console on
standard input and must neither read it nor stop on @quit@.
'defaultServeHooks' is every version of @run serve@ before the hooks.
-}
data ServeHooks = ServeHooks
    { hookFirstLines :: ![Serve.Line]
    -- ^ pushed into the inbox after the start-up lines ('startupLines') and
    -- before any other producer's, a 'Serve.Batch' included
    , hookEnding :: !(Maybe Serve.Ending)
    -- ^ in place of what @--once@ says ('Nothing': as it says)
    , hookReadStdin :: !Bool
    -- ^ whether standard input is a producer at all
    , hookProducers :: ![Serve.Producer]
    -- ^ more producers, beside the sockets' (the role supervisor's
    -- stand-down on @SIGTERM@); behind the start-up lines like the others
    , hookDocument :: !(Maybe (Follow.Document -> [Text]))
    -- ^ what is wrong with a document of the @--follow@ registry, for a
    -- binary that can tell before anything of it is declared: a document
    -- with any reason is refused whole, and the one before stays in force
    -- ('Follow.checkingDocuments'). 'Nothing' asks nothing.
    , hookStartOver :: !(Maybe (IO ()))
    -- ^ how a process with @--follow-switch@ makes room for another binary,
    -- when it cannot exec it in place: end at once, for whoever started it
    -- to start it again ('Switch.setupStartOver')
    , hookCheckArgs :: !(Maybe (String -> [String]))
    -- ^ the arguments that make a binary of this kind check itself, given
    -- the nonce; 'Nothing': @run serve-check@ and this process's own
    , hookHangupFetches :: !Bool
    -- ^ whether @SIGHUP@ is @fetch@ whenever something is followed; with
    -- @--follow-switch@ it always is
    , hookCertificates :: !(Maybe Certificate.Provider)
    -- ^ who orders the certificates of the @--acme-*@ options; 'Nothing'
    -- refuses them
    , hookVerifier :: !(Follow.Verifier -> Follow.Verifier)
    -- ^ more to ask of a document of the @--follow@ registry once
    -- @--follow-key@ is satisfied, fetched and replayed alike
    , hookMachine :: !(Maybe StatusSink.MachineStatus)
    -- ^ what the @--status-sink@ says of this machine beside the rest
    }

defaultServeHooks :: ServeHooks
defaultServeHooks = ServeHooks [] Nothing True [] Nothing Nothing Nothing False Nothing id Nothing

{- | Where @--follow-switch@ keeps binaries, if these are the flags of a @run
serve@ that has it; a reason when it is given with flags it cannot go with.
Nothing unsigned may choose a program, and without a cache a rolled back
binary would have nothing to go on from.
-}
switchDirectory :: RunCommand -> Either Text (Maybe FilePath)
switchDirectory = \case
    RunServe _ _ _ _ followDir _ o _ _ _ _ _ _ _ _ once _ _
        | Just dir <- o.followSwitch -> do
            needs (isJust followDir) "a --follow REGISTRY whose documents may name a binary"
            needs (not (null o.followKeys)) "at least one --follow-key: an unsigned document must not choose what program runs"
            needs (isJust o.followCacheDir) "a --follow-cache DIR, for the binary before to have its documents if the new one has to be given up"
            needs (not o.followAcceptUnlabelled) "every document to name its label: not with --follow-accept-unlabelled"
            needs (not once) "a loop that goes on: not with --once"
            needs (isAbsolute dir) "an absolute DIR"
            pure (Just dir)
    _ -> pure Nothing
  where
    needs ok what = if ok then Right () else Left ("--follow-switch needs " <> what)

{- | 'switchDirectory' and 'Switch.launch': what a process with
@--follow-switch@ does before it opens anything. Does not come back if
another binary was chosen; exits when it cannot be told.
-}
launchChosen :: RunCommand -> IO (Maybe (FilePath, Switch.Launched))
launchChosen cmd = case switchDirectory cmd of
    Left why -> hPutStrLn stderr (Text.unpack why) >> exitFailure
    Right Nothing -> pure Nothing
    Right (Just dir) -> do
        launched <- try (Switch.launch (Text.hPutStrLn stderr . ("follow: " <>)) dir)
        case launched of
            Left e -> hPutStrLn stderr ("--follow-switch: " <> Text.unpack (Switch.because e)) >> exitFailure
            Right l -> pure (Just (dir, l))

-- | The public keys of @--follow-key@, or no return: one that cannot be
-- loaded must not start a loop that would then refuse everything, or accept
-- everything.
loadFollowKeys :: FollowOptions -> IO [Signature.TrustedKey]
loadFollowKeys o = forM o.followKeys $ \spec -> do
    (scope, path) <- case Signature.parseKeySpec (Text.pack spec) of
        Left err -> hPutStrLn stderr ("--follow-key " <> spec <> ": " <> Text.unpack err) >> exitFailure
        Right parsed -> pure parsed
    loaded <- Signature.readPublicKeyFile path
    case loaded of
        Left err -> hPutStrLn stderr ("--follow-key " <> path <> ": " <> Text.unpack err) >> exitFailure
        Right k -> pure (maybe (Signature.trustsAnyLabel k) (\l -> Signature.trustsOnly l k) scope)

{- | What of a document this binary's own command line and directive cannot
read: asked under @--follow-switch@, where a document may well be another
binary's.
-}
unreadableSeeds :: forall seed directive. (ParseRecord seed, FromJSON directive) => Proxy seed -> Proxy directive -> Follow.Document -> [Text]
unreadableSeeds _ _ doc =
    ["seeds[" <> Text.pack (show n) <> "] is not for this binary: " <> why | (n, e) <- zip [0 :: Int ..] doc.docSeeds, Left why <- [entry e]]
  where
    entry (Follow.SeedWords ws) = either (Left . firstLine) (const (Right ())) (parseSeedArgs ws :: Either Text seed)
    entry (Follow.SeedDirective v) = either (Left . Text.pack) (const (Right ())) (parseEither parseJSON v :: Either String directive)
    firstLine = Text.takeWhile (/= '\n')

-- | 'execCommandOrSeedWithRewrites' with 'ServeHooks' for @run serve@; the
-- other commands ignore them.
execCommandOrSeedHooked ::
    forall directive seed.
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    ServeHooks ->
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    [Rewrite Extension] ->
    Configure IO seed directive ->
    Track' directive ->
    Command seed ->
    IO ()
execCommandOrSeedHooked hooks serveR r rewrites0 genBase traceBase cmd = do
    case cmd of
        (Run (RunUp Nothing _ fmt wins override phase asking)) -> withAsk asking $ \ask -> do
            (upR, sayContained) <- countingContained (updownFor fmt)
            result <- listening fmt $ withGraph (runUp ask upR (windowsFor wins override) phase Nothing)
            sayContained
            exitWithVerdict result
        (Run (RunUp (Just planPath) forceStale fmt wins override phase asking)) -> withAsk asking $ \ask -> do
            (upR, sayContained) <- countingContained (updownFor fmt)
            result <- listening fmt $ withGraphAndBytes $ \dirBytes op -> do
                plan <- planFor stdout planPath forceStale dirBytes
                runUp ask upR (windowsFor wins override) phase (Just plan) op
            sayContained
            exitWithVerdict result
        (Run (RunQuestions asJson)) ->
            withGraph $ \op -> do
                qs <- questionsOf op
                if asJson
                    then mapM Question.questionView qs >>= LBysteString.putStr . (<> "\n") . encode
                    else forM_ qs $ \q -> do
                        state <- Question.questionState q
                        traverse_ (Text.putStrLn) (Ask.renderOpen q state)
        (Run (RunAnswer args)) -> do
            result <- withGraph (\op -> questionsOf op >>= Ask.answerWith args)
            case result of
                Right q -> hPutStrLn stderr ("run answer: stored in " <> Question.answerPath q)
                Left why -> do
                    traverse_ (Text.hPutStrLn stderr . ("run answer: " <>)) why
                    exitFailure
        (Run (RunDown Nothing True _)) -> do
            -- not ignored, as for @run up@: whoever forgot --plan would have
            -- everything taken down
            hPutStrLn stderr "refusing to run: --force-stale-plan without --plan"
            exitFailure
        (Run (RunDown Nothing False fmt)) -> do
            result <- listening fmt $ withGraph (runDown (updownFor fmt))
            when (not result) exitFailure
        (Run (RunDown (Just planPath) forceStale fmt)) -> do
            result <- listening fmt $ withGraphAndBytes $ \dirBytes op -> do
                plan <- planFor stderr planPath forceStale dirBytes
                runDownPlan (updownFor fmt) plan op
            when (not result) exitFailure
        (Run RunTree) -> do
            -- (R4): the computed 'Dag' is what @run up@ would actually walk
            -- once any "Salmon.Op.Rewrite" phases are registered; with none
            -- registered `computed` is the declared graph, still collapsed
            -- to one line per 'Ref' rather than one per path.
            withGraph (\op -> computedTreeDag op >>= Help.printDagTree)
        (Run RunDAG) -> do
            withGraph (\op -> computedTreeDag (injectRemoteSubgraphs 0 op) >>= Dot.printDagCograph)
        (Run (RunServeCheck nonce serving)) -> case (serving, switchDirectory serving) of
            (_, Left why) -> hPutStrLn stderr (Text.unpack why) >> exitFailure
            (RunServe _ _ _ _ (Just addr) labels followOptions _ _ _ _ _ _ _ _ _ _ acme, Right (Just dir)) -> do
                when (acme /= Certificate.noAcme && not (isJust hooks.hookCertificates)) $
                    Text.hPutStrLn stderr acmeUnavailable >> exitFailure
                lbls <- either (\why -> hPutStrLn stderr (Text.unpack why) >> exitFailure) pure (traverse Follow.mkLabel labels)
                _ <- either (\why -> hPutStrLn stderr (Text.unpack why) >> exitFailure) pure (Registry.parseAddress (Text.pack addr))
                keys <- loadFollowKeys followOptions
                answer <- Switch.answerCheck dir nonce lbls (Signature.signedVerifier Signature.RefuseUnlabelled keys) cannotApply
                case answer of
                    Right a -> LBysteString.putStr (encode a <> "\n")
                    Left why -> traverse_ (Text.hPutStrLn stderr) why >> exitFailure
            _ -> hPutStrLn stderr "run serve-check: nothing to check without --follow-switch" >> exitFailure
        (Run serving@(RunServe maxConcurrency startup noAutoConverge fmt followDir labels followOptions listen http eventsRing sinkOptions tcpOptions httpReadOnly wins overrideWins once linger acmeOptions)) -> do
            reportByLine
            -- a binary that is given up has to be able to go back to its own
            -- last document, and may not know what the newer one recorded
            when (isJust startup.startupJournal && isJust followOptions.followSwitch) $ do
                hPutStrLn stderr "--journal does not go with --follow-switch: the binary before could not read what a newer one recorded, if it had to come back"
                exitFailure
            -- first of all: with --follow-switch this may become another
            -- program, which starts from here again
            chosen <- launchChosen serving
            -- a directive named on the command line is looked for before
            -- anything is bound, rather than reported as a bad seed by a
            -- loop that then waits for input nobody is going to type
            forM_ startup.startupDirectives $ \path -> do
                there <- doesFileExist path
                when (not there) $ do
                    hPutStrLn stderr ("--up-directive " <> path <> ": no such file")
                    exitFailure
            -- like --http-read-only without a listener: a flag that would do
            -- nothing is refused rather than ignored
            forM_ linger $ \secs -> do
                when (not once) $ do
                    hPutStrLn stderr "--linger needs --once: it is how long a one-pass session stays up after its pass"
                    exitFailure
                when (secs < 0) $ do
                    hPutStrLn stderr "--linger takes a number of seconds, 0 or more"
                    exitFailure
            -- the first pass's 'Serve.ConvergeStop', which is what --once
            -- exits on; later ones (there are none under --once) are ignored
            verdict <- newIORef Nothing
            -- how many of the nodes left only wait for a person
            unanswered <- newIORef (0 :: Int)
            let verdictR = ReporterM $ \rep -> case Serve.attributed rep of
                    Serve.AwaitingAnswers _ nodes -> do
                        over <- readIORef verdict
                        when (not (isJust over)) $ modifyIORef' unanswered (const nodes)
                    Serve.ConvergeStop ok remaining -> modifyIORef' verdict (<|> Just (ok, remaining))
                    _ -> pure ()
            limit <- traverse Concurrency.newConcurrencyLimit maxConcurrency
            jsonLog <- traverse openJsonLog (jsonLogPath fmt)
            let own = maybe id (\h t -> reportBoth t (Tagged.reportJSONLines h)) jsonLog (taggedFor fmt)
            -- a build without the HTTP server says so before anything is
            -- bound or read, rather than after the socket listener is up
            when (not httpServerAvailable && (isJust http || isJust tcpOptions.tcpBind)) $ do
                hPutStrLn stderr httpServerUnavailable
                exitFailure
            -- the network listener is refused before anything is bound or
            -- read: the flags as a whole, then the token file itself
            network <- case validateNetworkOptions tcpOptions acmeOptions of
                Left err -> do
                    hPutStrLn stderr (Text.unpack err)
                    exitFailure
                Right t -> pure t
            when (once && acmeOptions /= Certificate.noAcme) $ do
                hPutStrLn stderr "--acme-domain needs a loop that goes on, to renew what it orders: not with --once"
                exitFailure
            -- and so is a socket path no unix address can hold, which
            -- would otherwise surface as network's own crash from bind
            forM_ [(flag, path) | (flag, Just path) <- [("--listen", listen), ("--http", http)]] $ \(flag, path) ->
                when (length path >= Socket.unixPathMax) $ do
                    hPutStrLn stderr (flag <> " " <> path <> " is " <> show (length path) <> " characters; a unix socket path holds at most " <> show (Socket.unixPathMax - 1) <> " (pick a shorter one, e.g. under /run or /tmp)")
                    exitFailure
            let readToken tokenPath = do
                    token <- Http.readTokenFile tokenPath
                    case token of
                        Left (Http.TokenFileReadable path) -> do
                            hPutStrLn stderr ("--token-file " <> path <> " is readable by others; a token anyone on the box can read is not one (chmod 600 it)")
                            exitFailure
                        Left (Http.TokenFileEmpty path) -> do
                            hPutStrLn stderr ("--token-file " <> path <> " is empty")
                            exitFailure
                        Right tok -> pure tok
            -- who orders the certificates, if this server gets its own: set
            -- up here, ordering nothing until the listeners are up
            (certificates, tlsBinds) <- case network of
                Nothing -> pure (Nothing, [])
                Just (Left t) -> do
                    tok <- readToken t.tcpTokenPath
                    pure (Nothing, [Http.BindTls (Http.TlsBind t.tcpHost t.tcpPort t.tcpCertFile t.tcpKeyFile tok t.tcpSessionPolicy)])
                Just (Right t) -> do
                    provider <- maybe (Text.hPutStrLn stderr acmeUnavailable >> exitFailure) pure hooks.hookCertificates
                    tok <- readToken t.acmeTokenPath
                    certs <- either (\why -> Text.hPutStrLn stderr why >> exitFailure) pure =<< provider t.acmeWanted
                    pure
                        ( Just certs
                        , Http.BindLiveTls (Http.LiveTlsBind t.acmeTcpHost t.acmeTcpPort certs.certificateHooks tok t.acmeSessionPolicy)
                            : [Http.BindChallenges (Http.ChallengeBind host port certs.certificateAnswer) | Certificate.Http01 host port <- [t.acmeWanted.wantedChallenge]]
                        )
            let binds = [Http.BindUnix path | Just path <- [http]] ++ tlsBinds
            -- a flag that would restrict nothing is refused, like the TLS
            -- files without --http-tcp, rather than silently a no-op
            when (httpReadOnly && null binds) $ do
                hPutStrLn stderr "--http-read-only needs --http PATH or --http-tcp HOST:PORT to apply to; there is no HTTP listener without one"
                exitFailure
            let access = if httpReadOnly then Http.ReadOnly else Http.ReadWrite
            following <- case (followDir, traverse Follow.mkLabel labels) of
                (Nothing, _) | not (null followOptions.followKeys) -> do
                    hPutStrLn stderr "--follow-key needs a --follow REGISTRY whose documents it verifies"
                    exitFailure
                (Nothing, Right []) -> pure Nothing
                (Nothing, _) -> do
                    hPutStrLn stderr "--label needs a --follow REGISTRY to fetch from"
                    exitFailure
                (Just _, Right []) -> do
                    hPutStrLn stderr "--follow needs at least one --label to fetch"
                    exitFailure
                (Just _, Left err) -> do
                    hPutStrLn stderr (Text.unpack err)
                    exitFailure
                (Just addr, Right lbls) -> do
                    -- the backend is chosen by the shape of the address; see
                    -- "Salmon.Actions.Follow.Registry"
                    address <- case Registry.parseAddress (Text.pack addr) of
                        Left err -> hPutStrLn stderr (Text.unpack err) >> exitFailure
                        Right a -> pure a
                    keys <- loadFollowKeys followOptions
                    let legacy = if followOptions.followAcceptUnlabelled then Signature.AcceptUnlabelled else Signature.RefuseUnlabelled
                        verifier = hooks.hookVerifier (if null keys then Follow.noVerifier else Signature.signedVerifier legacy keys)
                    registry <-
                        Registry.open
                            Registry.defaultOptions
                                { Registry.optHttp = Registry.Http.Options{Registry.Http.optTimeout = seconds followOptions.followTimeout}
                                , Registry.optWorkdir = followOptions.followWorkdir
                                , Registry.optCacheDir = followOptions.followCacheDir
                                , Registry.optBucketEndpoint = followOptions.followBucketEndpoint
                                }
                            address
                    switch <- forM chosen $ \(dir, launched) -> do
                        mgr <- Registry.Http.newManager Registry.Http.Options{Registry.Http.optTimeout = seconds followOptions.followTimeout}
                        args <- getArgs
                        Switch.newSwitch
                            Switch.Setup
                                { Switch.setupDir = dir
                                , Switch.setupCache = fromMaybe dir followOptions.followCacheDir
                                , Switch.setupLabels = lbls
                                , Switch.setupLaunched = launched
                                , Switch.setupWrong = cannotApply
                                , Switch.setupManager = mgr
                                , Switch.setupCheckArgs = maybe (`checkArgs` args) (Just .) hooks.hookCheckArgs
                                , Switch.setupStartOver = hooks.hookStartOver
                                , Switch.setupSay = Text.hPutStrLn stderr . ("follow: " <>)
                                }
                    pure $
                        Just . (,) switch $
                            Follow.Follow
                                { Follow.followRegistry = registry
                                , Follow.followLabels = lbls
                                , Follow.followSchedule = followSchedule followOptions
                                , Follow.followCache = maybe followOptions.followCacheDir (Just . Switch.switchCache) switch
                                , Follow.followRefuseOlder = followOptions.followRefuseOlder
                                , -- with a switch, whether this binary can read a
                                  -- document is asked once it is known to be for it
                                  Follow.followVerify = if isJust switch then verifier else maybe id Follow.checkingDocuments hooks.hookDocument verifier
                                , Follow.followElect = Switch.elect <$> switch
                                }
            -- before any listener is up, and held until the process ends
            journaled <- forM startup.startupJournal $ \path -> do
                program <- getProgName
                opened <- Serve.openJournaled path (Text.pack program) :: IO (Either Text (Serve.Journaled directive))
                case opened of
                    Left why -> do
                        hPutStrLn stderr ("--journal " <> path <> ": " <> Text.unpack why)
                        hPutStrLn stderr "Not starting: nothing was declared, applied or taken down. Mend the file, or move it away to start with nothing declared (what it had declared then stays as it is, and nobody looks after it)."
                        exitFailure
                    Right j -> do
                        let followed = Set.fromList labels
                            orphans = Map.fromListWith (+) [(l, 1 :: Int) | (e, _) <- Serve.journaledEntries j, e.entryLive, l <- Set.toList e.entryLabels, Set.notMember l followed]
                        forM_ (Map.toList orphans) $ \(l, n) ->
                            hPutStrLn stderr ("serve: journal: " <> show n <> " declaration(s) of " <> Text.unpack l <> ", which is not followed any more, stay in force until taken down (see `history`)")
                        pure j
            known <- traverse Serve.journaledLabels journaled
            let follow = snd <$> following
                switching = fst =<< following
            -- the fetcher's first round is in the inbox before standard
            -- input is even read, so the first convergence is what the
            -- registry says, deterministically; after that both interleave
            -- at line granularity.
            gate <- newEmptyMVar
            -- and before that, the start-up lines: every producer waits
            -- for them to be in the inbox (there are none by default)
            startupGate <- newEmptyMVar
            -- what `fetch` pokes: the fetcher's clock wakes on it; and
            -- what `status` reads: the fetcher's mode
            pk <- Scheduler.newPoke
            modeVar <- Follow.newMode
            appliedVar <- Follow.newApplied
            host <- maybe StatusSink.hostName pure sinkOptions.sinkHost
            when (isJust follow && (isJust switching || hooks.hookHangupFetches)) $
                void (Signals.installHandler Signals.sigHUP (Signals.Catch (Scheduler.poke pk)) Nothing)
            let withBinary f = maybe f (\sw -> f{Serve.followedBinary = Just <$> Switch.switchStatus sw}) switching
                onFetch = withBinary (Follow.followed pk modeVar appliedVar) <$ follow
                sinkConfig path =
                    StatusSink.Config
                        { StatusSink.configPath = path
                        , StatusSink.configInterval = max 1 sinkOptions.sinkInterval * 1000000
                        , StatusSink.configHost = host
                        }
            -- the status sink watches the loop's stream for its triggers,
            -- so what everything below reports through is the loop's own
            -- reporter with the sink beside it; the sink's own complaints
            -- go to the loop's own alone.
            withMaybe sinkOptions.sinkPath (\path -> StatusSink.withSink (sinkConfig path) onFetch own) $ \msink -> do
              sequence_ (StatusSink.sinkMachine <$> msink <*> hooks.hookMachine)
              let tagged = maybe own (reportBoth own . StatusSink.sinkReporter) msink
                  -- with a socket to talk to, the process must outlive
                  -- whatever started it (`< /dev/null &` is the ordinary way
                  -- to run it), so standard input is read as a named source
                  -- rather than as the loop's 'Serve.Stdin': its end of input
                  -- is a hang-up like any client's and only `quit` — from
                  -- stdin or from a client — ends the loop.
                  stdinP = case (listen, binds) of
                      (Nothing, []) -> Serve.stdinProducer stdin
                      _ -> Serve.handleProducer (Serve.Origin "stdin") stdin
                  stdinPs = [stdinP | hooks.hookReadStdin]
                  producersWith followR more =
                      startupFirst $ case follow of
                          Nothing -> stdinPs <> more
                          Just f -> Follow.followerJournaled known followR pk modeVar appliedVar f (putMVar gate ()) : map (Follow.gated gate) stdinPs <> more
                  -- with a journal, what it replays converges once the
                  -- start-up lines are in, and the first round if there is one
                  startupFirst ps = case (startupLines startup, hooks.hookFirstLines <> [Serve.Settle (Serve.Origin "startup") | isJust journaled, not (isJust follow)]) of
                      ([], []) -> ps
                      (ls, firsts) -> firstLinesProducer ls firsts (putMVar startupGate ()) : map (Follow.gated startupGate) ps
                  firstLinesProducer ls firsts primed =
                      Serve.Producer $ \inbox -> do
                          atomically (mapM_ (writeTChan inbox) (map (Serve.Line (Serve.Origin "startup")) ls <> firsts))
                          primed
              -- the listener's reporters answer each socket client on its own
              -- connection, the HTTP server's answer each request with its
              -- own reports, and both hand everything on to the loop's own,
              -- which stays exactly as `fmt` says.
              withMaybe listen Socket.withUnixListener $ \mlistener ->
                withMaybe (nonEmptyList binds) (\bs -> Http.withHttpServerAccess Events.defaultConfig{Events.configRing = eventsRing} access bs (seedHelpText (parseRecord :: Parser seed)) (maybe (pure Serve.Interactive) Serve.followedMode onFetch)) $ \mserver -> do
                    -- exactly one line, once the listener is up, saying what
                    -- is now reachable from the network and on what terms
                    forM_ network $ \case
                        Left t -> hPutStrLn stderr ("serve: exposing HTTP on " <> t.tcpHost <> ":" <> show t.tcpPort <> " with TLS, token from " <> t.tcpTokenPath)
                        Right t -> do
                            hPutStrLn stderr ("serve: exposing HTTP on " <> t.acmeTcpHost <> ":" <> show t.acmeTcpPort <> " with TLS, certificates from " <> Text.unpack t.acmeWanted.wantedDirectory <> ", token from " <> t.acmeTokenPath)
                            forM_ [(host, port) | Certificate.Http01 host port <- [t.acmeWanted.wantedChallenge]] $ \(host, port) ->
                                hPutStrLn stderr ("serve: answering certificate challenges, and nothing else, over HTTP on " <> host <> ":" <> show port)
                    forM_ certificates $ \c -> do
                        forM_ mserver (`Http.serverCertificates` c.certificateStatuses)
                        forM_ msink (`StatusSink.sinkCertificates` c.certificateStatuses)
                    let (serveR0, r0) = reportersOver tagged
                        base = case mlistener of
                            Nothing -> (contramap Serve.attributed serveR0, contramap Serve.attributed r0)
                            Just listener -> Socket.listenerReporters listener tagged
                        (serveR1, r') = maybe base (`Http.serverReporters` base) mserver
                        serveR' = maybe id sayingCertificates certificates serveR1
                        observe acc = do
                            traverse_ (`Http.serverObserver` acc) mserver
                            traverse_ (`StatusSink.sinkObserver` acc) msink
                        more = foldMap (pure . Socket.listenerProducer) mlistener <> foldMap (pure . Http.serverProducer) mserver <> hooks.hookProducers
                        -- the fetcher's reports also go to /events, as its own stream
                        followR = maybe id (\srv fr -> reportBoth fr (Http.serverFollowReporter srv)) mserver (Tagged.followStream tagged)
                        -- a binary on trial is confirmed by the end of a pass
                        passR = case switching of
                            Nothing -> id
                            Just sw -> reportBoth . ReporterM $ \rep -> case Serve.attributed rep of
                                Serve.ConvergeStop _ _ -> Switch.firstPassOver sw
                                Serve.Declared{} | noAutoConverge -> Switch.firstPassOver sw
                                _ -> pure ()
                        followR' = case switching of
                            Nothing -> followR
                            Just sw -> reportBoth followR . ReporterM $ \rep -> case rep of
                                -- nothing to declare is a pass too
                                Follow.NoDiff{} -> Switch.firstPassOver sw
                                _ -> pure ()
                        -- what a node says while it works: to the loop's own
                        -- reporter (text or JSON, as `fmt` says), with a
                        -- server to /events on the `output` stream, and with
                        -- a socket to the client whose command it belongs to
                        nodeLogR = maybe id (\srv nr -> reportBoth nr (Http.serverNodeLogReporter srv)) mserver (Tagged.nodeLogStream tagged)
                        saidR = maybe id (\listener sr -> reportBoth sr (Socket.listenerNodeLogReporter listener)) mlistener (contramap Serve.attributed nodeLogR)
                    forM_ journaled $ \j ->
                        forM_ mserver (`Http.serverJournal` Journal.journalStatus (Serve.journaledFile j))
                    forM_ switching $ \sw -> do
                        Switch.switchReporter sw (runReporter followR . Follow.Binary)
                        forM_ mserver (`Http.serverBinaryStatus` (Just <$> Switch.switchStatus sw))
                    void . maybe id (ordering serveR') certificates $
                        Serve.serveJournaled
                            journaled
                            (fromMaybe (if once then Serve.AfterFirstPass else Serve.UntilQuit) hooks.hookEnding)
                            (if overrideWins then Window.noWindows else Window.windowsAt (rights (map Window.parseWindow wins)))
                            saidR
                            observe
                            rewrites
                            limit
                            (not noAutoConverge)
                            (passR (if once then reportBoth serveR' verdictR else serveR'))
                            r'
                            parseSeedArgs
                            genBase
                            traceBase
                            onFetch
                            (producersWith followR' (foldMap (pure . Switch.switchProducer) switching <> more))
                    -- the loop is over and its producers are gone, so the
                    -- listeners answer reads from the final world and
                    -- refuse commands; they close when these brackets end
                    forM_ linger $ \secs -> when (once && secs > 0) $ do
                        hPutStrLn stderr ("serve: lingering " <> show secs <> "s before exiting")
                        threadDelay (secs * 1000000)
            when once $ do
                outcome <- readIORef verdict
                waiting <- readIORef unanswered
                case outcome of
                    Just (True, 0) -> hPutStrLn stderr "serve: --once: converged"
                    Just (True, remaining) | remaining == waiting -> do
                        hPutStrLn stderr ("serve: --once: waiting for answers (" <> show remaining <> " node(s) left; see `run questions`)")
                        exitWith (ExitFailure waitingExitCode)
                    Just (ok, remaining) -> do
                        hPutStrLn stderr ("serve: --once: did not converge (" <> show remaining <> " node(s) left" <> (if ok then ")" else ", including a failure)"))
                        exitFailure
                    Nothing -> do
                        hPutStrLn stderr "serve: --once: the session ended before any convergence pass ran"
                        exitFailure
        (Query (QueryShow (QuerySelection sel exc) dedupe showDescriptions)) -> do
            withGraph $ \op -> do
                let cograph = runIdentity (expand op)
                computed <- computedRewritten op
                let (selected, excluded) = Query.resolveRewrittenSelectors cograph computed sel exc
                Query.printAnnotated cograph selected excluded dedupe showDescriptions
        (Query (QueryPlan (QuerySelection sel exc) embedDirective)) -> do
            withGraphAndBytes $ \dirBytes op -> do
                let cograph = runIdentity (expand op)
                computed <- computedRewritten op
                let (_, excluded) = Query.resolveRewrittenSelectors cograph computed sel exc
                LBysteString.putStr (encode (planOf dirBytes embedDirective (Set.toList excluded) exc Nothing))
                unless (null sel) $
                    hPutStrLn stderr "warning: query plan does not read --select, and this plan leaves out the --exclude matches only; to run only some nodes, use --only"
        (Query (QueryPlanOnly only (QuerySelection sel exc) embedDirective)) -> do
            withGraphAndBytes $ \dirBytes op -> do
                computed <- computedRewritten op
                let resolved
                        | null sel = Query.resolveOnly (runIdentity (expand op)) computed only exc
                        | otherwise = Left ["--only and --select do not go together"]
                    refusal whys = do
                        forM_ whys $ \why -> hPutStrLn stderr ("query plan: " <> Text.unpack why)
                        exitFailure
                (roots, excluded) <- either refusal pure resolved
                let chosen = (`Query.Only` only) <$> NEList.nonEmpty (Set.toList roots)
                LBysteString.putStr (encode (planOf dirBytes embedDirective (Set.toList excluded) exc chosen))
        (Query (QueryExtractDirective planPath)) -> do
            planBytes <- LBysteString.readFile planPath
            case eitherDecode planBytes of
                Left err -> do
                    putStrLn ("failed to json-parse plan " <> planPath <> ": " <> err)
                    exitFailure
                Right plan ->
                    case Query.planDirective plan of
                        Nothing -> do
                            putStrLn ("plan " <> planPath <> " has no embedded directive (was it created with `query plan --embed-directive`?)")
                            exitFailure
                        Just dirText ->
                            LBysteString.putStr (LBysteString.fromStrict (Text.encodeUtf8 dirText))
        Config seed -> do
            dir <- gen genBase seed
            LBysteString.putStr $ encode dir
  where
    nat = pure . runIdentity

    planOf :: LBysteString.ByteString -> Bool -> [Ref] -> [Text] -> Maybe Query.Only -> Query.Plan
    planOf dirBytes embed excluded patterns =
        Query.Plan (Query.digestBytes dirBytes) excluded patterns (if embed then Just (Text.decodeUtf8 (LBysteString.toStrict dirBytes)) else Nothing)

    {- | The plan of this file, if it was made for the directive with these
    bytes, or for any when forced. Otherwise says why not, on the given handle,
    and ends the process. -}
    planFor :: Handle -> FilePath -> Bool -> LBysteString.ByteString -> IO Query.Plan
    planFor h planPath forceStale dirBytes = do
        planBytes <- LBysteString.readFile planPath
        case eitherDecode planBytes of
            Left err -> do
                hPutStrLn h ("failed to json-parse plan " <> planPath <> ": " <> err)
                exitFailure
            Right plan -> do
                let actual = Query.digestBytes dirBytes
                let expected = Query.planDirectiveDigest plan
                if actual == expected
                    then pure ()
                    else
                        if forceStale
                            then
                                hPutStrLn h $
                                    "warning: plan digest mismatch (plan expects "
                                        <> Text.unpack expected
                                        <> ", this directive hashes to "
                                        <> Text.unpack actual
                                        <> "); proceeding due to --force-stale-plan"
                            else do
                                hPutStrLn h $
                                    "refusing to run stale plan: plan expects digest "
                                        <> Text.unpack expected
                                        <> ", but this directive hashes to "
                                        <> Text.unpack actual
                                exitFailure
                pure plan

    -- what `status` answers is followed by the certificates, to whoever asked
    sayingCertificates :: Certificate.Certificates -> Reporter (Serve.Attributed Serve.Report) -> Reporter (Serve.Attributed Serve.Report)
    sayingCertificates c r1 = ReporterM $ \rep -> do
        runReporter r1 rep
        case Serve.attributed rep of
            Serve.StatusReport{} -> traverse_ (\st -> runReporter r1 (Serve.CertificateReport st <$ rep)) =<< c.certificateStatuses
            _ -> pure ()

    -- orders and renews beside the loop. It is told to stop at the end and
    -- not waited for: a look-up or a request under way must not hold `quit`.
    ordering :: Reporter (Serve.Attributed Serve.Report) -> Certificate.Certificates -> IO a -> IO a
    ordering r1 c act =
        bracket
            (forkIO (c.certificateRun (runReporter r1 . Serve.Attributed Nothing . Serve.CertificateReport)))
            (void . forkIO . killThread)
            (const act)

    cannotApply :: Follow.Document -> [Text]
    cannotApply doc = maybe [] ($ doc) hooks.hookDocument <> unreadableSeeds (Proxy @seed) (Proxy @directive) doc

    {- | The one 'Tagged.Tagged' reporter a @run up@\/@run down@\/@run
    serve@ speaks through, by 'ReportFormat': for 'ReportText' it dispatches
    back to the reporters the binary passed in (so nothing about the text
    output changes), for 'ReportJson' it is "Salmon.Reporter.Tagged"'s line
    writer on stdout in their place. The tending loop's own stream never
    reaches here on its own — @serve@ forwards what it keeps of it as
    'Serve.Tended', which the encoding nests — so its slot is 'silent'. The
    fetcher's stream ("Salmon.Actions.Follow") goes through here too, so
    that @--json@ covers it and a status sink can watch it. -}
    taggedFor :: ReportFormat -> Reporter Tagged.Tagged
    taggedFor fmt = case fmt of
        ReportText -> Tagged.reportTexts serveR r silent Follow.reportText (Tagged.reportNodeLogText stdout)
        ReportJson -> Tagged.reportJSONLines stdout
        -- the JSON half needs a file opened, which @serve@ adds beside this
        ReportTextJsonLog _ -> taggedFor ReportText

    jsonLogPath :: ReportFormat -> Maybe FilePath
    jsonLogPath (ReportTextJsonLog path) = Just path
    jsonLogPath _ = Nothing

    {- | @--json-log FILE@, opened for appending before anything is bound or
    read, so a path that cannot be written stops the loop before it starts.
    The handle stays open for the life of the process: every report is
    flushed as it is written ('Tagged.reportJSONLines'), so nothing is lost
    to its not being closed. -}
    openJsonLog :: FilePath -> IO Handle
    openJsonLog path = do
        opened <- try (openFile path AppendMode)
        case opened of
            Left err -> do
                hPutStrLn stderr ("--json-log " <> path <> ": " <> show (err :: IOException))
                exitFailure
            Right h -> pure h

    -- | The tagged reporter split contravariantly into the two the drivers take.
    reportersOver :: Reporter Tagged.Tagged -> (Reporter Serve.Report, Reporter (UpDown.Report Extension))
    reportersOver tagged = (Tagged.serveStream tagged, Tagged.updownStream tagged)

    updownFor :: ReportFormat -> Reporter (UpDown.Report Extension)
    updownFor = snd . reportersOver . taggedFor

    {- | Standard output flushed at every line whatever it is attached to. A
    terminal already is; a file or a pipe is block-buffered by default, so
    the text reports of a pass redirected to a log arrived in 8k chunks,
    long after the nodes they are about. -}
    reportByLine :: IO ()
    reportByLine = hSetBuffering stdout LineBuffering

    {- | A one-shot pass with a listener for what its nodes say while they
    work ("Salmon.Builtin.NodeLog"), printed or JSON-encoded like every
    other report of the pass. -}
    listening :: ReportFormat -> IO a -> IO a
    listening fmt act = do
        reportByLine
        NodeLog.withSink (Tagged.nodeLogStream (taggedFor fmt)) act

    -- | The questions a graph asks, in dependency order. One inside a
    -- deferred graph is not seen, as nothing in there is.
    questionsOf :: Op -> IO [Question.Question]
    questionsOf op = do
        dag <- UpDown.expandDag r nat op
        pure [q | aref <- Dag.dagOrder dag, Just act <- [Dag.representativeOf dag aref], Just q <- [Question.questionOf act.extension]]

    -- | Whoever can be asked is found before anything is read or run.
    withAsk :: Maybe Ask.AskWith -> (Maybe Ask.Ask -> IO ()) -> IO ()
    withAsk Nothing k = k Nothing
    withAsk (Just how) k = do
        done <- Ask.withAsking how (k . Just)
        case done of
            Right () -> pure ()
            Left why -> hPutStrLn stderr (Text.unpack why) >> exitFailure

    exitWithVerdict :: UpDown.Verdict -> IO ()
    exitWithVerdict v = case v of
        UpDown.PassConverged -> pure ()
        UpDown.PassWaiting -> exitWith (ExitFailure waitingExitCode)
        UpDown.PassFailed -> exitFailure

    {- | @run up@'s verdict on contained failures ("Salmon.Op.Contained"):
    the reporter counts the 'UpDown.Contained' reports going through it, and
    the action, run after the pass, says how many on standard error when
    there were any (standard output may be @--json@'s). Says nothing, and so
    changes nothing, for a graph with no contained node. -}
    countingContained :: Reporter (UpDown.Report Extension) -> IO (Reporter (UpDown.Report Extension), IO ())
    countingContained r' = do
        n <- newIORef (Set.empty :: Set Ref)
        -- a set, since --ask runs several passes and a later one may bring
        -- up what an earlier one could not
        let counter = ReporterM $ \rep -> case rep of
                UpDown.Contained act -> modifyIORef' n (Set.insert act.extension.ref)
                UpDown.Done act -> modifyIORef' n (Set.delete act.extension.ref)
                _ -> pure ()
        let say = do
                k <- Set.size <$> readIORef n
                when (k > 0) $
                    hPutStrLn stderr $
                        "run up: "
                            <> show k
                            <> " node(s) failed or were blocked inside a contained section; not counted against this pass"
        pure (reportBoth r' counter, say)

    {- | @run up@: everything in this one directive's graph is wanted up, so
    that is the rewrites' 'phaseDesired'. What the plan leaves alone
    ('PlanRun.leftAlone') is what they must not collect: batching a node the
    operator asked to skip would run it anyway, under another node's name.

    Exclusion is a 'UpDown.Gate' rather than 'Query.forceSkip' precisely so it
    composes with collections — a batch is worth running iff some member of
    it is, which is the same 'Rewrite.membersOf' translation @serve@'s gate
    does. The report stream is identical either way: both produce a 'Skip'.

    Questions nobody has answered ("Salmon.Builtin.Question") are listed on
    standard error once the pass is over. With someone to ask, they are asked
    instead, all together, and what was not done is run again, until none is
    left or none of them got an answer.

    A plan that names what to run ("Salmon.Actions.PlanRun") is refused as a
    whole when it cannot be followed, and then nothing runs. -}
    runUp :: Maybe Ask.Ask -> Reporter (UpDown.Report Extension) -> UpDown.Gate Extension -> Maybe PassPhase -> Maybe Query.Plan -> Op -> IO UpDown.Verdict
    runUp ask r' windowGate phase plan op = do
        dag <- UpDown.expandDag r' nat op
        let excluded = maybe Set.empty (PlanRun.leftAlone dag) plan
        let computed = Rewrite.rewrite rewrites (Phase (Set.fromList (Dag.dagOrder dag)) excluded) dag
        forM_ (foldMap (PlanRun.excludedAbsent dag computed) plan) $ Text.hPutStrLn stderr
        case traverse (PlanRun.choose dag computed) plan of
            Left whys -> do
                forM_ whys $ \why -> Text.hPutStrLn stderr ("refusing to run: " <> why)
                pure UpDown.PassFailed
            Right chosen -> case (,) <$> plan <*> join chosen of
                Nothing -> runWith computed (bothGates windowGate (excluding computed excluded)) Nothing
                named -> runWith computed windowGate named
      where
        runWith computed gate chosen = case phase of
            Nothing -> onlyChosen computed gate chosen
            -- only --phase build parses ('passPhaseOnly')
            Just _ -> case buildPhaseGate (Rewrite.computedDag computed) of
                Left err -> do
                    hPutStrLn stderr ("refusing --phase build: " <> err)
                    pure UpDown.PassFailed
                Right (selected, phaseGate) -> case chosen of
                    Nothing -> do
                        sayBuildPhase computed selected
                        asking (bothGates phaseGate gate) (Rewrite.computedDag computed) Set.empty
                    Just (p, c) -> case PlanRun.within computed p selected c of
                        Nothing -> do
                            hPutStrLn stderr "refusing --phase build: the plan names no node of the build phase"
                            pure UpDown.PassFailed
                        Just c' -> onlyChosen computed gate (Just (p, c'))

        sayBuildPhase computed selected =
            hPutStrLn stderr $
                "--phase build: running "
                    <> show (Set.size selected)
                    <> " of "
                    <> show (length (Dag.dagOrder (Rewrite.computedDag computed)))
                    <> " nodes, skipping the rest"

        -- the chosen nodes come first: a window has nothing to say about a
        -- node that would not run anyway
        onlyChosen computed gate = \case
            Nothing -> asking gate (Rewrite.computedDag computed) Set.empty
            Just (_, c) -> do
                hPutStrLn stderr $
                    "this plan names what to run: "
                        <> show (Set.size (PlanRun.chosenRuns c))
                        <> " of "
                        <> show (length (Dag.dagOrder (Rewrite.computedDag computed)))
                        <> " nodes, skipping the rest"
                (chosenGate, sayRest) <- PlanRun.lookingAtOutside (Text.hPutStrLn stderr . ("run up: " <>)) c
                verdict <- asking (bothGates chosenGate gate) (Rewrite.computedDag computed) Set.empty
                sayRest
                pure verdict

        -- a node an earlier pass brought up is not run again: one without a
        -- check would be
        asking :: UpDown.Gate Extension -> Dag.Dag Extension -> Set Ref -> IO UpDown.Verdict
        asking gate dag done = do
            upRef <- newIORef done
            openRef <- newIORef []
            let watch = ReporterM $ \rep -> case rep of
                    UpDown.Done act -> modifyIORef' upRef (Set.insert act.extension.ref)
                    UpDown.Skip act -> modifyIORef' upRef (Set.insert act.extension.ref)
                    UpDown.Waiting act _ -> modifyIORef' openRef ([q | Just q <- [Question.questionOf act.extension]] <>)
                    _ -> pure ()
                again :: UpDown.Gate Extension
                again act = pure (if Set.member act.extension.ref done then UpDown.Skippable else UpDown.Required)
            outcome <- UpDown.upDagOutcome (bothGates again gate) (reportBoth r' watch) dag
            open <- reverse <$> readIORef openRef
            answered <- case ask of
                Just put | not (null open) -> put open
                _ -> pure 0
            if answered > 0
                then readIORef upRef >>= asking gate dag
                else do
                    listOpen outcome open
                    pure outcome.outcomeVerdict

        listOpen :: UpDown.Outcome -> [Question.Question] -> IO ()
        listOpen _ [] = pure ()
        listOpen outcome open = do
            hPutStrLn stderr $
                "run up: waiting for "
                    <> show (length open)
                    <> " answer(s), holding up "
                    <> show (length outcome.outcomeWaitsFor)
                    <> " node(s); answer with `run up --ask` or `run answer NAME`"
            forM_ open $ \q -> do
                state <- Question.questionState q
                traverse_ (Text.hPutStrLn stderr) (Ask.renderOpen q state)

    {- | The registered rewrites, then the two-phase barrier
    ("Salmon.Op.PassPhase"), last so that it reads the tags of the nodes
    the other rewrites left in place. The identity on a graph with no
    node marked build or deploy. Then the order that has like things done
    together ("Salmon.Op.Gather"), which reads the edges all of them left. -}
    rewrites :: [Rewrite Extension]
    rewrites = rewrites0 <> [PassPhase.barrier, Gather.gather]

    {- | @run down@: nothing is wanted up, which is what makes a
    direction-aware rewrite emit a teardown batch here and an install batch
    under @run up@, from the same registered phase. -}
    runDown :: Reporter (UpDown.Report Extension) -> Op -> IO Bool
    runDown r' op = do
        dag <- UpDown.expandDag r' nat op
        let computed = Rewrite.rewrite rewrites (Phase Set.empty Set.empty) dag
        UpDown.downDag UpDown.alwaysRequired r' (Rewrite.computedDag computed)

    {- | @run down --plan@ ("Salmon.Actions.PlanRun", 'PlanRun.chooseDown').
    The rewrites are told what stays, as nodes still wanted and as nodes not to
    collect. A plan that cannot be followed is refused as a whole, and then
    nothing is taken down. -}
    runDownPlan :: Reporter (UpDown.Report Extension) -> Query.Plan -> Op -> IO Bool
    runDownPlan r' plan op = do
        dag <- UpDown.expandDag r' nat op
        let stays = PlanRun.leftStanding dag plan
        let computed = Rewrite.rewrite rewrites (Phase stays stays) dag
        -- the graph `query plan` matched the patterns against
        let planned = Rewrite.rewrite rewrites (Rewrite.wholeGraph dag) dag
        let idle = case plan.planOnly of
                Nothing -> Query.idlePatterns (runIdentity (expand op)) planned plan.planExcludedPatterns
                -- `query plan` refused those already
                Just _ -> []
        when (isJust plan.planOnly) $
            forM_ (PlanRun.excludedAbsent dag computed plan) $ Text.hPutStrLn stderr
        let refusal whys = do
                forM_ whys $ \why -> Text.hPutStrLn stderr ("refusing to run: " <> why)
                pure False
        case PlanRun.chooseDown dag computed plan of
            _ | not (null idle) -> refusal ["the plan's --exclude " <> pat <> " matches no node of this graph, so what it was to keep would go" | pat <- idle]
            Left whys -> refusal whys
            Right teardown -> do
                hPutStrLn stderr $
                    "run down: this plan takes down "
                        <> show (Set.size (PlanRun.downGoes teardown))
                        <> " of "
                        <> show (length (Dag.dagOrder (Rewrite.computedDag computed)))
                        <> " nodes"
                PlanRun.tearDown r' (Text.hPutStrLn stderr . ("run down: " <>)) computed teardown

    {- | (R4): the whole-graph 'Rewritten' `run tree`\/`run dag`\/`query`
    all read from — everything in the declared graph is "desired" and
    nothing is "ignored", the same 'Phase' 'Rewrite.wholeGraph' builds for a
    bare @run down@'s rewrite pass, since none of the three is about one
    direction of travel. Kept as the full 'Rewritten' (not just
    'Rewrite.computedDag') because `query` also needs 'Rewrite.membersOf' —
    see 'Query.resolveRewrittenSelectors'.
    -}
    computedRewritten :: Op -> IO (Rewritten Extension)
    computedRewritten op = do
        dag <- UpDown.expandDag r nat op
        pure (Rewrite.rewrite rewrites (Rewrite.wholeGraph dag) dag)

    computedTreeDag :: Op -> IO (Dag.Dag Extension)
    computedTreeDag op = Rewrite.computedDag <$> computedRewritten op

    -- | Held by the maintenance windows (reported on stderr) or excluded: skipped.
    windowsFor :: [Text] -> Bool -> UpDown.Gate Extension
    windowsFor wins override
        | override = UpDown.alwaysRequired
        | otherwise = Window.windowGate (rights (map Window.parseWindow wins)) $ \act next ->
            hPutStrLn stderr $
                "held by maintenance window until "
                    <> maybe "(never)" show next
                    <> ": "
                    <> show act.shorthand

    bothGates :: UpDown.Gate Extension -> UpDown.Gate Extension -> UpDown.Gate Extension
    bothGates g1 g2 act = do
        a <- g1 act
        case a of
            UpDown.Skippable -> pure UpDown.Skippable
            _ -> g2 act

    excluding :: Rewritten Extension -> Set Ref -> UpDown.Gate Extension
    excluding computed excluded
        | Set.null excluded = UpDown.alwaysRequired
        | otherwise = \act ->
            pure $
                if any (`Set.notMember` excluded) (Set.toList (Rewrite.membersOf computed act.extension.ref))
                    then UpDown.Required
                    else UpDown.Skippable

    -- | Reads the directive from standard input. One that does not parse ends
    -- the process with a failure ('unreadableDirective'), and @cont@ never runs.
    withGraph :: (Op -> IO a) -> IO a
    withGraph cont = withGraphAndBytes (const cont)

    -- | Like 'withGraph', but also hands the continuation the exact raw
    -- bytes read off stdin — needed to digest the directive itself (see
    -- 'Query.digestBytes'), since re-'encode'ing the decoded value gives no
    -- guarantee of hashing to the same bytes.
    withGraphAndBytes :: (LBysteString.ByteString -> Op -> IO a) -> IO a
    withGraphAndBytes cont = do
        jsonbody <- LBysteString.getContents
        _ <- pure $! LBysteString.length jsonbody
        stdinOnDevNull
        case eitherDecode jsonbody of
            Left err -> unreadableDirective jsonbody err
            Right a -> cont jsonbody (run traceBase a)

    -- | Said on standard error (standard output may be @--json@'s, or a graph
    -- going to another program), and exit 1: @config ... | run up@ otherwise
    -- reads as a success when @config@ failed and wrote nothing.
    unreadableDirective :: LBysteString.ByteString -> String -> IO a
    unreadableDirective bytes err = do
        hPutStrLn stderr $
            if LBysteString.null bytes
                then "no directive on standard input (did the command before the pipe fail?)"
                else "failed to json-parse graph: " <> err
        exitFailure

{- | Points descriptor 0 at @\/dev\/null@ once the directive has been read.
The lazy read closes standard input at its end, and a closed descriptor 0 is
handed to the next file this process opens: a node that then gives that file
to a child as its standard output, with the child's standard input replaced
('Salmon.Builtin.Nodes.Binary.detachedStdin'), has the child's @dup2@ onto 0
overwrite it first. Seen with the tunnel's kit key (Layer 2, F12): @wg
genkey@ wrote its key to a descriptor that was @\/dev\/null@ read-only, got
@EBADF@, exited 0, and left an empty @private.key@.
-}
stdinOnDevNull :: IO ()
stdinOnDevNull = do
    fd <- Posix.openFd "/dev/null" Posix.ReadOnly Posix.defaultFileFlags
    when (fd /= Posix.stdInput) $ do
        _ <- Posix.dupTo fd Posix.stdInput
        Posix.closeFd fd

{- | What @run up --phase build@ runs ("Salmon.Op.PassPhase"): the build
nodes and their dependencies, and a 'UpDown.Gate' skipping every other node.
A skipped node releases its dependants, so nothing outside the selection
blocks the build phase; the barrier keeps every deploy node behind the build
nodes anyway. 'Left' (the message, naming nodes by shorthand) when no node is
marked build or a deploy node is among the build nodes' dependencies, in
which case nothing should run.
-}
buildPhaseGate :: Dag.Dag Extension -> Either String (Set Ref, UpDown.Gate Extension)
buildPhaseGate dag =
    case PassPhase.buildSelection dag of
        Left PassPhase.NoBuildNode -> Left "no node is marked build (inBuildPhase)"
        Left (PassPhase.DeployUnderBuild refs) ->
            Left $
                "these nodes are marked deploy but a build node depends on them: "
                    <> Text.unpack (Text.intercalate ", " (fmap nameOf refs))
        Right selected -> Right (selected, gateFor selected)
  where
    nameOf aref = maybe (Text.pack (show aref)) (\act -> act.shorthand) (Dag.representativeOf dag aref)
    gateFor :: Set Ref -> UpDown.Gate Extension
    gateFor selected act =
        pure $
            if Set.member act.extension.ref selected
                then UpDown.Required
                else UpDown.Skippable

{- | What @run up@, and @run serve --once@, exit with when all that is left is
questions nobody has answered: @EX_TEMPFAIL@, so that a script can tell waiting
from broken. A failure is still 1.
-}
waitingExitCode :: Int
waitingExitCode = 75

-- | Bracket over an optional resource: the continuation gets 'Nothing'
-- when there was nothing to acquire.
withMaybe :: Maybe x -> (x -> (y -> IO r) -> IO r) -> (Maybe y -> IO r) -> IO r
withMaybe Nothing _ k = k Nothing
withMaybe (Just x) with k = with x (k . Just)

-- | 'Nothing' for an empty list, for 'withMaybe' over a list of resources.
nonEmptyList :: [x] -> Maybe [x]
nonEmptyList [] = Nothing
nonEmptyList xs = Just xs

{- | A seed parser's own @--help@ text, as @config --help@ prints it: what
@GET \/help\/seed@ answers, the one non-generic surface the server has.
-}
seedHelpText :: Parser seed -> Text
seedHelpText p =
    case execParserPure defaultPrefs (info (p <**> helper) briefDesc) ["--help"] of
        Failure failure -> Text.pack (fst (renderFailure failure "config"))
        Success _ -> ""
        CompletionInvoked _ -> ""

-- | This process's arguments with @run serve@ made a @run serve-check@.
checkArgs :: String -> [String] -> Maybe [String]
checkArgs nonce args = case args of
    ("run" : "serve" : rest) -> Just (["run", "serve-check", "--nonce", nonce] <> rest)
    (w : rest) -> (w :) <$> checkArgs nonce rest
    [] -> Nothing

{- | Runs a seed's own command-line parser over the arguments of one @run
serve@ declaration — i.e. the same words that would follow @config@ on an
actual command line.
-}
parseSeedArgs :: forall seed. (ParseRecord seed) => [String] -> Either Text seed
parseSeedArgs args =
    case execParserPure defaultPrefs (info parseRecord briefDesc) args of
        Success seed -> Right seed
        Failure failure -> Left (Text.pack $ fst $ renderFailure failure "config")
        CompletionInvoked _ -> Left "unexpected shell-completion request"

updownOnReport ::
    Reporter (UpDown.Report Extension) ->
    Reporter Op
updownOnReport r =
    ReporterM $ \op -> void $ UpDown.upTree r nat op
  where
    nat = pure . runIdentity

injectRemoteSubgraphs :: Int -> Op -> Op
injectRemoteSubgraphs lvl orig =
    orig `overlaid` flattenAllRemoteCalls orig

-- | A record for dynamic remote-op.
data RemoteOp = RemoteOp {unRemote :: Op}

flattenAllRemoteCalls :: Op -> Op
flattenAllRemoteCalls root =
    op "remote-call-details" (deps remoteCalls) id
  where
    remoteCalls = concatMap adapt $ collectDynamics root
    adapt :: (Op, [RemoteOp]) -> [Op]
    adapt (orig, remotes) = [unRemote r | r <- remotes]
