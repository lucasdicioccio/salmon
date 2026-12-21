{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The opt-in full down at shutdown (feature @1c84a950@, a follow-up of
the ordered shutdown, "Test.OrderedShutdownSpec"): a role with
'RoleSupervisor.roleDownAtShutdown' pushes 'Serve.ShutdownFullDown'
instead of 'Serve.Shutdown', and the serve loop runs every node's @down@,
dependants first, letting a held service go when the pass reaches it,
within a budget.

Layer 0: the role's default is off; what 'RoleSupervisor.standDownProducer'
pushes and says, with and without the flag; the budget from PID 1's
@shutdown_deadline@ ('RoleSupervisor.fullDownBudget': the deadline less
min(10 s, half of it), or the role's own number); the
"Salmon.Op.KeptAtShutdown" marker leaves the representative alone.

Layer 1: a serve loop in-process over @cfg@ (one-shot) <- @svc@ (held) <-
@db@ (one-shot whose @down@ needs @svc@ running), fed
'Serve.ShutdownFullDown': @db@ comes down while @svc@ still runs, @svc@
is let go before @cfg@'s @down@, and the loop ends; a failing @down@ of
@db@ blocks @cfg@ (containment) while @svc@ is still let go after the
pass; a hung @down@ is cut off at the budget and @svc@ is still let go;
a budget of @0@ runs no @down@ at all; with @db@ marked kept at shutdown,
neither its @down@ nor @cfg@'s (under it) runs, a sibling's does, and
@svc@ is still let go. And a role supervisor with the flag
removes its file at the stand-down, one without it keeps it.

No PID 1 and no signal here: that half is "Test.OrderedShutdownSpec" and
@rs\/salmon-init@'s tests.
-}
module Test.FullDownShutdownSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTChanIO, readTChan, writeTChan)
import Control.Exception (bracket, onException)
import Control.Monad (forM_, forever, when)
import Data.Aeson (FromJSON, ToJSON)
import Data.Functor.Contravariant (contramap)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (elemIndex)
import qualified Data.List as List
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Set as Set
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Generic (ParseRecord)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Op, Track', deps, down, managed, op, ref, up)
import Salmon.Builtin.Extension (evalDeps, ignoreTrack)
import qualified Salmon.Builtin.Nodes.ClipCpp as Clip
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Gcp.Billing as Billing
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as Dns
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import qualified Salmon.Builtin.Nodes.Gcp.Iam as Iam
import qualified Salmon.Builtin.Nodes.Gcp.Logging as Logging
import qualified Salmon.Builtin.Nodes.Gcp.SecretManager as Secrets
import qualified Salmon.Builtin.Nodes.Gcp.Storage as Storage
import qualified Salmon.Builtin.Nodes.LlamaServer as Llama
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.PgBouncer.AuthQuery as AuthQuery
import qualified Salmon.Builtin.Nodes.PgTextSearch as TextSearch
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import Salmon.Builtin.Extension (Extension (..), amendNode, withKeptAtShutdown)
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Builtin.RoleSupervisor (FullDown (..), Role (..), defaultRole, fullDownBudget, readDeadline, standDown, standDownMessage, standDownOrigin, standDownProducer, superviseRoleWith)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.KeptAtShutdown (isKeptAtShutdown, isKeptAtShutdownDynamic)
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import qualified Salmon.Op.Window as Window
import Salmon.Reporter (silent)
import Test.Harness (capture, withSocketDir, withTempDir)

tests :: TestTree
tests =
    testGroup
        "full down at shutdown: roleDownAtShutdown and Serve.ShutdownFullDown (Layer 0 + Layer 1)"
        [ testGroup
            "Layer 0: the flag"
            [ testCase "off by default: the producer pushes Shutdown and says what it said before" defaultIsOff
            , testCase "on: the producer pushes ShutdownFullDown with the budget and says so" flagOn
            , testCase "the budget: PID 1's deadline less min(10s, half of it), or the role's own number" budgets
            , testCase "the marker is left out of the representative and is idempotent" markerRendersNothing
            , testCase "the borderline builtins of #442's table are kept too, and render nothing for it" borderlineKept
            , testCase "a package graph opted in to removal keeps its packages at shutdown; a kept one adds no cone" packagesRemovedKeptAtShutdown
            ]
        , testGroup
            "Layer 1: the serve loop"
            [ testCase "dependants first: db down while svc runs, svc let go before cfg's down" fullDownInOrder
            , testCase "a failed down blocks what it stands on; the service is still let go" fullDownContained
            , testCase "a hung down is cut off at the budget; the service is still let go" fullDownCutOff
            , testCase "a budget of 0 runs no down: the plain stand-down" fullDownZero
            , testCase "a node kept at shutdown: its down and what it stands on are skipped, the service still let go" fullDownKept
            ]
        , testGroup
            "Layer 1: the role supervisor"
            [ testCase "with the flag the stand-down removes the file, without it the file stays" supervisorFullDown
            ]
        ]

-------------------------------------------------------------------------------
-- Layer 0

pushed :: Role -> IO Serve.Line
pushed role = do
    inbox <- newTChanIO
    Serve.produceInto (standDownProducer role (pure ())) inbox
    atomically (readTChan inbox)

defaultIsOff :: Assertion
defaultIsOff = do
    let role = defaultRole "full-down-test"
    assertEqual "off by default" Nothing role.roleDownAtShutdown
    -- pinned: the line PolicyBoot's standDownOrder looks for
    assertEqual "the console line is unchanged" "asked to stand down: letting go of every service, dependants first" (standDownMessage role (Just 30000))
    assertEqual "whatever PID 1 said" (standDownMessage role (Just 30000)) (standDownMessage role Nothing)
    line <- pushed role
    assertEqual "Shutdown, as before" (Serve.Shutdown standDownOrigin) line

flagOn :: Assertion
flagOn = do
    let role = (defaultRole "full-down-test"){roleDownAtShutdown = Just (FullDownFor 12)}
    line <- pushed role
    assertEqual "a full down with its budget" (Serve.ShutdownFullDown standDownOrigin 12) line
    let msg = standDownMessage role (Just 30000)
    assertBool ("says the budget: " <> show msg) ("12s" `Text.isInfixOf` msg && "every effect down" `Text.isInfixOf` msg && "as the role says" `Text.isInfixOf` msg)
    assertBool "a zero budget says it has no time" ("no time" `Text.isInfixOf` standDownMessage role{roleDownAtShutdown = Just (FullDownFor 0)} Nothing)
    -- from the deadline: what PID 1 said, else the compiled-in 30s
    let within = role{roleDownAtShutdown = Just WithinDeadline}
    assertEqual "told 45s" (Serve.ShutdownFullDown standDownOrigin 35) (snd (standDown within (Just 45000)))
    let told = standDownMessage within (Just 45000)
    assertBool ("says the deadline and the margin: " <> show told) ("35s" `Text.isInfixOf` told && "PID 1's shutdown_deadline 45s less 10s" `Text.isInfixOf` told)
    let untold = standDownMessage within Nothing
    assertBool ("says it assumed 30s: " <> show untold) ("20s" `Text.isInfixOf` untold && "did not say" `Text.isInfixOf` untold && "assuming 30s less 10s" `Text.isInfixOf` untold)

budgets :: Assertion
budgets = do
    let b = fullDownBudget
    assertEqual "untold: 30s less 10s" 20 (b Nothing WithinDeadline)
    assertEqual "30s" 20 (b (Just 30000) WithinDeadline)
    assertEqual "60s" 50 (b (Just 60000) WithinDeadline)
    assertEqual "20s: 10s either way" 10 (b (Just 20000) WithinDeadline)
    assertEqual "10s: half" 5 (b (Just 10000) WithinDeadline)
    assertEqual "3s: half, rounded down" 1 (b (Just 3000) WithinDeadline)
    assertEqual "1s: no time" 0 (b (Just 1000) WithinDeadline)
    assertEqual "0s: no time" 0 (b (Just 0) WithinDeadline)
    assertEqual "the override wins" 7 (b (Just 60000) (FullDownFor 7))
    assertEqual "the env value" (Just 2500) (readDeadline (Just "2500"))
    assertEqual "not a number" Nothing (readDeadline (Just "2.5s"))
    assertEqual "empty" Nothing (readDeadline (Just ""))
    assertEqual "unset" Nothing (readDeadline Nothing)

markerRendersNothing :: Assertion
markerRendersNothing = do
    let plain = FS.filecontents (FS.FileContents "/nonexistent/full-down-marker" ("x" :: Text))
        marked = amendNode withKeptAtShutdown plain
        twice = amendNode withKeptAtShutdown marked
        actOf :: Op -> Act Extension
        actOf o = case o.node of
            Actions a -> a
            Actionless -> error "a builtin node has actions"
    assertBool "plain is not kept" (not (isKeptAtShutdown (actOf plain).extension))
    assertBool "marked is kept" (isKeptAtShutdown (actOf marked).extension)
    assertEqual "one marker however often" 1 (length (filter isKeptAtShutdownDynamic (actOf twice).extension.dynamics))
    assertBool "same representative: marking renders nothing, restarts nothing" (Dag.sameRepresentative (actOf plain) (actOf marked))
    assertEqual "nor in what /dag shows" (Dag.representative (actOf plain)).repDynamics (Dag.representative (actOf marked)).repDynamics
    -- a builtin whose down destroys data carries it; a plain file does not
    let scratch = actOf (FS.scratchDir (FS.Directory "/nonexistent/full-down-scratch"))
    assertBool "scratchDir is kept at shutdown" (isKeptAtShutdown scratch.extension)
    assertEqual "and renders no dynamics for it" [] (Dag.representative scratch).repDynamics

{- | The owner's answer on #442: every borderline node of its "not marked"
table is kept at shutdown too. @apt-get remove@ is not here: only an
opted-in removal is kept ('packagesRemovedKeptAtShutdown'). The
tunnel host's spoke teardown is in the experimental package and is not
built by this suite.
-}
borderlineKept :: Assertion
borderlineKept = do
    let actOf :: Op -> Act Extension
        actOf o = case o.node of
            Actions a -> a
            Actionless -> error "a builtin node has actions"
        project = Core.Project "p"
        completion = Job.Completion Systemd.System "j.service" [] (Just "/nonexistent/j.stamp")
        aq = PgBouncer.AuthQuery "lookup" "/nonexistent/pw" Nothing "pgbouncer" "user_lookup"
        nodes =
            [ ("podman-run", Podman.runContainer silent ignoreTrack Podman.dockerRegistry (Podman.Image "img") (Podman.ContainerName "c") Podman.noRunOptions)
            , ("gcp-service-account", Iam.serviceAccount silent ignoreTrack project "sa")
            , ("gcp-iam-binding", Iam.iamBinding silent ignoreTrack (Iam.IamBinding (Iam.User "u@example.org") "roles/viewer" "p"))
            , ("gcp-custom-role", Iam.customRole silent ignoreTrack (Iam.CustomRole "r" project "/nonexistent/role.yaml"))
            , ("gcp-service-account-key", Iam.serviceAccountKey silent ignoreTrack (Iam.ServiceAccountKey project "sa" "/nonexistent/key.json"))
            , ("gcp-address", Compute.address silent ignoreTrack (Compute.Address "a" project (Core.Region "r") Compute.ExternalAddress))
            , ("gcp-log-metric", Logging.logMetric silent ignoreTrack (Logging.LogMetric project "m" "" "severity>=ERROR"))
            , ("gcp-billing-link", Billing.linkBillingAccount silent ignoreTrack project (Billing.BillingAccount "000000-000000-000000"))
            , ("pg-extension", Postgres.extension silent ignoreTrack 5432 ignoreTrack (Postgres.PgExtension "vector" "db" Nothing False))
            , ("pgbouncer-auth-query-function", AuthQuery.lookupFunction silent ignoreTrack 5432 ignoreTrack ignoreTrack "db" aq)
            , ("llama-install", Llama.llamaInstall (Llama.LlamaRelease "b1" "https://example.org/llama.tar.gz" (Text.replicate 64 "0") "/nonexistent/llama"))
            , ("clip-cpp-build", Clip.clipBuild silent (Clip.ClipTools ignoreTrack ignoreTrack (FS.dir (FS.Directory "/nonexistent/cc"))) (Clip.ClipSource "https://example.org/clip.git" (Text.replicate 40 "0") "/nonexistent/clip" False Nothing))
            , ("pg-textsearch-files", TextSearch.releaseFiles 17 "/nonexistent/pg_config" (TextSearch.Release "0.1.0" "/nonexistent/x.zip" (Text.replicate 64 "0")))
            , ("systemd-job-completed", Job.completedRun silent ignoreTrack completion)
            , ("systemd-job-launched", Job.launchedRun silent ignoreTrack Job.noWait completion)
            ]
        -- marked by #442 itself, asserted here for the first time (#442 tested scratchDir's alone)
        destroying =
            [ ("gcp-bucket", Storage.bucket silent ignoreTrack (Storage.Bucket "b" project (Core.Region "r") True))
            , ("gcp-secret", Secrets.secret silent ignoreTrack (Secrets.Secret "s" project "automatic"))
            , ("gcp-managed-zone", Dns.managedZone silent ignoreTrack (Dns.ManagedZone "z" project "example.org." "zone"))
            ]
    forM_ (nodes <> destroying) $ \(name, o) -> do
        let a = actOf o
        assertBool (name <> " is kept at shutdown") (isKeptAtShutdown a.extension)
        assertEqual (name <> " renders no dynamics for it") [] (filter ("KeptAtShutdown" `List.isInfixOf`) (Dag.representative a).repDynamics)
        assertEqual (name <> ": the representative is the unmarked one's") (Dag.representative (unmark a)).repDynamics (Dag.representative a).repDynamics
  where
    unmark a = a{extension = a.extension{dynamics = filter (not . isKeptAtShutdownDynamic) a.extension.dynamics}}

{- | The owner's answer to PR 455's Q3 (2026-12-21): a graph that opted in
to package removal with 'Debian.packagesRemovedOnDown' removes them on
@run down@, not at a role's full down at shutdown. Its package node is
marked, so the shutdown's cone holds the package and its apt index; a
non-package node of the same graph is not marked; a graph wrapped in
'Debian.packagesKept' gets no cone from its packages (their @down@ is
nothing, and what they stand on is not held back). Nothing renders
differently. This holds with PR 452 as well (there the removal itself is
opt-in, and its @removedOnDown@ must carry the marker): the case reads the
marker through the public wrappers only.
-}
packagesRemovedKeptAtShutdown :: Assertion
packagesRemovedKeptAtShutdown = do
    let pkg = Debian.deb (Debian.Package "hello")
        actOf :: Op -> Act Extension
        actOf o = case o.node of
            Actions a -> a
            Actionless -> error "a builtin node has actions"
        coneOf = Serve.keptAtShutdownCone . Dag.foldDag Dag.sameRepresentative . evalDeps
        removed = Debian.packagesRemovedOnDown pkg
        keptPkgs = Debian.packagesKept pkg
        fileRef = mkRef "full-down-plain" ("f" :: Text)
        plain = op "plain" (deps []) $ \e -> e{ref = fileRef}
        withPlain = Debian.packagesRemovedOnDown (op "top" (deps [pkg, plain]) $ \e -> e{ref = mkRef "full-down-top" ("t" :: Text)})
        pkgRef = (actOf pkg).extension.ref
    assertBool "the opted-in package node is kept at shutdown" (isKeptAtShutdown (actOf removed).extension)
    assertBool "the kept package node is not marked" (not (isKeptAtShutdown (actOf keptPkgs).extension))
    assertBool "the plain package node is not marked" (not (isKeptAtShutdown (actOf pkg).extension))
    let cone = coneOf removed
    assertBool ("the cone holds the package: " <> show cone) (Set.member pkgRef cone)
    assertBool ("the cone holds its apt index too: " <> show cone) (Set.size cone >= 2)
    assertEqual "a kept package graph has no cone" Set.empty (coneOf keptPkgs)
    let mixed = coneOf withPlain
    assertBool "in a mixed graph the package is held back" (Set.member pkgRef mixed)
    assertBool "a non-package node of the opted-in graph is not" (not (Set.member fileRef mixed))
    assertBool "neither is the node above it" (not (Set.member (mkRef "full-down-top" ("t" :: Text)) mixed))
    assertEqual "the representative is unchanged" (Dag.representative (actOf pkg)).repDynamics (Dag.representative (actOf removed)).repDynamics

-------------------------------------------------------------------------------
-- Layer 1: cfg <- svc (held) <- db

newtype Spec = Spec {specRoot :: FilePath}
    deriving (Show, Eq, Generic)

instance FromJSON Spec
instance ToJSON Spec

type Journal = IORef [Text]

say :: Journal -> Text -> IO ()
say j t = atomicModifyIORef' j (\ls -> (ls <> [t], ()))

-- | How @db@'s @down@ behaves.
data DbDown = DbDownOk | DbDownFails | DbDownHangs | DbKept

{- | A held effect: starts, holds until cancelled, takes 100 ms to stop.
While it runs @running@ says so.
-}
held :: Journal -> IORef Bool -> Text -> [Op] -> Op
held j running name below =
    op name (deps below) $ \e ->
        e
            { ref = mkRef "full-down-held" name
            , managed = Just $ \_ -> do
                atomicModifyIORef' running (const (True, ()))
                say j ("start " <> name)
                (threadDelay maxBound >> pure ExitSuccess) `onException` do
                    say j ("stopping " <> name)
                    threadDelay 100000
                    atomicModifyIORef' running (const (False, ()))
                    say j ("stopped " <> name)
            , up = ioError (userError "a held node is not brought up by a pass")
            }

-- | A one-shot effect journaling its @up@ and @down@.
oneShot :: Journal -> Text -> IO () -> [Op] -> Op
oneShot j name downAction below =
    op name (deps below) $ \e ->
        e
            { ref = mkRef "full-down-oneshot" name
            , up = say j ("up " <> name)
            , down = say j ("down " <> name) >> downAction
            }

chain :: Journal -> IORef Bool -> DbDown -> Track' Spec
chain j running dbDown = Track $ \_ ->
    let cfg = oneShot j "cfg" (pure ()) []
        svc = held j running "svc" [cfg]
        dbAction = case dbDown of
            DbDownOk -> do
                alive <- readIORef running
                say j (if alive then "db saw svc running" else "db saw svc gone")
            DbDownFails -> ioError (userError "db down failed")
            DbDownHangs -> threadDelay 60000000 `onException` say j "db down interrupted"
            DbKept -> pure ()
        db = case dbDown of
            DbKept -> amendNode withKeptAtShutdown (oneShot j "db" dbAction [svc])
            _ -> oneShot j "db" dbAction [svc]
        -- one more one-shot on cfg, not under db: still comes down
        other = oneShot j "other" (pure ()) [cfg]
     in op "root" (deps [db, other]) id

feeding :: IO (Serve.Line -> IO (), Serve.Producer)
feeding = do
    chan <- newTChanIO
    pure (atomically . writeTChan chan, Serve.Producer (\inbox -> forever (atomically (readTChan chan >>= writeTChan inbox))))

{- | Up the chain, wait for @svc@ to run, push the given shutdown, wait for
the loop to end (at most @endWithin@ seconds). The journal and reports.
-}
runShutdown :: DbDown -> Serve.Line -> Int -> IO ([Text], [Serve.Report])
runShutdown dbDown shutdown endWithin = withTempDir $ \root -> do
    j <- newIORef []
    running <- newIORef False
    (push, producer) <- feeding
    (serveR, reports) <- capture
    done <- newEmptyMVar
    let loop =
            Serve.serveSayingEnding
                Serve.QuitRefused
                Window.noWindows
                silent
                (const (pure ()))
                []
                Nothing
                True
                (contramap Serve.attributed serveR)
                silent
                (\_ -> Right (Spec root))
                (Configure pure)
                (chain j running dbDown)
                Nothing
                [producer]
    bracket (forkIO (loop >>= putMVar done)) killThread $ \_ -> do
        push (Serve.Line (Serve.Origin "test") "up x")
        waitFor "svc held" (elem "start svc" <$> readIORef j)
        push shutdown
        ended <- timeout (endWithin * 1000000) (takeMVar done)
        when (not (isJust ended)) $ assertFailure ("the loop did not end within " <> show endWithin <> "s")
    (,) <$> readIORef j <*> reports

at :: [Text] -> Text -> Int
at ls l = maybe (error ("no " <> show l <> " in " <> show ls)) id (elemIndex l ls)

released :: [Serve.Report] -> Int
released rs = length [() | Serve.Tended (Upkeep.Released _) <- rs]

stops :: [Serve.Report] -> [(Bool, Int)]
stops rs = [(ok, n) | Serve.ConvergeStop ok n <- rs]

fullDownInOrder :: Assertion
fullDownInOrder = do
    (ls, rs) <- runShutdown DbDownOk (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 20) 30
    assertBool ("db's down saw svc running: " <> show ls) ("db saw svc running" `elem` ls)
    assertBool ("db down before svc stops: " <> show ls) (at ls "down db" < at ls "stopping svc")
    assertBool ("svc stopped before cfg's down: " <> show ls) (at ls "stopped svc" < at ls "down cfg")
    assertEqual "svc let go once" 1 (released rs)
    assertBool "every seed retired" (not (null [() | Serve.Cleared _ <- rs]))
    assertEqual ("the last pass came down whole: " <> show (stops rs)) (Just (True, 0)) (lastMay (stops rs))
    assertBool "the loop said it stopped" (not (null [() | Serve.Stopped <- rs]))

fullDownContained :: Assertion
fullDownContained = do
    (ls, rs) <- runShutdown DbDownFails (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 20) 30
    assertBool ("db's down ran: " <> show ls) ("down db" `elem` ls)
    assertBool ("cfg's down is blocked: " <> show ls) ("down cfg" `notElem` ls)
    assertBool ("svc still let go: " <> show ls) ("stopped svc" `elem` ls)
    assertEqual "svc let go once" 1 (released rs)
    assertEqual ("the pass says it failed: " <> show (stops rs)) (Just False) (fst <$> lastMay (stops rs))

fullDownCutOff :: Assertion
fullDownCutOff = do
    (ls, rs) <- runShutdown DbDownHangs (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 1) 15
    assertBool ("the hung down was interrupted: " <> show ls) ("db down interrupted" `elem` ls)
    assertBool ("cfg's down never ran: " <> show ls) ("down cfg" `notElem` ls)
    assertBool ("svc still let go: " <> show ls) ("stopped svc" `elem` ls)
    assertBool ("svc let go after the interruption: " <> show ls) (at ls "db down interrupted" < at ls "stopping svc")
    assertEqual ("the pass says it did not finish: " <> show (stops rs)) (Just False) (fst <$> lastMay (stops rs))

fullDownZero :: Assertion
fullDownZero = do
    (ls, rs) <- runShutdown DbDownOk (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 0) 30
    assertBool ("no down ran: " <> show ls) (not (any ("down " `Text.isPrefixOf`) ls))
    assertBool ("svc let go: " <> show ls) ("stopped svc" `elem` ls)
    assertBool "nothing retired" (null [() | Serve.Cleared _ <- rs])

fullDownKept :: Assertion
fullDownKept = do
    (ls, rs) <- runShutdown DbKept (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 20) 30
    assertBool ("db's down did not run: " <> show ls) ("down db" `notElem` ls)
    assertBool ("cfg, under db, kept too: " <> show ls) ("down cfg" `notElem` ls)
    assertBool ("other, not under db, came down: " <> show ls) ("down other" `elem` ls)
    assertBool ("svc, under db, still let go: " <> show ls) ("stopped svc" `elem` ls)
    assertEqual "svc let go once" 1 (released rs)
    assertEqual ("no failure: " <> show (stops rs)) (Just True) (fst <$> lastMay (stops rs))

lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay xs = Just (last xs)

waitFor :: String -> IO Bool -> IO ()
waitFor what cond = go (1000 :: Int)
  where
    go 0 = assertFailure ("timed out waiting for " <> what)
    go n = cond >>= \ok -> if ok then pure () else threadDelay 20000 >> go (n - 1)

-------------------------------------------------------------------------------
-- the role supervisor

newtype TSeed = TSeed {path :: FilePath}
    deriving (Show, Generic)

instance ParseRecord TSeed

supervisorFullDown :: Assertion
supervisorFullDown = do
    off <- standDownKeeps Nothing
    assertBool "without the flag the file stays" off
    on <- standDownKeeps (Just (FullDownFor 10))
    assertBool "with the flag the file is removed" (not on)
  where
    standDownKeeps flag = withSocketDir $ \tmp -> do
        let file = tmp </> "made"
            boot = tmp </> "boot.json"
            role =
                (defaultRole "full-down-role")
                    { roleBootDocument = boot
                    , roleListen = tmp </> "s.sock"
                    , roleDownAtShutdown = flag
                    }
            configure = Configure (\(s :: TSeed) -> pure s.path)
            program :: Track' FilePath
            program = Track (\p -> FS.filecontents (FS.FileContents p ("x" :: Text)))
        writeFile boot ("{\"salmon\": 1, \"id\": \"t\", \"seeds\": [{\"seed\": [\"--path\", " <> show file <> "]}]}")
        trigger <- newEmptyMVar
        done <- newEmptyMVar
        bracket (forkIO (superviseRoleWith [standDownProducer role (takeMVar trigger)] role silent silent [] configure program >> putMVar done ())) killThread $ \_ -> do
            waitFor "the file" (doesFileExist file)
            putMVar trigger ()
            ended <- timeout 20000000 (takeMVar done)
            assertBool "returned once asked to stand down" (isJust ended)
        doesFileExist file
