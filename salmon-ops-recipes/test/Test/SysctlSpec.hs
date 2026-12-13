{-# LANGUAGE OverloadedStrings #-}

{- | "Salmon.Builtin.Nodes.Sysctl": the read-back 'check' of 'Sysctl.set'.

Layer 0: comparing @sysctl -n@'s answer with the wanted value, the argv of
both commands, and the node's ref, help and notes, which the check left as
they were (so no declaration renders differently).

Layer 2: rootless podman, @ubuntu:24.04@ (procps @sysctl@), each container
with its own network namespace (@--network none@). The node's processes run
inside the container through 'Sysctl.setVia' (@podman exec NAME sysctl ...@);
nothing here runs @sysctl@ on the host. A default container mounts
@\/proc\/sys@ read-only: @sysctl -w@ prints "ignoring: Read-only file system"
and exits 0, so @up@ succeeds and the check then says 'Failure'. A rootless
@--privileged@ container has it writable for its own network namespace's
keys: @up@ sets @net.ipv4.ip_forward@ and @net.ipv4.ip_local_port_range@
there, the check says 'Success', and a second @run up@ skips the node.
-}
module Test.SysctlSpec (tests) where

import Control.Exception (finally)
import Control.Monad (void)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import System.CPUTime (getCPUTime)
import System.Exit (ExitCode (..))
import System.Process (CmdSpec (..), CreateProcess (..), readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..), Report (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import Salmon.Builtin.Nodes.Binary (Command (..))
import qualified Salmon.Builtin.Nodes.Sysctl as Sysctl
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)

import Test.Harness (requireExecutable, runUp, runUpCapturing)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Sysctl: set reads the value back"
        [ testGroup "Layer 0" layer0
        , testGroup "Layer 2 (rootless podman, the container's own namespaces)" layer2
        ]

forwarding :: Sysctl.Setting
forwarding = Sysctl.Setting "net.ipv4.ip_forward" "1"

portRange :: Sysctl.Setting
portRange = Sysctl.Setting "net.ipv4.ip_local_port_range" "20000 30000"

layer0 :: [TestTree]
layer0 =
    [ testCase "same value: Success, trailing newline ignored" $
        assertEqual "" Success' (shape (Sysctl.compareReadBack forwarding ExitSuccess "1\n"))
    , testCase "different value: Failure naming the key and both values" $
        case Sysctl.compareReadBack forwarding ExitSuccess "0\n" of
            Failure why -> assertEqual "" "kernel parameter net.ipv4.ip_forward is 0, wanted 1" why
            other -> assertFailure ("expected Failure, got " <> show other)
    , testCase "multi-value key: sysctl's tab matches the setting's space" $
        assertEqual "" Success' (shape (Sysctl.compareReadBack portRange ExitSuccess "20000\t30000\n"))
    , testCase "multi-value key: runs of whitespace on either side do not count" $
        assertEqual
            ""
            Success'
            (shape (Sysctl.compareReadBack (Sysctl.Setting "k" " 20000   30000 ") ExitSuccess "20000\t \t30000"))
    , testCase "multi-value key: a different field is a Failure" $
        assertEqual "" Failure' (shape (Sysctl.compareReadBack portRange ExitSuccess "20000\t30001\n"))
    , testCase "no normalisation beyond whitespace: 01 is not 1" $
        assertEqual "" Failure' (shape (Sysctl.compareReadBack forwarding ExitSuccess "01\n"))
    , testCase "empty answer (a write-only key) is a Failure" $
        assertEqual "" Failure' (shape (Sysctl.compareReadBack forwarding ExitSuccess ""))
    , testCase "sysctl -n exits non-zero (no such key): Unknown" $
        assertEqual "" Unknown' (shape (Sysctl.compareReadBack forwarding (ExitFailure 255) ""))
    , testCase "sysctl cannot be started: Unknown" $ do
        let nowhere p = p{cmdspec = RawCommand "/nonexistent/salmon-test-no-sysctl" []}
        res <- Sysctl.checkSetting nowhere forwarding
        assertEqual "" Unknown' (shape res)
    , testCase "argv: sysctl -w KEY=VALUE (unchanged), sysctl -n KEY" $ do
        assertEqual
            "write"
            (RawCommand "sysctl" ["-w", "net.ipv4.ip_local_port_range=20000 30000"])
            (cmdspec (prepare Sysctl.sysctlcommand (Sysctl.Set portRange)))
        assertEqual "read" (RawCommand "sysctl" ["-n", "net.ipv4.ip_forward"]) (cmdspec (Sysctl.readCommand "net.ipv4.ip_forward"))
    , testCase "node: shorthand, ref, help and notes as before the check" $ do
        let ext = theNode (Sysctl.set silent ignoreTrack forwarding)
        assertEqual "ref" (mkRef "sysctl-set" ("net.ipv4.ip_forward" :: Text.Text)) ext.ref
        assertEqual "help" "sets kernel parameter net.ipv4.ip_forward = 1" ext.help
        assertEqual "notes" [] ext.notes
    , testCase "setVia: the wrapper changes neither ref, help nor notes" $ do
        let a = theNode (Sysctl.set silent ignoreTrack portRange)
            b = theNode (Sysctl.setVia (inContainer "x") silent ignoreTrack portRange)
        assertEqual "ref" a.ref b.ref
        assertEqual "help" a.help b.help
        assertEqual "notes" a.notes b.notes
    ]

-- 'CheckResult' has no 'Eq' (a 'Failure' carries text the tests compare separately).
data Shape = Success' | Failure' | Unknown' | Other' String deriving (Eq, Show)

shape :: CheckResult -> Shape
shape r = case r of
    Success -> Success'
    Failure _ -> Failure'
    Unknown -> Unknown'
    other -> Other' (show other)

theNode :: Op -> Extension
theNode o = case [a.extension | a <- Map.elems (Dag.dagNodes dag), a.shorthand == "sysctl-set"] of
    [e] -> e
    es -> error ("expected one sysctl-set node, got " <> show (length es))
  where
    dag = Dag.foldDag Dag.sameRepresentative (evalDeps o)

-------------------------------------------------------------------------------
-- Layer 2

image :: String
image = "docker.io/library/ubuntu:24.04"

-- | Forward a process into the container: @podman exec -i NAME EXE ARGS@.
inContainer :: String -> CreateProcess -> CreateProcess
inContainer name p = case cmdspec p of
    RawCommand exe args -> p{cmdspec = RawCommand "podman" (["exec", "-i", name, exe] <> args)}
    ShellCommand _ -> error "inContainer: a shell command"

podman :: [String] -> IO (ExitCode, String, String)
podman args = readProcessWithExitCode "podman" args ""

-- | A container of this test's own, removed by its exact name afterwards.
withSysctlContainer :: String -> [String] -> (String -> IO a) -> IO a
withSysctlContainer tag extra act = do
    t <- getCPUTime
    let name = "salmon-sysctl-l2-" <> tag <> "-" <> show t
    (code, _, err) <-
        podman (["run", "-d", "--rm", "--name", name, "--network", "none"] <> extra <> [image, "sleep", "600"])
    case code of
        ExitSuccess -> act name `finally` void (podman ["rm", "-f", "-t", "0", name])
        _ -> do
            void (podman ["rm", "-f", "-t", "0", name])
            assertFailure ("podman run " <> name <> ": " <> err)

readInside :: String -> String -> IO String
readInside name key = do
    (code, out, err) <- podman ["exec", "-i", name, "sysctl", "-n", key]
    assertEqual ("sysctl -n " <> key <> ": " <> err) ExitSuccess code
    pure (unwords (words out))

ensureImage :: IO ()
ensureImage = do
    (code, _, _) <- podman ["image", "exists", image]
    case code of
        ExitSuccess -> pure ()
        _ -> do
            (pulled, _, err) <- podman ["pull", "--quiet", image]
            assertEqual ("pull " <> image <> ": " <> err) ExitSuccess pulled

layer2 :: [TestTree]
layer2 =
    [ testCase "read-only /proc/sys: up succeeds, the value is unchanged, the check says Failure" $
        requireExecutable "podman" $ do
            ensureImage
            withSysctlContainer "ro" [] $ \name -> do
                let node = Sysctl.setVia (inContainer name) silent ignoreTrack forwarding
                before <- readInside name "net.ipv4.ip_forward"
                assertEqual "the namespace starts with forwarding off" "0" before
                ok <- runUp node
                assertBool "up reports success: sysctl -w exits 0 having ignored the key" ok
                after <- readInside name "net.ipv4.ip_forward"
                assertEqual "the value did not change" "0" after
                res <- Sysctl.checkSetting (inContainer name) forwarding
                case res of
                    Failure why -> assertEqual "" "kernel parameter net.ipv4.ip_forward is 0, wanted 1" why
                    other -> assertFailure ("expected Failure, got " <> show other)
                missing <- Sysctl.checkSetting (inContainer name) (Sysctl.Setting "net.salmon.no_such_key" "1")
                assertEqual "a key sysctl cannot read is Unknown" Unknown' (shape missing)
    , testCase "writable namespaced keys: up sets them, the check says Success, a second run up skips" $
        requireExecutable "podman" $ do
            ensureImage
            withSysctlContainer "rw" ["--privileged"] $ \name -> do
                let wrap = inContainer name
                    nodeFor s = Sysctl.setVia wrap silent ignoreTrack s
                firstLook <- Sysctl.checkSetting wrap forwarding
                assertEqual "before up" Failure' (shape firstLook)
                mapM_ (\s -> runUp (nodeFor s) >>= assertBool ("up " <> show s)) [forwarding, portRange]
                fwd <- readInside name "net.ipv4.ip_forward"
                assertEqual "forwarding set in the container's netns" "1" fwd
                range <- readInside name "net.ipv4.ip_local_port_range"
                assertEqual "port range set" "20000 30000" range
                mapM_
                    (\s -> Sysctl.checkSetting wrap s >>= assertEqual ("check " <> show s) Success' . shape)
                    [forwarding, portRange]
                reports <- runUpCapturing (nodeFor portRange)
                assertEqual "skipped" ["sysctl-set"] [a.shorthand | Skip a <- reports]
                assertEqual "not applied" [] [a.shorthand | Eval a <- reports]
    ]
