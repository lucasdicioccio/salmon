{-# LANGUAGE OverloadedStrings #-}

{- | "Salmon.Builtin.Nodes.Bwrap": the bwrap argv and the two wrappers.

Layer 0: the rendered options of the default and of a full config, pinned;
'Bwrap.wrapStart' and the @ExecStart=@ line systemd is given; what
'Bwrap.runSandboxed' does to a 'CreateProcess'; the dependencies of
'Bwrap.withSandboxedBinary''s node. QuickCheck: the options parse back to the
config (an independent parser below, so every field shows in the argv and
none is mistaken for another), the command follows @--@ untouched, and a
wrapped process keeps its working directory and environment.

Layer 2 (needs @bwrap@ on @PATH@, skipped loudly otherwise): real sandboxed
commands through 'Binary.untrackedExecOutput': output, the read-only root, a
read-write bind, the UTS and network namespaces, a shell command, and a
failing exit code surfacing as 'Binary.CommandFailed'. Then a wrapped
@ExecStart=@ under the user's own systemd manager (skipped loudly without
one): the service runs, inside its own hostname, and writes only where it was
bound.
-}
module Test.BwrapSpec (tests, userTests) where

import Control.Exception (bracket, try)
import Control.Monad (forM_, void)
import qualified Data.ByteString.Char8 as C8
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import Numeric (showHex)
import System.Directory (XdgDirectory (XdgConfig), doesDirectoryExist, doesFileExist, findExecutable, getXdgDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, readFile', stderr)
import System.Posix.Process (getProcessID)
import System.Posix.User (getRealUserID)
import System.Process (CmdSpec (..), CreateProcess (..), proc, readProcessWithExitCode, shell)
import Test.QuickCheck (Arbitrary (..), Gen, elements, forAll, listOf, oneof, suchThat, (===))
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Command (..))
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Bwrap (Access (..), BindMount (..), BwrapConfig (..), Root (..), Uts (..))
import qualified Salmon.Builtin.Nodes.Bwrap as Bwrap
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)

import Test.Harness (requireExecutable, runDown, runUp, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Bwrap"
        [ testGroup "Layer 0" layer0
        , testGroup "properties" properties
        , testGroup "Layer 2 (a real bwrap)" layer2
        ]

-- | With the other specs that use the user's systemd manager, one at a time.
userTests :: TestTree
userTests = sequentialTestGroup "Salmon.Builtin.Nodes.Bwrap.wrapStart (user scope, Layer 2)" AllFinish [userService]

-------------------------------------------------------------------------------

full :: BwrapConfig
full =
    BwrapConfig
        { bwrap_root = RootReadOnly
        , bwrap_dev = True
        , bwrap_proc = True
        , bwrap_tmpfs = ["/tmp", "/run"]
        , bwrap_binds = [BindMount "/srv/app" "/srv/app" ReadOnly, BindMount "/var/lib/app" "/data" ReadWrite]
        , bwrap_unshare_net = True
        , bwrap_unshare_pid = True
        , bwrap_unshare_ipc = True
        , bwrap_unshare_cgroup = True
        , bwrap_uts = OwnUts (Just "box")
        , bwrap_die_with_parent = True
        , bwrap_new_session = True
        }

layer0 :: [TestTree]
layer0 =
    [ testCase "the default config" $
        assertEqual
            ""
            ["--ro-bind", "/", "/", "--dev", "/dev", "--proc", "/proc", "--die-with-parent", "--new-session"]
            (Bwrap.bwrapArgs Bwrap.defaultBwrapConfig)
    , testCase "every option, in mount order then namespaces" $
        assertEqual
            ""
            [ "--ro-bind", "/", "/"
            , "--dev", "/dev"
            , "--proc", "/proc"
            , "--tmpfs", "/tmp"
            , "--tmpfs", "/run"
            , "--ro-bind", "/srv/app", "/srv/app"
            , "--bind", "/var/lib/app", "/data"
            , "--unshare-net"
            , "--unshare-pid"
            , "--unshare-ipc"
            , "--unshare-cgroup"
            , "--unshare-uts", "--hostname", "box"
            , "--die-with-parent"
            , "--new-session"
            ]
            (Bwrap.bwrapArgs full)
    , testCase "nothing at all renders nothing" $
        assertEqual "" [] (Bwrap.bwrapArgs nothing)
    , testCase "an own UTS namespace without a hostname" $
        assertEqual "" ["--unshare-uts"] (Bwrap.bwrapArgs nothing{bwrap_uts = OwnUts Nothing})
    , testCase "wrapStart: bwrap runs the start's path and arguments after --" $ do
        let s = Bwrap.wrapStart Bwrap.bwrapExecutable Bwrap.defaultBwrapConfig (Systemd.Start "/usr/sbin/pgbouncer" ["/etc/pgbouncer/a.ini"])
        assertEqual "path" "/usr/bin/bwrap" s.start_path
        assertEqual
            "args"
            (Bwrap.bwrapArgs Bwrap.defaultBwrapConfig <> ["--", "/usr/sbin/pgbouncer", "/etc/pgbouncer/a.ini"])
            s.start_args
    , testCase "the ExecStart= line of a wrapped service" $ do
        let svc = Systemd.Service Systemd.Simple "app" "app" "0022" (Bwrap.wrapStart Bwrap.bwrapExecutable full (Systemd.Start "/bin/sh" ["-c", "echo a b"])) Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
            execStart = [l | l <- Text.lines (Systemd.render_service Systemd.System svc), "ExecStart=" `Text.isPrefixOf` l]
        assertEqual
            ""
            [ "ExecStart=/usr/bin/bwrap --ro-bind / / --dev /dev --proc /proc --tmpfs /tmp --tmpfs /run --ro-bind /srv/app /srv/app --bind /var/lib/app /data --unshare-net --unshare-pid --unshare-ipc --unshare-cgroup --unshare-uts --hostname box --die-with-parent --new-session -- /bin/sh -c \"echo a b\""
            ]
            execStart
    , testCase "runSandboxed: a raw command runs under bwrap from PATH, the rest kept" $ do
        let p = (Bwrap.runSandboxed Bwrap.defaultBwrapConfig echo).prepare "hi"
        assertEqual "cmdspec" (RawCommand "bwrap" (map Text.unpack (Bwrap.bwrapArgs Bwrap.defaultBwrapConfig) <> ["--", "echo", "hi"])) p.cmdspec
        assertEqual "cwd" (Just "/srv") p.cwd
        assertEqual "env" (Just [("A", "1")]) p.env
    , testCase "runSandboxed: a shell command is /bin/sh -c inside the sandbox" $ do
        let p = Bwrap.sandboxCreateProcess "bwrap" nothing (shell "echo $HOME")
        assertEqual "" (RawCommand "bwrap" ["--", "/bin/sh", "-c", "echo $HOME"]) p.cmdspec
    , testCase "withSandboxedBinary: the node depends on the wrapped binary and on bwrap" $ do
        let installs :: Text -> Track' a
            installs name = Track (\_ -> op "install" nodeps (\a -> a{ref = mkRef "install" name}))
            node = Bwrap.withSandboxedBinary (installs "bwrap") Bwrap.defaultBwrapConfig (installs "echo") echo "hi" $ \_ ->
                op "user" nodeps (\a -> a{ref = mkRef "user" ("x" :: Text)})
            preds = mapMaybe refOf (toList (runIdentity node.predecessors))
        assertEqual "the node" (Just (mkRef "user" ("x" :: Text))) (refOf node)
        assertEqual "its predecessors" [mkRef "install" ("echo" :: Text), mkRef "install" ("bwrap" :: Text)] preds
    ]
  where
    refOf :: Op -> Maybe Ref
    refOf o = (\a -> (a.extension :: Extension).ref) <$> opAct o
    echo :: Command "echo" Text
    echo = Command (\t -> (proc "echo" [Text.unpack t]){cwd = Just "/srv", env = Just [("A", "1")]})

nothing :: BwrapConfig
nothing =
    BwrapConfig NoRoot False False [] [] False False False False SharedUts False False

-------------------------------------------------------------------------------

{- | bwrap's options read back into a config, independently of 'bwrapArgs':
expects the order bwrapArgs documents and rejects anything left over.
-}
parseArgs :: [Text] -> Maybe BwrapConfig
parseArgs xs0 =
    let (root, xs1) = case xs0 of
            ("--ro-bind" : "/" : "/" : rest) -> (RootReadOnly, rest)
            rest -> (NoRoot, rest)
        (dev, xs2) = takeFlag ["--dev", "/dev"] xs1
        (procfs, xs3) = takeFlag ["--proc", "/proc"] xs2
        (tmpfs, xs4) = tmpfses xs3
        (binds, xs5) = bindsOf xs4
        (net, xs6) = takeFlag ["--unshare-net"] xs5
        (pid, xs7) = takeFlag ["--unshare-pid"] xs6
        (ipc, xs8) = takeFlag ["--unshare-ipc"] xs7
        (cg, xs9) = takeFlag ["--unshare-cgroup"] xs8
        (uts, xs10) = case xs9 of
            ("--unshare-uts" : "--hostname" : h : rest) -> (OwnUts (Just h), rest)
            ("--unshare-uts" : rest) -> (OwnUts Nothing, rest)
            rest -> (SharedUts, rest)
        (die, xs11) = takeFlag ["--die-with-parent"] xs10
        (sess, xs12) = takeFlag ["--new-session"] xs11
     in if null xs12
            then Just (BwrapConfig root dev procfs tmpfs binds net pid ipc cg uts die sess)
            else Nothing
  where
    takeFlag f xs
        | take (length f) xs == f = (True, drop (length f) xs)
        | otherwise = (False, xs)
    tmpfses ("--tmpfs" : p : rest) = let (ps, r) = tmpfses rest in (Text.unpack p : ps, r)
    tmpfses rest = ([], rest)
    bindsOf (verb : h : g : rest)
        | Just a <- accessOf verb =
            let (bs, r) = bindsOf rest in (BindMount (Text.unpack h) (Text.unpack g) a : bs, r)
    bindsOf rest = ([], rest)
    accessOf "--ro-bind" = Just ReadOnly
    accessOf "--bind" = Just ReadWrite
    accessOf _ = Nothing

-- | Paths and hostnames, including ones that look like bwrap's own words.
genWord :: Gen String
genWord = oneof [elements ["/", "/tmp", "/srv/a b", "--", "--bind", "--unshare-net", "box", "/dev"], ('/' :) <$> listOf (elements "abc-_ /.")]

{- | A bind mount, except @--ro-bind / /@: that one is 'RootReadOnly' itself,
the same argv and the same mount, so no parser can tell the two apart.
-}
genBind :: Gen BindMount
genBind = (BindMount <$> genWord <*> genWord <*> elements [ReadOnly, ReadWrite]) `suchThat` (/= BindMount "/" "/" ReadOnly)

instance Arbitrary BwrapConfig where
    arbitrary =
        BwrapConfig
            <$> elements [RootReadOnly, NoRoot]
            <*> arbitrary
            <*> arbitrary
            <*> listOf genWord
            <*> listOf genBind
            <*> arbitrary
            <*> arbitrary
            <*> arbitrary
            <*> arbitrary
            <*> oneof [pure SharedUts, pure (OwnUts Nothing), OwnUts . Just . Text.pack <$> genWord]
            <*> arbitrary
            <*> arbitrary

properties :: [TestTree]
properties =
    [ testProperty "bwrapArgs parses back to the config" $ \cfg ->
        parseArgs (Bwrap.bwrapArgs cfg) === Just cfg
    , testProperty "wrapStart: the given bwrap, the options, --, then the start untouched" $
        forAll ((,,) <$> arbitrary <*> genWord <*> listOf (Text.pack <$> genWord)) $ \(cfg, path, args) ->
            let s = Bwrap.wrapStart "/opt/bwrap" cfg (Systemd.Start path args)
             in (s.start_path, s.start_args) === ("/opt/bwrap", Bwrap.bwrapArgs cfg <> ["--", Text.pack path] <> args)
    , testProperty "sandboxCreateProcess keeps the working directory and environment, wraps the argv" $
        forAll ((,,,) <$> arbitrary <*> genWord <*> listOf genWord <*> arbitrary) $ \(cfg, path, args, (d, e)) ->
            let before = (proc path args){cwd = d, env = e}
                after = Bwrap.sandboxCreateProcess "bwrap" cfg before
             in (after.cmdspec, after.cwd, after.env)
                    === (RawCommand "bwrap" (map Text.unpack (Bwrap.bwrapArgs cfg) <> ["--", path] <> args), d, e)
    ]

-------------------------------------------------------------------------------

sh :: Command "sh" String
sh = Command (\script -> proc "sh" ["-c", script])

-- | Runs a script in the sandbox; its stdout.
sandboxed :: BwrapConfig -> String -> IO String
sandboxed cfg script = C8.unpack <$> Binary.untrackedExecOutput (Bwrap.runSandboxed cfg sh) script "" silent

layer2 :: [TestTree]
layer2 =
    [ testCase "a command runs and its output comes back" $ requireExecutable "bwrap" $ do
        out <- sandboxed Bwrap.defaultBwrapConfig "echo hi"
        assertEqual "" "hi\n" out
    , testCase "a shell command runs as /bin/sh -c inside" $ requireExecutable "bwrap" $ do
        out <- C8.unpack <$> Binary.untrackedExecOutput (Bwrap.runSandboxed Bwrap.defaultBwrapConfig (Command shell :: Command "sh" String)) "echo shell-ok" "" silent
        assertEqual "" "shell-ok\n" out
    , testCase "the root is read-only; a read-write bind is written through to the host" $ requireExecutable "bwrap" $ withTempDir $ \dir -> do
        r <- try (sandboxed Bwrap.defaultBwrapConfig ("echo x > " <> dir <> "/denied"))
        case r of
            Left (Binary.CommandFailed{}) -> pure ()
            Right _ -> assertFailure "writing under a read-only root succeeded"
        assertBool "a file appeared on the host" . not =<< doesFileExist (dir </> "denied")
        let cfg = Bwrap.defaultBwrapConfig{bwrap_binds = [BindMount dir dir ReadWrite]}
        void (sandboxed cfg ("echo through > " <> dir <> "/allowed"))
        assertEqual "" "through\n" =<< readFile' (dir </> "allowed")
    , testCase "a read-only bind cannot be written" $ requireExecutable "bwrap" $ withTempDir $ \dir -> do
        let cfg = Bwrap.defaultBwrapConfig{bwrap_root = RootReadOnly, bwrap_tmpfs = ["/tmp"], bwrap_binds = [BindMount dir "/tmp/ro" ReadOnly]}
        out <- sandboxed cfg "echo x > /tmp/ro/f 2>/dev/null && echo wrote || echo refused; echo y > /tmp/tmpfs-ok && echo tmpfs"
        assertEqual "" "refused\ntmpfs\n" out
    , testCase "an own UTS namespace has its own hostname" $ requireExecutable "bwrap" $ do
        out <- sandboxed Bwrap.defaultBwrapConfig{bwrap_uts = OwnUts (Just "salmon-box")} "cat /proc/sys/kernel/hostname"
        assertEqual "" "salmon-box\n" out
    , testCase "an own network namespace has loopback only" $ requireExecutable "bwrap" $ do
        out <- sandboxed Bwrap.defaultBwrapConfig{bwrap_unshare_net = True} "tail -n +3 /proc/net/dev | cut -d: -f1 | tr -d ' '"
        assertEqual "" "lo\n" out
    , testCase "an own pid namespace: the command is pid 1's child or pid 1" $ requireExecutable "bwrap" $ do
        out <- sandboxed Bwrap.defaultBwrapConfig{bwrap_unshare_pid = True} "echo $$"
        assertBool ("pid " <> out) (read out <= (2 :: Int))
    , testCase "a failing command throws CommandFailed with its exit code" $ requireExecutable "bwrap" $ do
        r <- try (sandboxed Bwrap.defaultBwrapConfig "exit 3")
        case r of
            Left (Binary.CommandFailed _ code _ _) -> assertEqual "" 3 code
            Right out -> assertFailure ("exit 3 succeeded: " <> out)
    ]

-------------------------------------------------------------------------------

{- | A user-scope service whose @ExecStart=@ is wrapped: it records its
hostname in the one directory it may write and sleeps. Up, it is active and
the file says the sandbox's hostname; down, it is gone.
-}
userService :: TestTree
userService = testCase "a wrapped ExecStart= runs under systemd --user, sandboxed" $ withUserUnits $ \unitDir -> do
    found <- findExecutable "bwrap"
    case found of
        Nothing -> hPutStrLn stderr "SKIPPED: `bwrap` not found on PATH; the wrapped service was not run"
        Just bwrap -> withTempDir $ \dir -> withFreshName unitDir $ \name -> do
            let sandbox = Bwrap.defaultBwrapConfig{bwrap_uts = OwnUts (Just "salmon-unit"), bwrap_binds = [BindMount dir dir ReadWrite]}
                start = Bwrap.wrapStart bwrap sandbox (Systemd.Start "/bin/sh" ["-c", Text.pack ("cd " <> dir <> " && cat /proc/sys/kernel/hostname > hostname.tmp && touch /etc/salmon-bwrap-test 2>denied; mv hostname.tmp hostname; exec sleep infinity")])
                svc = Systemd.Service Systemd.Simple "" "" "0022" start Systemd.OnFailure Systemd.Process "/" Systemd.noHardening
                cfg = Systemd.Config Systemd.User unitDir name (Systemd.Unit "bwrap test" "default.target") svc (Systemd.Install "default.target")
                node = Systemd.systemdService silent ignoreTrack ignoreTrack cfg
            assertBool "up failed" =<< runUp node
            waitFor (doesFileExist (dir </> "hostname"))
            assertEqual "ActiveState" "active" =<< showProperty name "ActiveState"
            assertEqual "the service's hostname" "salmon-unit\n" =<< readFile' (dir </> "hostname")
            denied <- readFile' (dir </> "denied")
            assertBool ("writing /etc was not refused: " <> show denied) ("Read-only file system" `Text.isInfixOf` Text.pack denied)
            assertBool "down failed" =<< runDown node
            assertBool "still active after down" . (/= "active") =<< showProperty name "ActiveState"
  where
    waitFor :: IO Bool -> IO ()
    waitFor cond = go (50 :: Int)
      where
        go 0 = pure ()
        go n = cond >>= \ok -> if ok then pure () else readProcessWithExitCode "sleep" ["0.1"] "" >> go (n - 1)

showProperty :: Text -> String -> IO Text
showProperty target property = do
    (_, out, _) <- readProcessWithExitCode "systemctl" ["--user", "show", Text.unpack target, "--property=" <> property, "--value"] ""
    pure (Text.strip (Text.pack out))

-- | As in "Test.SystemdSpec": the user's unit directory, or a loud skip.
withUserUnits :: (FilePath -> IO ()) -> IO ()
withUserUnits act = do
    uid <- getRealUserID
    (managerCode, managerOut, _) <- readProcessWithExitCode "systemctl" ["--user", "is-system-running"] ""
    let manager = managerCode == ExitSuccess || Text.strip (Text.pack managerOut) `elem` ["degraded", "starting"]
    dir <- getXdgDirectory XdgConfig ("systemd" </> "user")
    present <- doesDirectoryExist dir
    case () of
        _
            | uid == 0 -> skip "running as root; this test is the user-scope one"
            | not manager -> skip "no `systemd --user` manager is answering"
            | not present -> skip (dir <> " does not exist")
            | otherwise -> act dir
  where
    skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; a bwrap-wrapped ExecStart= was not run under a real systemd")

-- | A service name nothing real has, and a cleanup by that name that does not trust the node's own @down@.
withFreshName :: FilePath -> (Text -> IO a) -> IO a
withFreshName unitDir = bracket fresh cleanup
  where
    fresh = do
        now <- getPOSIXTime
        pid <- getProcessID
        pure (Text.pack ("salmon-bwrap-test-" <> showHex (floor (now * 1000000) :: Integer) "" <> "-" <> show pid <> ".service"))
    cleanup n = do
        let quiet cmd args = void (readProcessWithExitCode cmd args "")
        quiet "systemctl" ["--user", "disable", "--now", Text.unpack n]
        forM_ [unitDir </> Text.unpack n, unitDir </> "default.target.wants" </> Text.unpack n] $ \p ->
            void (try (removeFile p) :: IO (Either IOError ()))
        quiet "systemctl" ["--user", "daemon-reload"]
        quiet "systemctl" ["--user", "reset-failed", Text.unpack n]
