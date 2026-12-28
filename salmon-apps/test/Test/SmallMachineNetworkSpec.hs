{- | Layer 2: @salmon-machine config network@ on an ordinary Linux machine, for
real: the binary changes the interfaces of a network namespace of the test's
own, as root of a user namespace. No root, no container, nothing of the
machine's own network. In the throwaway machines of @scripts\/remote-build.sh
--vm@ this is a Debian.

What the nodes decide is "Test.NetInterfaceSpec" (salmon-ops-recipes); the
machine they were made for is "Test.SmallMachineVmSpec".
-}
module Test.SmallMachineNetworkSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (finally)
import Control.Monad (unless, void)
import Data.List (isInfixOf)
import Data.Maybe (isNothing)
import GHC.Clock (getMonotonicTime)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.IO (BufferMode (LineBuffering), hClose, hGetContents, hGetLine, hPutStrLn, hSetBuffering, stderr)
import System.Process (CreateProcess (std_err, std_in, std_out), StdStream (..), getPid, proc, readProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
    sequentialTestGroup
        "salmon-machine config network (Layer 2, a network namespace)"
        AllFinish
        [ testCase "up, up again, down: only what it added goes" (inside basics)
        , testCase "an interface in use by somebody is left alone, unless taken over" (inside careful)
        , testCase "the address and route one is logged in through are not removed" (inside login)
        , testCase "an address goes, and the others of its network and the route stay" (inside others)
        , testCase "found by hardware address; a missing one is an error, a late one is waited for" (inside finding)
        , testCase "under serve, what disappears comes back" (inside' serving)
        ]

-- | Runs a command in the namespace.
type Run = [String] -> IO (ExitCode, String, String)

inside :: (Run -> Assertion) -> Assertion
inside = inside' . const

-- | Also with the process itself, for one that is to be talked to.
inside' :: (([String] -> CreateProcess) -> Run -> Assertion) -> Assertion
inside' act = do
    missing <- filterM' (fmap isNothing . findExecutable) ["unshare", "nsenter", "ip", "salmon-machine"]
    case missing of
        m : _ -> skip ("no " <> m <> " on PATH")
        [] -> do
            (code, _, err) <- readProcessWithExitCode "unshare" (namespaces <> ["ip", "link", "add", "lab0", "type", "dummy"]) ""
            if code /= ExitSuccess
                then skip ("no network namespace with a dummy interface here: " <> takeWhile (/= '\n') err)
                else withCreateProcess (proc "unshare" (namespaces <> ["sh", "-c", "echo ready; exec sleep 900"])){std_out = CreatePipe, std_in = NoStream} $ \_ out _ ph -> do
                    maybe (assertFailure "no output") (void . hGetLine) out
                    pid <- getPid ph >>= maybe (assertFailure "it ended") (pure . show)
                    let entering argv = ["-t", pid, "-U", "-n", "--preserve-credentials"] <> argv
                        run argv = readProcessWithExitCode "nsenter" (entering argv) ""
                    act (proc "nsenter" . entering) run `finally` (terminateProcess ph >> waitForProcess ph)
  where
    skip why = hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
    namespaces = ["--user", "--map-root-user", "--net"]
    filterM' p = fmap concat . mapM (\x -> (\yes -> [x | yes]) <$> p x)

ok :: Run -> [String] -> IO String
ok run argv = do
    (code, out, err) <- run argv
    unless (code == ExitSuccess) $ assertFailure (unwords argv <> ": " <> show code <> "\n" <> out <> err)
    pure out

-- | @run up@ or @run down@ of a network declared so; whether it worked, and what it said.
salmon :: Run -> String -> [String] -> IO (Bool, String)
salmon = salmonWith []

salmonWith :: [String] -> Run -> String -> [String] -> IO (Bool, String)
salmonWith env run way options = do
    (code, directive, err) <- readProcessWithExitCode "salmon-machine" (["config", "network"] <> options) ""
    assertEqual ("config: " <> err) ExitSuccess code
    (code', out, err') <- run (["env"] <> env <> ["sh", "-c", "printf %s \"$1\" | salmon-machine run \"$2\"", "sh", directive, way])
    pure (code' == ExitSuccess && not ("ailed" `isInfixOf` (out <> err')), out <> err')

works, fails :: (Bool, String) -> IO String
works (yes, said) = assertBool said yes >> pure said
fails (yes, said) = assertBool ("it worked:\n" <> said) (not yes) >> pure said

lab :: Run -> IO ()
lab run = void (ok run ["ip", "link", "add", "lab0", "type", "dummy"])

has :: Run -> String -> IO Bool
has run address = (address `isInfixOf`) <$> ok run ["ip", "-4", "address", "show", "dev", "lab0"]

route :: Run -> IO String
route run = ok run ["ip", "route", "show", "default"]

basics :: Run -> Assertion
basics run = do
    lab run
    let options = ["--interface", "lab0", "--address", "10.9.0.2/24", "--gateway", "10.9.0.1", "--mtu", "1400"]
    said <- salmon run "up" options >>= works
    assertBool ("says what it did: " <> said) ("adding 10.9.0.2/24" `isInfixOf` said)
    l <- ok run ["ip", "link", "show", "dev", "lab0"]
    assertBool l (all (`isInfixOf` l) ["UP", "mtu 1400"])
    has run "10.9.0.2/24" >>= assertBool "the address"
    r <- route run
    assertBool r (all (`isInfixOf` r) ["via 10.9.0.1", "dev lab0", "proto 83"])
    again <- salmon run "up" options >>= works
    assertBool ("twice is once: " <> again) (not ("Changed" `isInfixOf` again))
    -- somebody's, beside
    _ <- ok run ["ip", "address", "add", "192.0.2.7/24", "dev", "lab0"]
    _ <- salmon run "down" options >>= works
    has run "10.9.0.2" >>= assertBool "its address is gone" . not
    has run "192.0.2.7/24" >>= assertBool "somebody's is not"
    route run >>= assertEqual "its route is gone" ""
    void (salmon run "down" options >>= works)

careful :: Run -> Assertion
careful run = do
    lab run
    mapM_ (ok run) [["ip", "address", "add", "192.0.2.7/24", "dev", "lab0"], ["ip", "link", "set", "lab0", "up"], ["ip", "route", "add", "default", "via", "192.0.2.1", "metric", "100"]]
    let options = ["--interface", "lab0", "--address", "10.9.0.2/24", "--gateway", "10.9.0.1", "--mtu", "1400"]
        state = (,) <$> ok run ["ip", "address", "show", "dev", "lab0"] <*> route run
    before <- state
    said <- salmon run "up" options >>= fails
    assertBool ("says why: " <> said) ("192.0.2.7/24" `isInfixOf` said && "TakeOver" `isInfixOf` said)
    state >>= assertEqual "as it was" before
    -- the route alone, on an interface that nobody uses
    _ <- ok run ["ip", "link", "add", "lab1", "type", "dummy"]
    routeSaid <- salmon run "up" ["--interface", "lab1", "--address", "10.9.0.2/24", "--gateway", "10.9.0.1"] >>= fails
    assertBool routeSaid ("192.0.2.1, metric 100" `isInfixOf` routeSaid)
    _ <- ok run ["ip", "link", "delete", "lab1"]
    _ <- salmon run "up" (options <> ["--take-over"]) >>= works
    has run "10.9.0.2/24" >>= assertBool "taken over"
    has run "192.0.2.7/24" >>= assertBool "theirs is still there"
    _ <- salmon run "down" (options <> ["--take-over"]) >>= works
    has run "10.9.0.2" >>= assertBool "gone" . not
    has run "192.0.2.7/24" >>= assertBool "theirs still"
    r <- route run
    assertBool r ("192.0.2.1" `isInfixOf` r)

login :: Run -> Assertion
login run = do
    lab run
    let options = ["--interface", "lab0", "--address", "10.9.0.2/24", "--gateway", "10.9.0.1"]
        through a = ["SSH_CONNECTION=192.0.2.9 50000 " <> a <> " 22"]
    _ <- salmon run "up" options >>= works
    said <- salmonWith (through "10.9.0.2") run "down" options >>= fails
    assertBool said ("logged in" `isInfixOf` said)
    has run "10.9.0.2/24" >>= assertBool "the address stays"
    route run >>= assertBool "the route stays" . ("10.9.0.1" `isInfixOf`)
    _ <- salmonWith (through "10.7.7.7") run "down" options >>= works
    has run "10.9.0.2" >>= assertBool "through another address it goes" . not

others :: Run -> Assertion
others run = do
    lab run
    let on as = ["--interface", "lab0"] <> concat [["--address", a] | a <- as]
        all' = on ["10.9.0.2/24", "10.9.0.3/24"] <> ["--gateway", "10.9.0.1"]
        promote = "/proc/sys/net/ipv4/conf/lab0/promote_secondaries"
    _ <- salmon run "up" all' >>= works
    -- the kernel's own default; systemd changes it on many a Debian
    _ <- ok run ["sh", "-c", "echo 0 > " <> promote]
    _ <- ok run ["ip", "address", "delete", "10.9.0.2/24", "dev", "lab0"]
    has run "10.9.0.3" >>= assertBool "without care both go" . not
    _ <- salmon run "up" all' >>= works
    _ <- salmon run "down" (on ["10.9.0.2/24"]) >>= works
    has run "10.9.0.2/24" >>= assertBool "the first is gone" . not
    has run "10.9.0.3/24" >>= assertBool "the other stays"
    route run >>= assertBool "and the route" . ("10.9.0.1" `isInfixOf`)
    ok run ["cat", promote] >>= assertEqual "the setting is what it was" "0\n"

finding :: Run -> Assertion
finding run = do
    _ <- ok run ["ip", "link", "add", "lab0", "address", "02:00:00:00:00:07", "type", "dummy"]
    _ <- salmon run "up" ["--hardware-address", "02:00:00:00:00:07", "--address", "10.9.0.2/24"] >>= works
    has run "10.9.0.2/24" >>= assertBool "by hardware address"
    said <- salmon run "up" ["--interface", "lab7", "--address", "10.9.1.2/24", "--wait-ms", "300"] >>= fails
    assertBool said (all (`isInfixOf` said) ["no interface lab7", "lab0 (02:00:00:00:00:07)", "waited 300 ms"])
    late <- forkIO (threadDelay 1500000 >> void (run ["ip", "link", "add", "lab8", "type", "dummy"]))
    waited <- salmon run "up" ["--interface", "lab8", "--address", "10.9.2.2/24"] `finally` killThread late
    _ <- works waited
    out <- ok run ["ip", "-4", "address", "show", "dev", "lab8"]
    assertBool out ("10.9.2.2/24" `isInfixOf` out)

{- | The loop looks at a node that is well less and less often, at least once a
minute.
-}
serving :: ([String] -> CreateProcess) -> Run -> Assertion
serving enter run = do
    lab run
    withCreateProcess (enter ["salmon-machine", "run", "serve"]){std_in = CreatePipe, std_out = CreatePipe, std_err = Inherit} $ \input out _ ph -> do
        i <- maybe (assertFailure "no input") pure input
        o <- maybe (assertFailure "no output") pure out
        hSetBuffering i LineBuffering
        hPutStrLn i "up network --interface lab0 --address 10.9.0.2/24 --gateway 10.9.0.1"
        reader <- forkIO (hGetContents o >>= \t -> length t `seq` pure ())
        flip finally (terminateProcess ph >> timeout 10000000 (waitForProcess ph) >> killThread reader >> hClose i) $ do
            within 30 "up" (has run "10.9.0.2/24")
            within 30 "the route" (("10.9.0.1" `isInfixOf`) <$> route run)
            _ <- ok run ["ip", "address", "delete", "10.9.0.2/24", "dev", "lab0"]
            route run >>= assertEqual "the route went with it" ""
            within 90 "the address is back" (has run "10.9.0.2/24")
            within 90 "and the route" (("10.9.0.1" `isInfixOf`) <$> route run)
            _ <- ok run ["ip", "link", "delete", "lab0"]
            lab run
            within 90 "on another interface of that name" (has run "10.9.0.2/24")
            within 90 "and the route" (("10.9.0.1" `isInfixOf`) <$> route run)
  where
    within :: Double -> String -> IO Bool -> IO ()
    within limit what cond = getMonotonicTime >>= go
      where
        go begun = do
            yes <- cond
            now <- getMonotonicTime
            unless yes $ if now - begun > limit then assertFailure ("not within " <> show limit <> " s: " <> what) else threadDelay 200000 >> go begun
