{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "Salmon.Builtin.Nodes.Netfilter"'s 'Netfilter.rule' against real
traffic between two qemu guests.

'vmTests' (Layer 3) boots two guests from the smoke tree at once
('withVmsSharingRootAt', 'testVmAddr7' as @A@, 'testVmAddr8' as @B@) and
applies a graph of two rules on @A@ ('filterGraph'): drop TCP 2222 from @B@,
and drop ICMP echo requests from @B@. @A@ answers on 22 (its sshd) and on
2222 (a second sshd the spec starts under @\/run@). What it claims, in order:

* before @up@: @B@ reaches @A@ on 22 and 2222 and by ping, and
  'Netfilter.skipIfNftRuleExists' says the rules are absent;
* after @up@: @B@ still reaches 22 but not 2222 (the connect times out:
  dropped, not refused) and its ping goes unanswered, while the host still
  reaches 2222 and its ping is answered: the rules filter by source, port and
  protocol as declared; the check sees both rules;
* a second @up@ succeeds and adds no copy of either rule (each is listed
  once), which is the check doing its job;
* after @down@: the check says absent, @nft@ lists neither rule, and @B@
  reaches 2222 and pings again.

The graph runs on the host, not on the guest (the smoke guest has no salmon
on it): 'withNftOnGuest' puts an @nft@ on @PATH@ that runs @nft@ on @A@
over ssh with the same words. So every @nft@ the node runs (its @up@, its
@check@ and its @down@) is the node's own argv, run on @A@'s kernel; only
the transport differs, as for the podman shims ('withShimmedPath').

Nothing here is written to the shared tree: the rules live in @A@'s kernel,
the second sshd's pid file under @\/run@ (a tmpfs), and both are removed on
the way out however the case ends. The harness's own CA and sshd drop-in are
written to the tree as for every smoke boot.

'tests' is the Layer 0 half: the argv of the new @delete@, the listing
parser 'Netfilter.ruleHandles', and properties of both.
-}
module Test.NetfilterVmsSpec (
    tests,
    vmTests,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM_, unless)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CmdSpec (..), cmdspec, readProcessWithExitCode)
import Test.QuickCheck hiding (Success)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, Track', deps, ignoreTrack, op, opAct)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Netfilter as Netfilter
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Ref (mkRef)
import Test.Harness

-------------------------------------------------------------------------------
-- the declaration

smokeRootfs :: FilePath
smokeRootfs = "/var/lib/salmon-test-vms/smoke/root"

filterTable :: Netfilter.Table
filterTable = Netfilter.Table "salmon_test_filter" Netfilter.Inet

filterChain :: Netfilter.Chain
filterChain =
    Netfilter.baseChain
        "input"
        filterTable
        (Netfilter.BaseChainSpec Netfilter.FilterChain Netfilter.Input 0 Netfilter.Accept)

-- | The second sshd's port on @A@, the one the graph drops from @B@.
filteredPort :: Int
filteredPort = 2222

-- | Written as @nft@ lists them back, so 'Netfilter.skipIfNftRuleExists' finds them.
dropTcpFrom, dropPingFrom :: Text -> Netfilter.Rule
dropTcpFrom src = Netfilter.RawRule ["ip", "saddr", src, "tcp", "dport", Text.pack (show filteredPort), "drop"]
dropPingFrom src = Netfilter.RawRule ["ip", "saddr", src, "icmp", "type", "echo-request", "drop"]

nftTrack :: Track' (Binary.Binary "nft")
nftTrack = ignoreTrack

-- | Both rules of 'vmTests', under one root: they share their table and chain.
filterGraph :: Text -> IO Op
filterGraph src = do
    (r, _) <- capture
    pure $
        op "netfilter-vm-spec" (deps [Netfilter.rule r nftTrack filterChain rule | rule <- [dropTcpFrom src, dropPingFrom src]]) $ \x ->
            x{ref = mkRef "netfilter-vm-spec" src}

-------------------------------------------------------------------------------
-- Layer 0

tests :: TestTree
tests =
    testGroup
        "Netfilter.rule (Layer 0: delete argv, nft -a listing parser)"
        [ testCase "a rule is deleted by handle" $
            assertEqual
                "argv"
                ["nft", "delete", "rule", "inet", "salmon_test_filter", "input", "handle", "7"]
                (argv (Netfilter.DeleteRule filterChain 7))
        , testCase "add rule still renders as it did" $
            assertEqual
                "argv"
                ["nft", "add", "rule", "inet", "salmon_test_filter", "input", "ip", "saddr", "10.99.0.9", "tcp", "dport", "2222", "drop"]
                (argv (Netfilter.AddRule filterChain (dropTcpFrom "10.99.0.9")))
        , testCase "the rule node's ref and help are unchanged, and it now has a down" $ do
            (r, _) <- capture
            let n = Netfilter.rule r nftTrack filterChain (dropTcpFrom "10.99.0.9")
            case opAct n of
                Nothing -> assertFailure "the rule node has no actions"
                Just a -> do
                    let ext = a.extension :: Extension
                    assertEqual "ref" (mkRef "nft-rule" ("salmon_test_filter" :: Text, "input" :: Text, "ip saddr 10.99.0.9 tcp dport 2222 drop" :: Text)) ext.ref
                    assertEqual "help" "creates an Netfilter rule" ext.help
        , testCase "the handles of a real listing (nft 1.1, Debian 13)" $ do
            assertEqual "tcp rule" [2] (Netfilter.ruleHandles (dropTcpFrom "10.99.0.9") sampleListing)
            assertEqual "icmp rule" [3, 5] (Netfilter.ruleHandles (dropPingFrom "10.99.0.9") sampleListing)
            assertEqual "another source" [] (Netfilter.ruleHandles (dropTcpFrom "10.99.0.1") sampleListing)
        , testCase "a rule that is a part of another's text is not that rule" $ do
            assertEqual "suffix" [] (Netfilter.ruleHandles (Netfilter.RawRule ["tcp", "dport", "2222", "drop"]) sampleListing)
            assertEqual "the chain line" [] (Netfilter.ruleHandles (Netfilter.RawRule ["chain", "input", "{"]) sampleListing)
        , testCase "an empty listing (no such chain) has no handles" $
            assertEqual "none" [] (Netfilter.ruleHandles (dropTcpFrom "10.99.0.9") "")
        , testProperty "ruleHandles finds exactly the lines of that rule, in order" prop_handlesExact
        , testProperty "a rule with fewer words than a listed one never matches it" prop_noPartialMatch
        , testProperty "delete argv: the chain's coordinates, then the handle" prop_deleteArgv
        , testProperty "add argv is the chain's coordinates then the rule's words" prop_addArgv
        ]

argv :: Netfilter.NftCommand -> [String]
argv c = case cmdspec (Binary.prepare Netfilter.nftcommand c) of
    RawCommand bin args -> bin : args
    ShellCommand sh -> ["sh", "-c", sh]

-- | @nft -a list chain inet salmon_test_filter input@ as nft 1.1.3 prints it,
-- with one rule listed twice (what a re-applied @add rule@ leaves).
sampleListing :: Text
sampleListing =
    Text.unlines
        [ "table inet salmon_test_filter {"
        , "\tchain input { # handle 1"
        , "\t\ttype filter hook input priority filter; policy accept;"
        , "\t\tip saddr 10.99.0.9 tcp dport 2222 drop # handle 2"
        , "\t\tip saddr 10.99.0.9 icmp type echo-request drop # handle 3"
        , "\t\tip saddr 10.99.0.1 icmp type echo-request drop # handle 4"
        , "\t\tip saddr 10.99.0.9 icmp type echo-request drop # handle 5"
        , "\t}"
        , "}"
        ]

newtype Word' = Word' Text deriving (Show, Eq)

instance Arbitrary Word' where
    arbitrary = Word' . Text.pack <$> listOf1 (elements (['a' .. 'z'] <> ['0' .. '9'] <> ".-{};"))

newtype Words' = Words' [Text] deriving (Show, Eq)

instance Arbitrary Words' where
    -- a last word @{@ opens a block, which 'Netfilter.ruleHandles' skips
    arbitrary = (Words' . map (\(Word' w) -> w) <$> resize 6 (listOf1 arbitrary)) `suchThat` (\(Words' ws) -> last ws /= "{")
    shrink (Words' ws) = [Words' ws' | ws' <- shrinkList (const []) ws, not (null ws'), last ws' /= "{"]

render :: [([Text], Int)] -> Text
render rs =
    Text.unlines $
        ["table inet t {", "\tchain c { # handle 1", "\t\ttype filter hook input priority filter; policy accept;"]
            <> ["\t\t" <> Text.unwords ws <> " # handle " <> Text.pack (show h) | (ws, h) <- rs]
            <> ["\t}", "}"]

prop_handlesExact :: [(Words', Positive Int)] -> Property
prop_handlesExact raw =
    let rs = [(ws, h) | (Words' ws, Positive h) <- raw]
        listing = render rs
     in conjoin
            [ counterexample (show ws) (Netfilter.ruleHandles (Netfilter.RawRule ws) listing === [h | (ws', h) <- rs, ws' == ws])
            | ws <- nub (map fst rs)
            ]

prop_noPartialMatch :: Words' -> Words' -> Positive Int -> Property
prop_noPartialMatch (Words' a) (Words' b) (Positive h) =
    Netfilter.ruleHandles (Netfilter.RawRule a) (render [(a <> b, h)]) === []

prop_deleteArgv :: Positive Int -> Property
prop_deleteArgv (Positive h) =
    argv (Netfilter.DeleteRule filterChain h) === ["nft", "delete", "rule", "inet", "salmon_test_filter", "input", "handle", show h]

prop_addArgv :: Words' -> Property
prop_addArgv (Words' ws) =
    argv (Netfilter.AddRule filterChain (Netfilter.RawRule ws)) === (["nft", "add", "rule", "inet", "salmon_test_filter", "input"] <> map Text.unpack ws)

-------------------------------------------------------------------------------
-- Layer 3

vmTests :: TestTree
vmTests =
    sequentialTestGroup
        "Netfilter.rule (Layer 3, two smoke guests)"
        AllFinish
        [ testCase "a rule graph on A drops what it declares from B, and down lifts it" $
            requireTwoSmokeGuests filtersTraffic
        ]

requireTwoSmokeGuests :: IO () -> IO ()
requireTwoSmokeGuests act = do
    optedIn <- vmTierOptedIn
    privileged <- hasVmPrivileges
    hasQemu <- (/= Nothing) <$> findExecutable "qemu-system-x86_64"
    hasRootfs <- doesFileExist (smokeRootfs </> "etc/issue")
    hasNft <- or <$> mapM (doesFileExist . (smokeRootfs </>)) ["usr/sbin/nft", "sbin/nft"]
    hasPing <- or <$> mapM (doesFileExist . (smokeRootfs </>)) ["usr/bin/ping", "bin/ping"]
    case () of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not privileged -> skip "needs root, or ip/qemu-system-x86_64 setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not hasRootfs -> skip ("no VM rootfs at " <> smokeRootfs <> " (salmon-qemu-smoke-rootfs-fixture, see Test.QemuSmokeSpec)")
            | not hasNft -> skip ("the smoke tree at " <> smokeRootfs <> " has no nft (nftables)")
            | not hasPing -> skip ("the smoke tree at " <> smokeRootfs <> " has no ping (iputils-ping)")
            | otherwise -> act
  where
    skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)

filtersTraffic :: IO ()
filtersTraffic =
    withVmsSharingRootAt [testVmAddr7, testVmAddr8] smokeRootfs $ \vms -> case vms of
        [a, b] -> scenario a b
        _ -> assertFailure "expected two guests"
  where
    addrA = testVmAddr7
    addrB = testVmAddr8
    scenario a b = (`finally` cleanup a) $ do
        -- a fresh boot has no ruleset of ours, but say so rather than assume
        _ <- sshToVm a ["nft", "delete", "table", "inet", Text.unpack filterTable.tableName]
        startSecondSshd a
        eventually "host reaches A:2222 (the second sshd)" (hostTcp addrA filteredPort)
        -- before: everything reaches A
        eventually "B reaches A:22 before up" (fromGuestTcp b addrA 22)
        eventually "B reaches A:2222 before up" (fromGuestTcp b addrA filteredPort)
        eventually "B pings A before up" (fromGuestPing b addrA)
        g <- filterGraph addrB
        withNftOnGuest a $ do
            checks "before up" False
            ok <- runUp g
            assertBool "up failed" ok
            checks "after up" True
            -- allowed vs dropped
            tcpB2222 <- fromGuestTcpCode b addrA filteredPort
            assertEqual "B to A:2222 after up: dropped (connect timed out, exit 124)" (ExitFailure 124) tcpB2222
            pingB <- fromGuestPing b addrA
            assertBool ("B's ping to A answered after up: " <> snd pingB) (not (fst pingB))
            eventually "B still reaches A:22 after up (another port)" (fromGuestTcp b addrA 22)
            eventually "the host still reaches A:2222 after up (another source)" (hostTcp addrA filteredPort)
            hostPing addrA >>= \p -> case p of
                Nothing -> hPutStrLn stderr "NOTE: no ping on the host; the host-to-A ping after up was not probed"
                Just _ -> eventually "the host still pings A after up (another source)" (maybe (False, "no ping") id <$> hostPing addrA)
            -- idempotent
            ok2 <- runUp g
            assertBool "second up failed" ok2
            listed <- listChain a
            forM_ [dropTcpFrom addrB, dropPingFrom addrB] $ \rule ->
                assertEqual ("listed once after a second up: " <> show rule <> "\n" <> Text.unpack listed) 1 (length (Netfilter.ruleHandles rule listed))
            okDown <- runDown g
            assertBool "down failed" okDown
            checks "after down" False
            listed' <- listChain a
            forM_ [dropTcpFrom addrB, dropPingFrom addrB] $ \rule ->
                assertEqual ("still listed after down: " <> show rule <> "\n" <> Text.unpack listed') [] (Netfilter.ruleHandles rule listed')
        eventually "B reaches A:2222 after down" (fromGuestTcp b addrA filteredPort)
        eventually "B pings A after down" (fromGuestPing b addrA)
    checks what expectPresent =
        forM_ [dropTcpFrom addrB, dropPingFrom addrB] $ \rule -> do
            res <- Netfilter.skipIfNftRuleExists filterChain rule
            let present = case res of Success -> True; _ -> False
            assertEqual ("check " <> what <> " for " <> show rule <> ": " <> show res) expectPresent present
    -- kernel state and a tmpfs file: nothing reaches the shared tree
    cleanup a = do
        _ <- sshToVm a ["nft", "delete", "table", "inet", Text.unpack filterTable.tableName]
        _ <- sshToVm a ["bash", "-c", quoteForRemoteShell ("test -f " <> sshdPidFile <> " && kill $(cat " <> sshdPidFile <> "); rm -f " <> sshdPidFile)]
        pure ()

sshdPidFile :: String
sshdPidFile = "/run/salmon-test-sshd-2222.pid"

-- | A second sshd on 'filteredPort', a TCP listener the smoke guest already has.
startSecondSshd :: VmAccess -> IO ()
startSecondSshd vm = do
    (code, out, err) <-
        sshToVm
            vm
            [ "bash"
            , "-c"
            , quoteForRemoteShell ("/usr/sbin/sshd -p " <> show filteredPort <> " -o PidFile=" <> sshdPidFile <> " </dev/null >/dev/null 2>&1")
            ]
    unless (code == ExitSuccess) (assertFailure ("could not start a second sshd: " <> out <> err))

listChain :: VmAccess -> IO Text
listChain vm = do
    (_, out, _) <- sshToVm vm ["nft", "-a", "list", "chain", "inet", Text.unpack filterTable.tableName, Text.unpack filterChain.chainName]
    pure (Text.pack out)

{- | Runs the action with an @nft@ first on @PATH@ that runs @nft@ on the
guest over ssh, each argument quoted for the guest's shell. @PATH@ is
process-wide, so this is for the serialized VM group only.
-}
withNftOnGuest :: VmAccess -> IO a -> IO a
withNftOnGuest vm act =
    withTempDir $ \dir -> do
        writeExecutable (dir </> "nft") $
            unlines
                [ "#!/bin/bash"
                , "exec ssh -n " <> unwords (map quoteForRemoteShell (sshArgv vm [])) <> " \"$(printf '%q ' nft \"$@\")\""
                ]
        withPrependedPath dir act

-- | Connects from a guest with bash's @\/dev\/tcp@ (the smoke guest has no nc): 0 connected, 124 timed out, 1 refused.
fromGuestTcpCode :: VmAccess -> Text -> Int -> IO ExitCode
fromGuestTcpCode vm addr port = do
    (code, _, _) <- sshToVm vm ["timeout", "3", "bash", "-c", quoteForRemoteShell (tcpScript addr port)]
    pure code

fromGuestTcp :: VmAccess -> Text -> Int -> IO (Bool, String)
fromGuestTcp vm addr port = (\c -> (c == ExitSuccess, "exit " <> show c)) <$> fromGuestTcpCode vm addr port

fromGuestPing :: VmAccess -> Text -> IO (Bool, String)
fromGuestPing vm addr = do
    (code, out, err) <- sshToVm vm ["ping", "-c", "1", "-W", "2", Text.unpack addr]
    pure (code == ExitSuccess, out <> err)

hostTcp :: Text -> Int -> IO (Bool, String)
hostTcp addr port = do
    (code, out, err) <- readProcessWithExitCode "timeout" ["3", "bash", "-c", tcpScript addr port] ""
    pure (code == ExitSuccess, "exit " <> show code <> " " <> out <> err)

-- | 'Nothing' when the host has no @ping@.
hostPing :: Text -> IO (Maybe (Bool, String))
hostPing addr = do
    found <- findExecutable "ping"
    case found of
        Nothing -> pure Nothing
        Just ping -> do
            (code, out, err) <- readProcessWithExitCode ping ["-c", "1", "-W", "2", Text.unpack addr] ""
            pure (Just (code == ExitSuccess, out <> err))

tcpScript :: Text -> Int -> String
tcpScript addr port = "exec 3<>/dev/tcp/" <> Text.unpack addr <> "/" <> show port

-- | A few tries two seconds apart: an allowed probe may race ARP or a listener starting.
eventually :: String -> IO (Bool, String) -> IO ()
eventually what probe = go (10 :: Int)
  where
    go n = do
        (ok, seen) <- probe
        if ok
            then pure ()
            else
                if n <= 1
                    then assertFailure (what <> "; last seen: " <> seen)
                    else threadDelay 2000000 >> go (n - 1)
