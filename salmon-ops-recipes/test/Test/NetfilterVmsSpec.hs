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
parser 'Netfilter.ruleHandles', and properties of both; and the one
normalisation 'Netfilter.skipIfNftRuleExists' (a substring match,
'Netfilter.listedAsSubstring') and 'Netfilter.deleteNftRule' (a whole-rule
match, 'Netfilter.findRuleHandles') share, on @nft@ output captured from nftables
1.1.7 (Alpine 3, in a rootless podman container with @NET_ADMIN@).

'sandboxTests' (Layer 2) runs the node's own @up@, @check@ and @down@ against
a real @nft@ in such a container (an @nft@ shim on @PATH@, as
'withShimmedPath' does for other tools): rules @nft@ prints back in other
words than they were declared in (counters with counts, @meta l4proto@
folded, quoted interface names, spaced sets) are seen by the check, not added
twice, and removed by @down@, and @nft@'s printing of a rule is asked for once
per process (a logging shim sees no scratch transaction after the first
checks); a longer rule a declared one is a part of is taken for it by the
check (a substring match, as it always was) but kept by @down@.
-}
module Test.NetfilterVmsSpec (
    tests,
    sandboxTests,
    vmTests,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally)
import Control.Monad (forM_, unless, void)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CmdSpec (..), cmdspec, readProcessWithExitCode)
import Test.QuickCheck hiding (Success)
import Test.Tasty (DependencyType (..), TestTree, sequentialTestGroup, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, Track', deps, ignoreTrack, op, opAct)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Netfilter as Netfilter
import qualified Salmon.Builtin.Nodes.Podman as Podman
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Ref (mkRef)
import Test.Harness

-------------------------------------------------------------------------------
-- the declaration

smokeRootfs :: FilePath
smokeRootfs = vmRootfs "smoke"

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
        , testCase "counters, quota use and last-used are not part of a rule's text (nft 1.1.7 listing)" $ do
            assertEqual
                "counted"
                [2]
                (Netfilter.ruleHandles (Netfilter.RawRule ["ip", "daddr", "127.0.0.1", "counter", "quota", "10", "mbytes", "last", "accept"]) countedListing)
            assertEqual
                "declared with counts of its own"
                [2]
                (Netfilter.ruleHandles (Netfilter.RawRule ["ip daddr 127.0.0.1 counter packets 0 bytes 0 quota 10 mbytes last used never accept"]) countedListing)
            assertEqual "a plain counter" [3] (Netfilter.ruleHandles (Netfilter.RawRule ["tcp", "dport", "9", "counter", "accept"]) countedListing)
            assertEqual "no counter is another rule" [] (Netfilter.ruleHandles (Netfilter.RawRule ["tcp", "dport", "9", "accept"]) countedListing)
        , testCase "normaliseRuleText drops nft's state and nothing else" $ do
            assertEqual "counter" "tcp dport 9 counter accept" (Netfilter.normaliseRuleText "tcp dport 9 counter packets 12 bytes 3400 accept")
            assertEqual "quota and last" "quota 10 mbytes last accept" (Netfilter.normaliseRuleText "quota 10 mbytes used 336 kbytes last used 35ms accept")
            assertEqual "spaces" "iifname \"eth0\" accept" (Netfilter.normaliseRuleText "  iifname   \"eth0\"\taccept ")
            assertEqual "a named counter stays" "counter name \"c\" accept" (Netfilter.normaliseRuleText "counter name \"c\" accept")
        , testCase "a rule nft rewrites is found through its echo (nft 1.1.7)" $ do
            let rewritten = Netfilter.RawRule ["meta", "l4proto", "tcp", "th", "dport", "9", "counter", "accept"]
            assertEqual "not by its declared words" [] (Netfilter.ruleHandles rewritten countedListing)
            let echoed = Netfilter.echoedRule scratchChain "salmon-canonical-7-1" canonicalEcho
            assertEqual "the echo" (Just "tcp dport 9 counter packets 0 bytes 0 accept") echoed
            assertEqual "by its echo" [3] (Netfilter.matchingHandles (maybe [] pure echoed) (Netfilter.listedRules countedListing))
            assertEqual
                "quoting and sets"
                (Just "iifname \"eth0\" tcp dport { 80, 443 } accept")
                (Netfilter.echoedRule scratchChain "salmon-canonical-7-2" canonicalEchoSet)
            assertEqual "another scratch chain's line" Nothing (Netfilter.echoedRule scratchChain "salmon-canonical-7-3" canonicalEcho)
            assertEqual "a refused transaction prints nothing" Nothing (Netfilter.echoedRule scratchChain "salmon-canonical-7-1" "")
        , testCase "the canonical re-listing is one nft invocation: create, add, delete" $
            assertEqual
                "argv"
                [ "-e", "create", "chain", "inet", "t", "salmon-canonical-7-1"
                , ";", "add", "rule", "inet", "t", "salmon-canonical-7-1", "meta", "l4proto", "tcp", "th", "dport", "9", "accept"
                , ";", "delete", "chain", "inet", "t", "salmon-canonical-7-1"
                ]
                (Netfilter.canonicalArgs scratchChain "salmon-canonical-7-1" (Netfilter.RawRule ["meta", "l4proto", "tcp", "th", "dport", "9", "accept"]))
        , testCase "the handle is the line's last # handle" $
            assertEqual
                "comment"
                [("ip saddr 1.2.3.4 drop comment \"x # handle 3\"", 9)]
                (Netfilter.listedRules "\t\tip saddr 1.2.3.4 drop comment \"x # handle 3\" # handle 9\n")
        , testCase "the check is a substring match, as before, then through the normalisation and nft's echo" $ do
            let present rule extra listing = Netfilter.listedAsSubstring (Netfilter.RawRule rule) extra listing
            assertBool "a part of a longer rule (the check always took it for present)" (present ["tcp", "dport", "2222", "drop"] [] sampleListing)
            assertBool "a whole rule" (present ["ip", "saddr", "10.99.0.9", "tcp", "dport", "2222", "drop"] [] sampleListing)
            assertBool "another source" (not (present ["ip", "saddr", "10.99.0.1", "tcp", "dport", "2222", "drop"] [] sampleListing))
            assertBool "counts in the listing" (present ["ip", "daddr", "127.0.0.1", "counter", "quota", "10", "mbytes"] [] countedListing)
            assertBool "a part of a counted rule" (present ["tcp", "dport", "9", "counter"] [] countedListing)
            let rewritten = ["meta", "l4proto", "tcp", "th", "dport", "9", "counter", "accept"]
            assertBool "rewritten, without the echo" (not (present rewritten [] countedListing))
            assertBool "rewritten, with the echo" (present rewritten ["tcp dport 9 counter packets 0 bytes 0 accept"] countedListing)
            assertBool "an empty listing (no such chain)" (not (present ["drop"] [] ""))
        , testProperty "ruleHandles finds exactly the lines of that rule, in order" prop_handlesExact
        , testProperty "a rule with fewer words than a listed one never matches it" prop_noPartialMatch
        , testProperty "the check still takes a rule that is a part of a listed one for present" prop_checkSubstring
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

-- | @nft -a list chain inet t c@ (nftables 1.1.7) after some loopback traffic.
countedListing :: Text
countedListing =
    Text.unlines
        [ "table inet t {"
        , "\tchain c { # handle 1"
        , "\t\ttype filter hook output priority filter; policy accept;"
        , "\t\tip daddr 127.0.0.1 counter packets 4 bytes 336 quota 10 mbytes used 336 bytes last used 1ms accept # handle 2"
        , "\t\ttcp dport 9 counter packets 0 bytes 0 accept # handle 3"
        , "\t}"
        , "}"
        ]

scratchChain :: Netfilter.Chain
scratchChain = Netfilter.regularChain "c" (Netfilter.Table "t" Netfilter.Inet)

-- | @nft -e@ of 'Netfilter.canonicalArgs' for @meta l4proto tcp th dport 9 counter accept@ (nftables 1.1.7).
canonicalEcho :: Text
canonicalEcho =
    Text.unlines
        [ "create chain inet t salmon-canonical-7-1"
        , "add rule inet t salmon-canonical-7-1 tcp dport 9 counter packets 0 bytes 0 accept"
        , "# new generation 6 by process 2686006 (nft)"
        ]

-- | The same for @iifname eth0 tcp dport {80,443} accept@.
canonicalEchoSet :: Text
canonicalEchoSet =
    Text.unlines
        [ "create chain inet t salmon-canonical-7-2"
        , "add rule inet t salmon-canonical-7-2 iifname \"eth0\" tcp dport { 80, 443 } accept"
        , "# new generation 8 by process 2676910 (nft)"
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

prop_checkSubstring :: Words' -> Words' -> Positive Int -> Property
prop_checkSubstring (Words' a) (Words' b) (Positive h) =
    Netfilter.listedAsSubstring (Netfilter.RawRule a) [] (render [(a <> b, h)]) === True

prop_deleteArgv :: Positive Int -> Property
prop_deleteArgv (Positive h) =
    argv (Netfilter.DeleteRule filterChain h) === ["nft", "delete", "rule", "inet", "salmon_test_filter", "input", "handle", show h]

prop_addArgv :: Words' -> Property
prop_addArgv (Words' ws) =
    argv (Netfilter.AddRule filterChain (Netfilter.RawRule ws)) === (["nft", "add", "rule", "inet", "salmon_test_filter", "input"] <> map Text.unpack ws)

-------------------------------------------------------------------------------
-- Layer 2

sandboxTests :: TestTree
sandboxTests =
    testGroup
        "Netfilter.rule (Layer 2, nftables from Alpine 3 under rootless podman, NET_ADMIN in the container's netns)"
        [ testCase "check and down find rules nft prints back in other words" $
            requireExecutable "podman" (withNftContainer rewrittenRules)
        ]

sandboxTable :: Netfilter.Table
sandboxTable = Netfilter.Table "salmon_test_l2" Netfilter.Inet

sandboxChain :: Netfilter.Chain
sandboxChain =
    Netfilter.baseChain
        "output"
        sandboxTable
        (Netfilter.BaseChainSpec Netfilter.FilterChain Netfilter.Output 0 Netfilter.Accept)

-- | Each one listed by nft in other words than it is declared in.
countedLoopback, foldedL4, quotedSet, shortDrop :: Netfilter.Rule
-- counts grow with the pings the case sends
countedLoopback = Netfilter.RawRule ["ip", "daddr", "127.0.0.1", "counter", "accept"]
-- listed as @tcp dport 2223 counter packets 0 bytes 0 accept@
foldedL4 = Netfilter.RawRule ["meta", "l4proto", "tcp", "th", "dport", "2223", "counter", "accept"]
-- listed as @oifname "lo" tcp dport { 80, 443 } accept@
quotedSet = Netfilter.RawRule ["oifname", "lo", "tcp", "dport", "{80,443}", "accept"]
-- a part of 'decoyRule': the check takes the decoy for it (a substring
-- match), the down does not delete the decoy (a whole-rule match)
shortDrop = Netfilter.RawRule ["tcp", "dport", "2224", "drop"]

-- | Added by hand, not declared: contains 'shortDrop''s words.
decoyRule :: [String]
decoyRule = ["ip", "daddr", "10.0.0.1", "tcp", "dport", "2224", "drop"]

sandboxRules :: [Netfilter.Rule]
sandboxRules = [countedLoopback, foldedL4, quotedSet, shortDrop]

withNftContainer :: (String -> IO ()) -> IO ()
withNftContainer act = do
    Podman.ContainerName name <- freshContainerName
    let cname = Text.unpack name
    bracket
        (readProcessWithExitCode "podman" ["run", "-d", "--rm", "--name", cname, "--cap-add", "NET_ADMIN", "docker.io/library/alpine:3", "sleep", "600"] "")
        (\_ -> void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", cname] ""))
        $ \(code, out, err) -> do
            unless (code == ExitSuccess) (assertFailure ("podman run: " <> out <> err))
            (icode, iout, ierr) <- podmanExecCapture cname ["apk", "add", "-q", "nftables"]
            case icode of
                ExitSuccess -> act cname
                _ -> hPutStrLn stderr ("SKIPPED: could not install nftables in the container (apk needs the network): " <> iout <> ierr)

rewrittenRules :: String -> IO ()
rewrittenRules cname =
    withShimmedPath cname ["nft"] $
        -- every nft call of the case is logged, to count the scratch transactions
        withSystemTempDirectory "salmon-netfilter-l2-log" $ \logDir -> do
            let logFile = logDir </> "nft.log"
            writeFile logFile ""
            writeExecutable (logDir </> "nft") $
                unlines
                    [ "#!/bin/bash"
                    , "printf '%s\\n' \"$*\" >> " <> logFile
                    , "exec podman exec -i " <> cname <> " nft \"$@\""
                    ]
            withPrependedPath logDir scenario
            logged <- lines <$> readFile logFile
            -- "-e create chain inet T salmon-canonical-P-N ; add rule inet T salmon-canonical-P-N WORDS ; delete chain ..."
            let scratched =
                    [ Text.unwords (takeWhile (/= ";") (drop 5 (dropWhile (/= "add") ws)))
                    | l <- logged
                    , let ws = Text.words (Text.pack l)
                    , take 3 ws == ["-e", "create", "chain"]
                    ]
                asked rule = length (filter (== Netfilter.declaredText rule) scratched)
            assertBool "the logging shim saw no nft call" (not (null logged))
            -- nft's printing of a rule is asked for at most once in the
            -- process, however many checks and downs need it
            forM_ sandboxRules $ \rule ->
                assertBool ("asked nft more than once for " <> show rule <> ":\n" <> unlines (map Text.unpack scratched)) (asked rule <= 1)
            forM_ [foldedL4, quotedSet] $ \rule ->
                assertEqual ("asked nft once for " <> show rule <> ":\n" <> unlines (map Text.unpack scratched)) 1 (asked rule)
  where
    scenario = do
        (r, _) <- capture
        let g =
                op "netfilter-sandbox-spec" (deps [Netfilter.rule r nftTrack sandboxChain rule | rule <- sandboxRules]) $ \x ->
                    x{ref = mkRef "netfilter-sandbox-spec" ("l2" :: Text)}
        checks "before up (no table)" False sandboxRules
        ok <- runUp g
        assertBool "up failed" ok
        listed <- sandboxListing
        -- the declared words alone do not find the rewritten ones: the echo does
        forM_ [foldedL4, quotedSet] $ \rule ->
            assertEqual ("declared words found " <> show rule <> " in\n" <> Text.unpack listed) [] (Netfilter.ruleHandles rule listed)
        checks "after up" True sandboxRules
        checks "after up, again" True sandboxRules
        -- loopback traffic: the counter of 'countedLoopback' moves
        _ <- podmanExecCapture cname ["ping", "-c", "2", "-W", "1", "127.0.0.1"]
        counted <- sandboxListing
        assertBool ("the loopback counter did not move:\n" <> Text.unpack counted) (not ("ip daddr 127.0.0.1 counter packets 0 " `Text.isInfixOf` counted))
        -- the decoy: a longer rule that contains 'shortDrop''s words
        podmanExec_ cname (["nft", "add", "rule", "inet", "salmon_test_l2", "output"] <> decoyRule)
        checks "with counts and the decoy" True sandboxRules
        ok2 <- runUp g
        assertBool "second up failed" ok2
        again <- sandboxListing
        assertEqual ("rules after a second up (four declared, one decoy):\n" <> Text.unpack again) 5 (length (Netfilter.listedRules again))
        forM_ sandboxRules $ \rule -> do
            hs <- Netfilter.findRuleHandles sandboxChain rule
            assertEqual ("listed once after a second up: " <> show rule <> "\n" <> Text.unpack again) (Just 1) (length <$> hs)
        noScratch
        okDown <- runDown g
        assertBool "down failed" okDown
        forM_ ["after down", "after down, again"] $ \what ->
            checks what False [countedLoopback, foldedL4, quotedSet]
        -- the check is a substring match: the decoy, which down keeps, holds
        -- 'shortDrop''s words, so the check still takes it for present
        checks "after down, a part of the decoy" True [shortDrop]
        after <- sandboxListing
        assertEqual
            ("only the decoy is left after down:\n" <> Text.unpack after)
            [Netfilter.normaliseRuleText (Text.pack (unwords decoyRule))]
            (map fst (Netfilter.listedRules after))
        noScratch

    checks what expectPresent rules =
        forM_ rules $ \rule -> do
            res <- Netfilter.skipIfNftRuleExists sandboxChain rule
            let present = case res of Success -> True; _ -> False
            assertEqual ("check " <> what <> " for " <> show rule <> ": " <> show res) expectPresent present
    sandboxListing = do
        (_, out, _) <- podmanExecCapture cname ["nft", "-a", "list", "chain", "inet", "salmon_test_l2", "output"]
        pure (Text.pack out)
    noScratch = do
        (_, out, _) <- podmanExecCapture cname ["nft", "list", "ruleset"]
        assertBool ("a scratch chain was left behind:\n" <> out) (not ("salmon-canonical" `Text.isInfixOf` Text.pack out))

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
