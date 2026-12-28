{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | "Salmon.Builtin.RoleSupervisor": the role supervisor's entry point and
its @\<role\>ctl@ client (@specs\/salmon-as-init.md@, milestone 3).

Layer 0: which personality an argv is, where a client command goes and how
it is quoted, the boot document to the loop's first lines, the role's serve
flags through @run serve@'s own parser, reading the boot document, and which
report lines a client counts as a failure (QuickCheck where pure).

Layer 1: 'superviseRole' in-process, over a unix socket in a temp
directory, with a small role whose node writes a file: the boot document is
configured and converged once, @status@ answers on the socket, @quit@ is
refused and the loop keeps serving, @up@ from a client converges, and an
missing or broken boot document falls back to the compiled-in seeds (and a
broken one says so on the console). No PID 1 is involved: the VM boot under a real
@salmon-init@ is "Test.InitReattachVmSpec"'s @RoleBoot@ case.
-}
module Test.RoleSupervisorSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket
import qualified Options.Applicative as Options
import Options.Generic (ParseRecord)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import System.IO (BufferMode (..), IOMode (WriteMode), hClose, hGetBuffering, hPutStrLn, hSetBuffering, hSetEncoding, stderr, stdout, utf8)
import Test.QuickCheck (Gen, Property, arbitrary, counterexample, elements, forAll, ioProperty, listOf, listOf1, oneof, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track')
import qualified Salmon.Builtin.Nodes.Filesystem as Filesystem
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Builtin.RoleSupervisor
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import Test.Harness (withSocketDir)

tests :: TestTree
tests =
    testGroup
        "role supervisor: entry point and <role>ctl (Layer 0 + Layer 1)"
        [ testGroup
            "Layer 0"
            [ testCase "personalities" personalities
            , testProperty "personality: <role>ctl and `ctl` are the client, other argv the CLI, none the supervisor under init" propPersonality
            , testCase "ctl targets: reboot/poweroff/halt to PID 1, nothing is usage, the rest to the loop" targets
            , testProperty "a ctl line tokenizes back to its words" propCtlLine
            , testCase "a ctl line parses as the serve command it spells" ctlLineParses
            , testCase "boot lines: one batch of the document's seeds, in order, under the boot origin" bootLinesCase
            , testProperty "boot lines: one batch per non-empty seed list, entries in order" propBootLines
            , testCase "the role's serve flags go through `run serve`'s parser" serveFlags
            , testCase "defaults: /etc/salmon-init.json, /run/<role>/serve.sock, PID 1's socket" defaults
            , testCase "reading the boot document: missing, broken, good" readingBoot
            , testCase "the boot console line: a broken document names the fallback, never its content" bootMessages
            , testCase "failure lines: refused commands and a failed pass" failureLines
            , testProperty "a console line is one write, whatever its length" propConsoleLine
            , testCase "on an unbuffered handle, as stderr is by default, it is not" unbufferedLine
            , testProperty "no report off the serve stream is a failure" propNotServeNeverFails
            ]
        , testGroup
            "Layer 1 (in-process supervisor, unix socket)"
            [ testCase "boots from the document, answers status, refuses quit, takes up" supervises
            , testCase "a broken boot document: reported, the compiled-in seeds declared" brokenBoot
            , testCase "no boot document: the compiled-in seeds" staticSeeds
            ]
        ]

role0 :: Role
role0 = defaultRole "web"

-------------------------------------------------------------------------------
-- Layer 0

personalities :: Assertion
personalities = do
    assertEqual "argv0 webctl" (Ctl ["status"]) (personality role0 "webctl" ["status"] False)
    assertEqual "a path to webctl" (Ctl []) (personality role0 "/usr/sbin/webctl" [] True)
    assertEqual "web ctl" (Ctl ["up", "--x", "1"]) (personality role0 "web" ["ctl", "up", "--x", "1"] False)
    assertEqual "no argument under init" Supervisor (personality role0 "web" [] True)
    assertEqual "no argument in a shell" NotUnderInit (personality role0 "web" [] False)
    assertEqual "config" Cli (personality role0 "web" ["config", "--a"] True)
    assertEqual "--help" Cli (personality role0 "web" ["--help"] False)
    assertEqual "another role's ctl name is not ours" Cli (personality role0 "dbctl" ["status"] False)

genWord :: Gen String
genWord = oneof [elements ["ctl", "run", "up", "status", "--select", "", "a b", "x'y", "z\"w", "back\\slash"], listOf (elements "abc -'\"\\=\t")]

propPersonality :: Property
propPersonality = forAll ((,,) <$> elements ["web", "/sbin/web", "webctl", "/x/webctl", "other"] <*> listOf genWord <*> arbitrary) $ \(prog, args, underInit) ->
    let p = personality role0 prog args underInit
        ctlProg = prog `elem` ["webctl", "/x/webctl"]
        expected
            | ctlProg = Ctl args
            | ("ctl" : rest) <- args = Ctl rest
            | null args = if underInit then Supervisor else NotUnderInit
            | otherwise = Cli
     in counterexample (show p) (p === expected)

targets :: Assertion
targets = do
    assertEqual "reboot" (ToInit P.Reboot) (ctlTarget ["reboot"])
    assertEqual "poweroff" (ToInit P.PowerOff) (ctlTarget ["poweroff"])
    assertEqual "halt" (ToInit P.Halt) (ctlTarget ["halt"])
    assertEqual "nothing" CtlUsage (ctlTarget [])
    assertEqual "reboot with an argument is not PID 1's" (ToServe "'reboot' 'now'") (ctlTarget ["reboot", "now"])
    assertEqual "quit goes to the loop, which refuses it" (ToServe "'quit'") (ctlTarget ["quit"])
    assertEqual "status" (ToServe "'status' '--select' 'a b'") (ctlTarget ["status", "--select", "a b"])

-- | What each @write@ to a handle was: a record of a packet socket.
writesOf :: BufferMode -> String -> IO [Text]
writesOf mode line = bracket (Socket.socketPair Socket.AF_UNIX Socket.SeqPacket Socket.defaultProtocol) (Socket.close . snd) $ \(a, b) -> do
    mapM_ (`Socket.withFdSocket` Socket.setCloseOnExecIfNeeded) [a, b]
    h <- Socket.socketToHandle a WriteMode
    hSetEncoding h utf8
    hSetBuffering h mode
    when (mode /= NoBuffering) (consoleByLine h)
    hPutStrLn h line
    hClose h
    let go = Socket.recv b 65536 >>= \r -> if C8.null r then pure [] else (Text.decodeUtf8 r :) <$> go
    go

propConsoleLine :: Property
propConsoleLine = forAll (listOf (elements "salmon é☃ :()\"") >>= \l -> elements [l, take 2000 (cycle ('x' : l))]) $ \line ->
    ioProperty $ (=== [Text.pack line <> "\n"]) <$> writesOf (BlockBuffering Nothing) line

unbufferedLine :: Assertion
unbufferedLine = writesOf NoBuffering "salmon" >>= assertEqual "a write for each character" (map Text.singleton "salmon\n")

propCtlLine :: Property
propCtlLine = forAll (listOf1 genWord) $ \ws ->
    Serve.tokenize (ctlLine ws) === Right ws

ctlLineParses :: Assertion
ctlLineParses = do
    assertEqual "status --select" (Right (Serve.Status (Serve.Selection ["a b"] []))) (Serve.parseServeCommand (ctlLine ["status", "--select", "a b"]))
    assertEqual "up with seed words" (Right (Serve.Declare Serve.Add ["--slot", "it's"])) (Serve.parseServeCommand (ctlLine ["up", "--slot", "it's"]))
    assertEqual "quit" (Right Serve.Quit) (Serve.parseServeCommand (ctlLine ["quit"]))

bootLinesCase :: Assertion
bootLinesCase = do
    let v = object ["a" .= (1 :: Int)]
        doc = Follow.Document "d1" [Follow.SeedWords ["--x", "1"], Follow.SeedDirective v] Nothing
    assertEqual
        "one batch"
        [Serve.Batch [(Serve.Origin "boot", Serve.Declare Serve.Add ["--x", "1"]), (Serve.Origin "boot", Serve.DeclareInline Serve.Add "boot" v)]]
        (bootLines (BootDocument doc))
    assertEqual "an empty document declares nothing" [] (bootLines (BootDocument (Follow.Document "d0" [] Nothing)))
    assertEqual "broken, nothing compiled in" [] (bootLines (BootBroken "x" []))
    assertEqual "broken: the static seeds" [Serve.Batch [(bootOrigin, Serve.Declare Serve.Add ["s"])]] (bootLines (BootBroken "x" [Follow.SeedWords ["s"]]))
    assertEqual "following" [] (bootLines BootFollowing)
    assertEqual "static" [Serve.Batch [(bootOrigin, Serve.Declare Serve.Add ["s"])]] (bootLines (BootStatic [Follow.SeedWords ["s"]]))

genEntry :: Gen Follow.Entry
genEntry = oneof [Follow.SeedWords <$> listOf genWord, Follow.SeedDirective . String . Text.pack <$> listOf (elements "ab")]

propBootLines :: Property
propBootLines = forAll (listOf genEntry) $ \es ->
    case bootLines (BootStatic es) of
        [] -> null es === True
        [Serve.Batch cmds] ->
            ( map fst cmds
            , map snd cmds
            )
                === (map (const bootOrigin) es, map (Follow.entryCommand Serve.Add bootLabel) es)
        other -> counterexample (show other) False

serveFlags :: Assertion
serveFlags = do
    case serveCommand role0 of
        Right (CLI.RunServe _ startup noAuto fmt follow labels _ listen http _ _ _ ro _ _ once linger _) -> do
            assertEqual "listen" (Just "/run/web/serve.sock") listen
            assertEqual "no http" Nothing http
            assertEqual "no follow" (Nothing, []) (follow, labels)
            assertEqual "startup as the CLI's default" CLI.noStartup startup
            assertEqual "autoconverge on, text, read-write, not once, no linger" (False, CLI.ReportText, False, False, Nothing) (noAuto, fmt, ro, once, linger)
        other -> assertFailure (show other)
    -- the very value `run serve --listen PATH` parses to on a command line
    case serveCommand role0 of
        Right cmd -> do
            let viaCli = cliParse ["serve", "--listen", "/run/web/serve.sock"]
            assertEqual "same as the CLI" (Just cmd) viaCli
        Left e -> assertFailure e
    case serveCommand role0{roleServeArgs = ["--follow", "/srv/docs", "--label", "web", "--follow-cache", "/var/cache/web", "--http", "/run/web/http.sock"]} of
        Right (CLI.RunServe _ _ _ _ follow labels opts _ http _ _ _ _ _ _ _ _ _) -> do
            assertEqual "follow" (Just "/srv/docs", ["web"]) (follow, labels)
            assertEqual "cache" (Just "/var/cache/web") opts.followCacheDir
            assertEqual "http" (Just "/run/web/http.sock") http
        other -> assertFailure (show other)
    assertBool "--once refused" (either (isInfixOf "--once") (const False) (serveCommand role0{roleServeArgs = ["--once"]}))
    assertBool "junk refused" (either (const True) (const False) (serveCommand role0{roleServeArgs = ["--no-such-flag"]}))
  where
    cliParse argv = case Options.execParserPure Options.defaultPrefs (Options.info CLI.runCommandParser mempty) argv of
        Options.Success c -> Just c
        _ -> Nothing

defaults :: Assertion
defaults = do
    assertEqual "boot document" "/etc/salmon-init.json" role0.roleBootDocument
    assertEqual "listen" "/run/web/serve.sock" role0.roleListen
    assertEqual "PID 1" "/run/salmon-init/control" role0.roleInitControl
    assertEqual "ctl" "webctl" (roleCtlName role0)
    assertEqual "nothing compiled in, no extra flag" ([], []) (role0.roleStaticSeeds, role0.roleServeArgs)

readingBoot :: Assertion
readingBoot = withSocketDir $ \tmp -> do
    let r = role0{roleBootDocument = tmp </> "boot.json", roleStaticSeeds = [Follow.SeedWords ["s"]]}
    readBoot r >>= assertEqual "missing: the static seeds" (BootStatic [Follow.SeedWords ["s"]])
    writeFile (tmp </> "boot.json") "{not json"
    readBoot r >>= \case
        BootBroken _ es -> assertEqual "broken: the static seeds" [Follow.SeedWords ["s"]] es
        other -> assertFailure ("broken: " <> show other)
    writeFile (tmp </> "boot.json") "{\"salmon\": 2, \"id\": \"x\", \"seeds\": []}"
    readBoot r >>= \case
        BootBroken e es -> do
            assertBool (Text.unpack e) ("salmon=2" `Text.isInfixOf` e)
            assertEqual "wrong version: the static seeds" [Follow.SeedWords ["s"]] es
        other -> assertFailure ("wrong version: " <> show other)
    LByteString.writeFile (tmp </> "boot.json") (encode (Follow.Document "d1" [Follow.SeedWords ["--x"]] Nothing))
    readBoot r >>= assertEqual "good" (BootDocument (Follow.Document "d1" [Follow.SeedWords ["--x"]] Nothing))

bootMessages :: Assertion
bootMessages = withSocketDir $ \tmp -> do
    let r = role0{roleBootDocument = tmp </> "boot.json", roleStaticSeeds = [Follow.SeedWords ["--token", "s3cret-in-static"]]}
    -- a seed in the broken document that looks like a secret
    writeFile r.roleBootDocument "{\"salmon\": 1, \"id\": \"x\", \"seeds\": [{\"seed\": [\"--token\", \"s3cret-in-doc\"]}"
    boot <- readBoot r
    let m = bootMessage r boot
    assertBool ("names the document: " <> Text.unpack m) (Text.pack r.roleBootDocument `Text.isInfixOf` m)
    assertBool ("says it is broken: " <> Text.unpack m) ("is broken" `Text.isInfixOf` m)
    assertBool ("says the compiled-in seeds are used: " <> Text.unpack m) ("booting from 1 compiled-in seed(s) instead" `Text.isInfixOf` m)
    assertBool ("no seed content: " <> Text.unpack m) (not ("s3cret" `Text.isInfixOf` m))
    let m0 = bootMessage r{roleStaticSeeds = []} (BootBroken "e" [])
    assertBool ("nothing compiled in: an empty world: " <> Text.unpack m0) ("is broken" `Text.isInfixOf` m0 && "empty world" `Text.isInfixOf` m0)

failureLines :: Assertion
failureLines = do
    let failing =
            [ "{\"stream\":\"serve\",\"kind\":\"bad-command\",\"error\":\"x\"}"
            , "{\"stream\":\"serve\",\"kind\":\"bad-seed\",\"error\":\"x\"}"
            , "{\"stream\":\"serve\",\"kind\":\"bad-directive\",\"error\":\"x\"}"
            , "{\"stream\":\"serve\",\"kind\":\"bad-load\",\"error\":\"x\"}"
            , "{\"stream\":\"serve\",\"kind\":\"converge-stop\",\"ok\":false,\"remaining\":1}"
            ]
        fine =
            [ "{\"stream\":\"serve\",\"kind\":\"converge-stop\",\"ok\":true,\"remaining\":0}"
            , "{\"stream\":\"serve\",\"kind\":\"status\"}"
            , "{\"stream\":\"updown\",\"kind\":\"failed\"}"
            , "not json"
            , ""
            ]
    mapM_ (\l -> assertBool (C8.unpack l) (reportFailed l)) failing
    mapM_ (\l -> assertBool (C8.unpack l) (not (reportFailed l))) fine

propNotServeNeverFails :: Property
propNotServeNeverFails = forAll ((,) <$> (elements ["updown", "upkeep", "follow", "output"]) <*> elements ["bad-command", "bad-seed", "converge-stop", "failed"]) $ \(stream, kind) ->
    let l = LByteString.toStrict (encode (object ["stream" .= (stream :: Text), "kind" .= (kind :: Text), "ok" .= False]))
     in reportFailed l === False

-------------------------------------------------------------------------------
-- Layer 1: a small role whose node writes a file

newtype TSeed = TSeed {path :: FilePath}
    deriving (Show, Generic)

instance ParseRecord TSeed

tConfigure :: Configure IO TSeed FilePath
tConfigure = Configure $ \s ->
    if null s.path then ioError (userError "no path") else pure s.path

tProgram :: Track' FilePath
tProgram = Track $ \p -> Filesystem.filecontents (Filesystem.FileContents p ("written by the role" :: Text))

-- | The supervisor on a thread for the body; the socket waited for.
withSupervisor :: Role -> IO a -> IO a
withSupervisor r body =
    bracket (forkIO (superviseRole r silent silent [] tConfigure tProgram)) killThread $ \_ -> do
        waitFor ("the socket " <> r.roleListen) (doesFileExist r.roleListen)
        body

waitFor :: String -> IO Bool -> IO ()
waitFor what cond = go (300 :: Int)
  where
    go 0 = assertFailure ("timed out waiting for " <> what)
    go n = cond >>= \ok -> if ok then pure () else threadDelay 20000 >> go (n - 1)

-- | One client command: whether it went through, and its report lines.
ask :: Role -> [String] -> IO (Bool, [String])
ask r ws = do
    acc <- newIORef []
    ok <- ctlServeWith (\l -> modifyIORef' acc (C8.unpack l :)) r.roleListen (ctlLine ws)
    ls <- reverse <$> readIORef acc
    pure (ok, ls)

roleIn :: FilePath -> Role
roleIn tmp = role0{roleBootDocument = tmp </> "boot.json", roleListen = tmp </> "s.sock"}

supervises :: Assertion
supervises = withSocketDir $ \tmp -> do
    let r = roleIn tmp
        out1 = tmp </> "one"
        out2 = tmp </> "two"
    LByteString.writeFile r.roleBootDocument (encode (Follow.Document "boot-1" [Follow.SeedWords ["--path", out1]] Nothing))
    withSupervisor r $ do
        waitFor "the boot seed's file" (doesFileExist out1)
        mapM hGetBuffering [stdout, stderr] >>= assertEqual "the console is written by the line" [LineBuffering, LineBuffering]
        readFile out1 >>= assertEqual "the node's content" "written by the role"
        (ok, ls) <- ask r ["status"]
        assertBool ("status went through: " <> show ls) ok
        assertBool ("status names the file node: " <> show ls) (any (isInfixOf "\"kind\":\"status\"") ls && any (isInfixOf out1) ls)
        (okQ, lsQ) <- ask r ["quit"]
        assertBool "quit is a failure for the client" (not okQ)
        assertBool ("quit refused: " <> show lsQ) (any (isInfixOf "quit is refused") lsQ)
        (okS, _) <- ask r ["status"]
        assertBool "the loop still serves after quit" okS
        (okU, lsU) <- ask r ["up", "--path", out2]
        assertBool ("up went through: " <> show lsU) okU
        doesFileExist out2 >>= assertBool "up from a client converged"
        (okB, lsB) <- ask r ["up", "--path", ""]
        assertBool ("a seed that fails to configure is a failure: " <> show lsB) (not okB && any (isInfixOf "bad-seed") lsB)
        (okH, lsH) <- ask r ["history"]
        assertBool ("history shows the boot declaration: " <> show lsH) (okH && any (isInfixOf "boot") lsH)

brokenBoot :: Assertion
brokenBoot = withSocketDir $ \tmp -> do
    let r = (roleIn tmp){roleStaticSeeds = [Follow.SeedWords ["--path", tmp </> "static"]]}
    writeFile r.roleBootDocument "{\"salmon\": 1"
    withSupervisor r $ do
        (ok, ls) <- ask r ["status"]
        assertBool ("status answers: " <> show ls) ok
        waitFor "the static seed's file" (doesFileExist (tmp </> "static"))
        (okH, lsH) <- ask r ["history"]
        assertBool ("history shows the boot declaration: " <> show lsH) (okH && any (isInfixOf "boot") lsH)

staticSeeds :: Assertion
staticSeeds = withSocketDir $ \tmp -> do
    let out = tmp </> "static"
        r = (roleIn tmp){roleStaticSeeds = [Follow.SeedWords ["--path", out]]}
    withSupervisor r $ do
        waitFor "the static seed's file" (doesFileExist out)
        (ok, _) <- ask r ["status"]
        assertBool "status answers" ok
