{- | Layer 3: a supervisor replaced by what its document names, under a real
@salmon-init@ as PID 1 in a qemu guest ("Salmon.Actions.Follow.Switch",
milestone 5 of @specs\/salmon-as-init.md@), with the guest of
"Test.InitReattachVmSpec": rootless, a read-only root, a shell on the serial
console, no network but the loopback interface.

The supervisor slot runs a small script that mounts a tmpfs on @\/tmp@ (a
writable place programs may run from) and execs
@salmon-switch-role-fixture@ ("SreBox.SwitchRoleFixture"), which follows
@\/tmp\/registry@ with a cache, a key and @--follow-switch@. The binaries it is
offered are that file with a word appended, served by busybox's @httpd@ in the
guest. The documents are signed here, on the host, and copied into the
registry by the shell; @SIGHUP@ to the supervisor is what fetches them.

Two services are started by the installed binary. Then, in one boot:

1. a document signed by a stranger, a wrong digest, a missing file, a file that
   is no program, one for another machine, and one that fails its own check:
   the same supervisor process each time, and its status says why;
2. a binary that passes its check and dies as the supervisor: started three
   times, then the installed one is back with its last document;
3. the right one, whose document the installed binary cannot read: it attaches
   to both services;
4. @kill -9@ of it: PID 1 starts the installed one, which becomes it again;
5. the first document served again: refused.

After each of 2 to 5, both services are the processes they were: same pid, same
start time, one of each.

It needs @SALMON_TEST_VMS=1@ and what "Test.InitReattachVmSpec" needs, with the
static fixture at @$SALMON_SWITCH_ROLE_FIXTURE@, else the musl build of
@salmon-guest-fixtures config build --static --target
salmon-switch-role-fixture@. Skipped loudly otherwise.
-}
module Test.FollowSwitchVmSpec (tests) where

import Control.Monad (forM, unless)
import Data.Aeson (Value (..), eitherDecode, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isDigit)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Test.QuickCheck (Property, arbitrary, elements, forAll, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.Follow (mkLabel)
import Salmon.Actions.Follow.Signature (PrivateKey, generateKeyPair, publicKey, publicKeyText, signDocumentFor)
import Salmon.Actions.Follow.Switch (Named (..), binaryMember)
import Salmon.Actions.Query (digestBytes)
import Salmon.Builtin.Extension (realNoop)
import qualified Salmon.Builtin.Nodes.InitImage as InitImage
import Salmon.Reporter (silent)
import qualified SreBox.SwitchRoleFixture as Fixture
import SreBox.SwitchRoleFixture (Variant (..), variantOf, variantTail)

import Test.Harness (runUp, withTempDir)
import Test.InitReattachVmSpec (Boot (Reattach), Guest (..), Inputs (..), askShell, awaitLine, busyboxTarget, confTarget, consoleStandIn, consoleTarget, makeTree, prerequisitesWith, shellReady, supervisorEndedPid, supervisorStartedPid, withGuest)

tests :: TestTree
tests =
    testGroup
        "the supervisor replaced by what its document names (Layer 0 + Layer 3, qemu, no root)"
        [ testProperty "the fixture knows itself by the end of its file" propVariant
        , testCase "Layer 3 (qemu, serial console): refusals, a rollback, a switch, a restart, a replay; no service restarted" vmCase
        ]

propVariant :: Property
propVariant = forAll ((,) <$> (ByteString.pack <$> arbitrary) <*> elements [minBound .. maxBound]) $ \(bytes, v) ->
    variantOf (ByteString.takeEnd 64 (bytes <> "\NUL" <> variantTail v)) === v

roleTarget, startTarget :: FilePath
roleTarget = "/sbin/salmon-switch-role-fixture"
startTarget = "/sbin/start-role"

{- | What the slot runs, at every start of the supervisor. The first one
finds the first document already published.
-}
startScript :: Text
startScript =
    Text.unlines
        [ "#!/bin/busybox sh"
        , "if ! [ -d /tmp/registry ]; then"
        , "  /bin/busybox mount -t tmpfs -o mode=1777,size=420m tmpfs /tmp"
        , "  /bin/busybox mkdir /tmp/registry"
        , "  /bin/busybox cp /srv/first.json /tmp/registry/box.json"
        , "fi"
        , "exec " <> Text.pack roleTarget
        ]

conf :: Text
conf = Text.unlines ["[slot.supervisor]", "command = " <> Text.pack startTarget, "max_delay = 1s"]

type Seed = [Text]

oldSeed, newSeed :: [Seed]
oldSeed = [["--slot", "one", "--seconds", "86400"], ["--slot", "two", "--seconds", "86400"]]
newSeed = [["--sleepers", "one,two", "--lasting", "86400"]]

signedDocument :: PrivateKey -> Text -> Int -> [Seed] -> Maybe Named -> IO ByteString.ByteString
signedDocument key name day seeds binary = do
    lbl <- either (assertFailure . Text.unpack) pure (mkLabel (Text.pack Fixture.label))
    signed <-
        signDocumentFor key (Just lbl) . encode . object $
            [ "salmon" .= (1 :: Int)
            , "id" .= name
            , "published" .= ("2026-01-" <> Text.justifyRight 2 '0' (Text.pack (show day)) <> "T00:00:00Z")
            , "seeds" .= [object ["seed" .= s] | s <- seeds]
            ]
                <> ["binary" .= binaryMember (Map.fromList [("linux-x86_64", b)]) | Just b <- [binary]]
    either (assertFailure . Text.unpack) (pure . LByteString.toStrict) signed

vmCase :: Assertion
vmCase = do
    pre <- prerequisitesWith "SALMON_SWITCH_ROLE_FIXTURE" "salmon-switch-role-fixture"
    case pre of
        Left why -> hPutStrLn stderr ("SKIPPED: " <> why)
        Right inputs -> withTempDir $ \tmp -> do
            key <- generateKeyPair
            stranger <- generateKeyPair
            build <- ByteString.readFile (inSupervisor inputs)
            let root = tmp </> "root"
                served = root </> "srv"
                nameOf file bytes = Named ("http://127.0.0.1:8080/" <> file) (digestBytes (LByteString.fromStrict bytes)) (ByteString.length bytes)
                variant v = build <> variantTail v
                place file bytes = ByteString.writeFile (served </> Text.unpack file) bytes >> pure (nameOf file bytes)
                doc file k name day seeds binary = ByteString.writeFile (served </> file <> ".json") =<< signedDocument k name day seeds binary
            makeTree root
            createDirectory served
            next <- place "next" (variant Next)
            crashes <- place "crashes" (variant Crashes)
            refuses <- place "refuses" (variant Refuses)
            script <- place "script" "#!/bin/busybox sh\nexit 0\n"
            arm <- place "arm" (ByteString.take 18 build <> ByteString.pack [183, 0] <> ByteString.drop 20 build)
            doc "first" key "box@1" 1 oldSeed Nothing
            doc "stranger" stranger "box@2" 2 newSeed (Just next)
            doc "digest" key "box@3" 3 newSeed (Just next{namedDigest = Text.replicate 64 "a"})
            doc "missing" key "box@4" 4 newSeed (Just next{namedUrl = "http://127.0.0.1:8080/none"})
            doc "script" key "box@5" 5 newSeed (Just script)
            doc "arm" key "box@6" 6 newSeed (Just arm)
            doc "refuses" key "box@7" 7 newSeed (Just refuses)
            doc "crashes" key "box@8" 8 newSeed (Just crashes)
            doc "next" key "box@9" 9 newSeed (Just next)
            ok <-
                runUp . InitImage.assemble silent realNoop . InitImage.InitImage root (inInit inputs) $
                    [ InitImage.Placement (InitImage.FromHostFile (inBusybox inputs)) busyboxTarget 0o755
                    , InitImage.Placement (InitImage.FromHostFile (inSupervisor inputs)) roleTarget 0o755
                    , InitImage.Placement (InitImage.Literal startScript) startTarget 0o755
                    , InitImage.Placement (InitImage.Literal consoleStandIn) consoleTarget 0o755
                    , InitImage.Placement (InitImage.Literal conf) confTarget 0o644
                    , InitImage.Placement (InitImage.Literal (publicKeyText (publicKey key) <> "\n")) Fixture.keyPath 0o644
                    ]
            unless ok (assertFailure "the image op failed")
            withGuest inputs root Reattach (scenario (digestBytes (LByteString.fromStrict build)) (namedDigest next) (namedDigest crashes))

scenario :: Text -> Text -> Text -> Guest -> IO ()
scenario boot next crashes g = do
    (sup0, _) <- awaitLine g "the supervisor's start" 0 300 supervisorStartedPid
    slots <- forM ["one", "two"] $ \s -> do
        (p, _) <- awaitLine g ("the start of " <> Text.unpack s) 0 120 (nodeLine ["Spawned", "Started"] s)
        pure (s, p)
    at0 <- shellReady g 0
    send g "ifconfig lo 127.0.0.1 up; httpd -p 127.0.0.1:8080 -h /srv; echo served$(true)-$?"
    at1 <- expect g "served-0" at0 30
    (before, at2) <- standing at1
    (first, at3) <- status at2
    assertEqual "the installed binary, and nothing to say of it" (Just boot, Just "running", Just (Bool False)) (textAt "running" first, textAt "state" first, member "named" first)

    -- 1. what must not run does not, and the process that refuses is the same
    let refuse at (file, why) = do
            publish file
            hangUp sup0
            (_, at') <- awaitLine g (file <> ": " <> Text.unpack why) at 120 (\l -> if why `Text.isInfixOf` l then Just () else Nothing)
            (alive, at'') <- askShell g at' "sup" ("test -d /proc/" <> show sup0 <> " && echo yes")
            assertEqual (file <> ": the same supervisor") "yes" alive
            pure at''
    at4 <- refuse at3 ("stranger", "no signature verifies against any")
    at5 <-
        foldlM' at4 ["digest", "missing", "script", "arm", "refuses"] $ \at file -> do
            let why = case file of
                    "digest" -> "is not what the document signs"
                    "missing" -> "answered 404"
                    "script" -> "it is not a program"
                    "arm" -> "it is built for aarch64"
                    _ -> "it was run to check itself and failed (exit 1)" :: Text
            at' <- refuse at (file, why)
            (st, at'') <- status at'
            assertEqual (file <> ": kept") (Just boot, Just "kept") (textAt "running" st, textAt "state" st)
            assertBool (file <> ": and why: " <> show st) (maybe False (why `Text.isInfixOf`) (textAt "why" st))
            pure at''
    (after1, at6) <- standing at5
    assertEqual "the services, after the refusals" before after1

    -- 2. dies as the supervisor: three starts, then the installed one
    publish "crashes"
    hangUp sup0
    (_, at7) <- awaitLine g "the old supervisor's end" at6 120 (\l -> if supervisorEndedPid l == Just sup0 then Just () else Nothing)
    (_, at8) <- awaitLine g "the rollback" at7 120 (\l -> if "never got through its first pass" `Text.isInfixOf` l then Just () else Nothing)
    ends <- filter ("exited 7" `Text.isInfixOf`) . mapMaybe (\l -> l <$ supervisorEndedPid l) <$> linesAfter g at6
    assertEqual ("three starts: " <> show ends) 3 (length ends)
    at9 <- attachedBoth at8 slots
    (st2, at10) <- status at9
    assertEqual "back, and says so" (Just boot, Just "kept", Just crashes) (textAt "running" st2, textAt "state" st2, textAt "wanted" st2)
    (after2, at11) <- standing at10
    assertEqual "the services, after the rollback" before after2

    -- 3. the right one
    (sup1, at12) <- supervisor at11
    publish "next"
    hangUp sup1
    (_, at13) <- awaitLine g "the new binary on trial" at12 120 (\l -> if "on trial" `Text.isInfixOf` l && Text.take 12 next `Text.isInfixOf` l then Just () else Nothing)
    at14 <- attachedBoth at13 slots
    at15 <- running next at14
    (after3, at16) <- standing at15
    assertEqual "the services, after the switch" before after3

    -- 4. killed: the installed one starts, and becomes it
    (sup2, at17) <- supervisor at16
    assertBool "PID 1 started another process" (sup2 /= sup1)
    send g ("kill -9 " <> show sup2)
    at18 <- attachedBoth at17 slots
    at19 <- running next at18
    (after4, at20) <- standing at19
    assertEqual "the services, after the kill" before after4

    -- 5. an old document again
    (sup3, at21) <- supervisor at20
    publish "first"
    hangUp sup3
    (_, at22) <- awaitLine g "the replay's refusal" at21 60 (\l -> if "it was published before the one last applied" `Text.isInfixOf` l then Just () else Nothing)
    at23 <- running next at22
    (after5, at24) <- standing at23
    assertEqual "the services, at the end" before after5
    spawned <- filter ("node: Spawned" `Text.isInfixOf`) <$> linesAfter g 0
    assertEqual ("each was spawned once: " <> show spawned) 2 (length spawned)
    powerOff g at24
  where
    foldlM' z xs f = go z xs
      where
        go acc [] = pure acc
        go acc (x : rest) = f acc x >>= \acc' -> go acc' rest

    publish file = send g ("cp /srv/" <> file <> ".json /tmp/next && mv /tmp/next " <> Fixture.registryDir <> "/" <> Fixture.label <> ".json")
    hangUp :: Int -> IO ()
    hangUp pid = send g ("kill -HUP " <> show pid)

    attachedBoth at slots = do
        offs <- forM slots $ \(s, p) -> do
            (p', off) <- awaitLine g ("attached to " <> Text.unpack s) at 120 (nodeLine ["Attached", "Spawned", "Started"] s)
            assertEqual (Text.unpack s <> " is the process it was") p p'
            pure off
        pure (maximum (at : offs))

    supervisor at = do
        (v, off) <- askShell g at "suppid" "for p in /proc/[0-9]*; do case $(readlink $p/exe) in /sbin/salmon-switch*|/tmp/binaries/*) echo ${p#/proc/};; esac; done"
        case reads (Text.unpack (last (Text.words ("0 " <> v)))) of
            [(p, "")] | p > (1 :: Int) -> pure (p, off)
            _ -> assertFailure ("no supervisor: " <> show v)

    -- each service's pid and start time, and how many there are of them
    standing at = askShell g at "standing" "for p in /proc/[0-9]*; do if grep -q '^/bin/busybox.sleep.86400' $p/cmdline 2>/dev/null; then cut -d' ' -f1,4,22 $p/stat; fi; done"

    -- confirmed, both services there and up
    running digest at = go at (20 :: Int)
      where
        go from n = do
            (st, off) <- status from
            if (textAt "running" st, textAt "state" st) == (Just digest, Just "running")
                then do
                    ls <- filter ("\"kind\":\"status\"" `Text.isInfixOf`) <$> linesAfter g from
                    assertBool ("both services in its status: " <> show ls) (any (\l -> all (`Text.isInfixOf` l) ["svc-one", "svc-two"] || all (`Text.isInfixOf` l) ["\"one\"", "\"two\""] || Text.count "\"convergence\":\"converged\"" l >= 3) ls)
                    pure off
                else
                    if n <= 0
                        then assertFailure ("not confirmed as " <> Text.unpack digest <> ": " <> show st)
                        else go off (n - 1)

    -- what `ctl status` says of the binary
    status at = do
        send g (roleTarget <> " ctl status")
        awaitLine g "the binary in ctl status" at 60 $ \l -> case eitherDecode (LByteString.fromStrict (Text.encodeUtf8 (Text.dropWhile (/= '{') l))) of
            Right v | textAt "stream" v == Just "serve", textAt "kind" v == Just "binary" -> Just v
            _ -> Nothing

member :: Text -> Value -> Maybe Value
member k (Object o) = KeyMap.lookup (Key.fromText k) o
member _ _ = Nothing

textAt :: Text -> Value -> Maybe Text
textAt k v = case member k v of
    Just (String t) -> Just t
    _ -> Nothing

-- | The pid in a node report of one of these kinds about the slot.
nodeLine :: [Text] -> Text -> Text -> Maybe Int
nodeLine kinds slot l = case [r | k <- kinds, (_, hit) <- [Text.breakOn (Fixture.reportPrefix <> k <> " \"" <> slot <> "\" ") l], not (Text.null hit), Just r <- [Text.stripPrefix (Fixture.reportPrefix <> k <> " \"" <> slot <> "\" ") hit]] of
    (r : _) | ds <- Text.takeWhile isDigit r, not (Text.null ds) -> Just (read (Text.unpack ds))
    _ -> Nothing
