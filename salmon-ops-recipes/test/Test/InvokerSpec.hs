{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Coverage for 'Invoker', 'asSelf' and 'withInvoker' (step 2 of L1 in
@specs/multi-user-privilege-separation.md@), through which every
'Salmon.Builtin.Nodes.Binary.withBinary' now goes.

What 'asSelf' must keep is pinned against the shape 'withBinary' has always
made (one 'Connect' of the binary's node before the node's own
predecessors, nothing else), and by running real children through it: the
command exactly as rendered, the given bytes on a pipe for stdin, a non-zero
exit thrown. An identity switch is observed without running any wrapper: a
reporter that throws on 'CommandStart' stops the command before a process is
created.

The owner's two decisions of 2026-12-17 are pinned too: a node run as
another identity carries a @runs as …@ note, and one run as self renders
exactly as before (a QuickCheck property over every @withInvoker*@); a
wrapper that refuses is 'WrapperFailed', not 'CommandFailed', checked with
the real @runuser@ and @setpriv@ refusing a caller that is not root (skipped
when the suite runs as root or the wrapper is absent).
-}
module Test.InvokerSpec (tests) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (Exception, throwIO, try)
import Data.Dynamic (toDyn)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.Posix.User (getRealUserID)
import System.Process (CmdSpec (..), CreateProcess (..), StdStream (..), proc)
import System.IO (hPutStrLn, stderr)
import Test.QuickCheck (Gen, Property, counterexample, elements, forAll, listOf, oneof, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension, Op, Track', dynamics, evalDeps, help, nodeps, notes, op, ref, up)
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), CommandFailed (..), CommandIO (..), Report (..))
import Salmon.Builtin.Nodes.RunAs
import Salmon.Builtin.Nodes.User (Group (..), User (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.Graph (Graph (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), silent)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Binary.Invoker"
        [ testGroup
            "asSelf is the identity invoker"
            [ testCase "the graph is the binary connected before the node's own predecessors, nothing else" asSelfShape
            , testCase "a RunAsSelf invoker never runs its identity track" selfIgnoresIdentity
            , testCase "the command runs as rendered, stdin on a pipe, output captured" asSelfRuns
            , testCase "a non-zero exit is still thrown as CommandFailed" asSelfThrows
            ]
        , testGroup
            "another identity"
            [ testCase "its provisioning is a predecessor beside the binary" otherShape
            , testCase "the command is rendered under the wrapper, nothing else changed" otherRenders
            ]
        , testGroup
            "the runs-as note"
            [ testProperty "run as self, every withInvoker* node renders exactly as the bare node" prop_selfRendersAsBefore
            , testProperty "run as another identity, only a runs-as note is appended" prop_otherAppendsNote
            , testCase "the note's text" runsAsNoteText
            , testCase "the note is on the node only, not on the binary or the identity" noteOnNodeOnly
            , testCase "nested invokers on one node note it once" noteOnce
            ]
        , testGroup
            "a failed wrapper is not a failed command"
            [ testCase "wrapperRefused reads the wrapper's own first line" wrapperRefusedCases
            , testCase "the public text names the identity and never what was printed" wrapperFailedText
            , testCase "runuser refusing a caller that is not root is WrapperFailed" (realRefusal "runuser" (RunAsUser ViaRunuser (User "nobody")))
            , testCase "setpriv refusing a caller that is not root is WrapperFailed" (realRefusal "setpriv" (RunAsUser (ViaSetpriv (Group "nogroup")) (User "nobody")))
            ]
        ]

-------------------------------------------------------------------------------

-- | A node (its shorthand and 'Ref', or @-@ for an actionless vertex) and its predecessors.
data Shape = Shape Text (Graph Shape)
    deriving (Eq, Show)

shape :: Op -> Shape
shape o = go (evalDeps o)
  where
    go (x :< g) = Shape (label x) (fmap go g)
    label :: Op -> Text
    label x = case x.node of
        Actionless -> "-"
        Actions a -> a.shorthand <> " " <> Text.pack (show a.extension.ref)

leaf :: Op -> Shape
leaf o = Shape (case shape o of Shape l _ -> l) (Vertices [])

binary :: Track' (Binary "sh")
binary = Track (const binaryNode)

binaryNode :: Op
binaryNode = op "binary" nodeps $ \a -> a{ref = mkRef "binary" ("sh" :: Text)}

identity :: Track' RunAs
identity = Track identityNode

identityNode :: RunAs -> Op
identityNode r = op "identity" nodeps $ \a -> a{ref = mkRef "identity" (describeRunAs r)}

sh :: Command "sh" [String]
sh = Command (proc "sh")

probe :: Invoker "sh" -> [String] -> ByteString -> Reporter Report -> Op
probe inv args stdin rep =
    withInvokerStdin inv sh args stdin $ \runIt ->
        op "probe" nodeps $ \a ->
            a
                { ref = mkRef "probe" args
                , help = "a probe"
                , up = runIt rep
                }

upOf :: Op -> IO ()
upOf o = case o.node of
    Actions a -> a.extension.up
    Actionless -> assertFailure "the probe has no action"

-- | The report under the 'Requested' every report from a node is wrapped in.
unwrap :: Report -> Report
unwrap (Requested _ r) = unwrap r
unwrap r = r

nobody :: RunAs
nobody = RunAsUser ViaRunuser (User "nobody")

-------------------------------------------------------------------------------

asSelfShape :: IO ()
asSelfShape = do
    let o = probe (asSelf binary) ["-c", "true"] "" silent
    assertEqual
        "what withBinary has always made: the binary, Connect-ed before nodeps"
        (Shape (rootLabel o) (Connect (Vertices [leaf binaryNode]) (Vertices [])))
        (shape o)
  where
    rootLabel o = case shape o of Shape l _ -> l

selfIgnoresIdentity :: IO ()
selfIgnoresIdentity = do
    let viaSelf = probe (Invoker binary RunAsSelf identity) ["-c", "true"] "" silent
        viaAsSelf = probe (asSelf binary) ["-c", "true"] "" silent
    assertEqual "the same graph as asSelf's" (shape viaAsSelf) (shape viaSelf)

asSelfRuns :: IO ()
asSelfRuns = do
    seen <- newIORef []
    let args = ["-c", "readlink /proc/self/fd/0; cat"]
        rep = ReporterM (\r -> modifyIORef' seen (unwrap r :))
    upOf (probe (asSelf binary) args "fed by the node\n" rep)
    reports <- reverse <$> readIORef seen
    case reports of
        [CommandStart p0, CommandStopped p1 code out err] -> do
            assertEqual "started as rendered" (RawCommand "sh" args) p0.cmdspec
            assertEqual "stopped as rendered" (RawCommand "sh" args) p1.cmdspec
            assertEqual "no cwd" Nothing p0.cwd
            assertEqual "no env" Nothing p0.env
            assertEqual "exit" ExitSuccess code
            let ls = C8.lines out
            assertBool ("descriptor 0 is a pipe, not ours: " <> show ls) (case ls of l : _ -> "pipe:" `C8.isPrefixOf` l; [] -> False)
            assertEqual "the bytes given, and only them" ["fed by the node"] (drop 1 ls)
            assertEqual "nothing on stderr" "" err
        _ -> assertFailure ("expected a start and a stop, got " <> show reports)

asSelfThrows :: IO ()
asSelfThrows = do
    let args = ["-c", "echo oops >&2; exit 3"]
    res <- try (upOf (probe (asSelf binary) args "" silent))
    case res of
        Left (e :: CommandFailed) -> do
            assertEqual "the exit code" 3 e.commandFailed_exitCode
            assertEqual "the command as rendered" (RawCommand "sh" args) e.commandFailed_process.cmdspec
            assertEqual "stderr kept" "oops\n" e.commandFailed_stderr
        Right () -> assertFailure "a failing command did not throw"

otherShape :: IO ()
otherShape = do
    let o = probe (Invoker binary nobody identity) ["-c", "true"] "" silent
    case shape o of
        Shape _ g ->
            assertEqual
                "the identity, Connect-ed before the binary and nodeps"
                (Connect (Vertices [leaf (identityNode nobody)]) (Connect (Vertices [leaf binaryNode]) (Vertices [])))
                g

-- | Thrown by a reporter on 'CommandStart', before any process is created.
newtype Stopped = Stopped CreateProcess

instance Show Stopped where
    show (Stopped p) = "Stopped " <> show p.cmdspec

instance Exception Stopped

otherRenders :: IO ()
otherRenders = do
    let args = ["-c", "id -u"]
        rep = ReporterM $ \r -> case unwrap r of
            CommandStart p -> throwIO (Stopped p)
            other -> assertFailure ("a report before CommandStart: " <> show other)
    res <- try (upOf (probe (Invoker binary nobody identity) args "" rep))
    case res of
        Left (Stopped p) -> do
            assertEqual "the wrapper, the account, --, then the command verbatim" (RawCommand "runuser" (["-u", "nobody", "--", "sh"] <> args)) p.cmdspec
            assertEqual "no cwd" Nothing p.cwd
            assertEqual "no env" Nothing p.env
            assertEqual "stdin as for any command (a pipe is made when it runs)" (show Inherit) (show p.std_in)
        Right () -> assertFailure "the command was not started"

-------------------------------------------------------------------------------

genText :: Gen Text
genText = Text.pack <$> oneof [elements ["", "runs as self", "a b", "runs as nobody via runuser"], listOf (elements "ab -_.:")]

genUserRunAs :: Gen RunAs
genUserRunAs = RunAsUser <$> genMechanism <*> (User <$> genText)
  where
    genMechanism = oneof [pure ViaSudo, pure ViaRunuser, ViaSetpriv . Group <$> genText]

-- | The node a consumer returns: every field 'Dag.representative' reads, and a 'Ref'.
bare :: Text -> Text -> [Text] -> Text -> Op
bare s h ns d =
    op s nodeps $ \a -> a{ref = mkRef "probe" s, help = h, notes = ns, dynamics = [toDyn d]}

-- | One of the five ways to go through an invoker, consumer ignoring what it is handed.
data Via = ViaPlain | ViaStdin | ViaStdinAtUp | ViaArgAtUp | ViaIO
    deriving (Show, Eq, Enum, Bounded)

via :: Via -> Invoker "sh" -> Op -> Op
via v inv o = case v of
    ViaPlain -> withInvoker inv sh ["-c", "true"] (const o)
    ViaStdin -> withInvokerStdin inv sh ["-c", "true"] "x" (const o)
    ViaStdinAtUp -> withInvokerStdinAtUp inv sh ["-c", "true"] (const o)
    ViaArgAtUp -> withInvokerArgAtUp inv sh (const o)
    ViaIO -> withInvokerIO inv (CommandIO (\a () -> pure (proc "sh" a))) ["-c", "true"] (const o)

rootAct :: Op -> Maybe (Act Extension)
rootAct o = case o.node of
    Actions a -> Just a
    Actionless -> Nothing

rendered :: Op -> Maybe (Text, Dag.Representative)
rendered o = (\a -> (Text.pack (show a.extension.ref), Dag.representative a)) <$> rootAct o

prop_selfRendersAsBefore :: Property
prop_selfRendersAsBefore =
    forAll ((,,,,) <$> genText <*> genText <*> listOf genText <*> genText <*> elements [minBound .. maxBound]) $ \(s, h, ns, d, v) ->
        let o = bare s h ns d
            -- a non-trivial identity track, which RunAsSelf must never run
            through = via v (Invoker binary RunAsSelf identity) o
         in counterexample (show v) $
                rendered through === rendered o
                    .&&. shape through === Shape (rootLabel o) (Connect (Vertices [leaf binaryNode]) (Vertices []))
                    .&&. shape through === shape (via v (asSelf binary) o)
  where
    rootLabel o = case shape o of Shape l _ -> l

prop_otherAppendsNote :: Property
prop_otherAppendsNote =
    forAll ((,,,,,) <$> genUserRunAs <*> genText <*> genText <*> listOf genText <*> genText <*> elements [minBound .. maxBound]) $ \(r, s, h, ns, d, v) ->
        let o = bare s h ns d
            through = via v (Invoker binary r identity) o
            note = "runs as " <> describeRunAs r
            -- appended once: a note already there is not repeated
            withNote = if note `elem` ns then ns else ns <> [note]
            expected = (\(k, rep) -> (k, rep{Dag.repNotes = withNote})) <$> rendered o
         in counterexample (show v) $ rendered through === expected

runsAsNoteText :: IO ()
runsAsNoteText = do
    let notesOf r = fmap (\a -> a.extension.notes) (rootAct (probe (Invoker binary r identity) ["-c", "true"] "" silent))
    assertEqual "self: none" (Just []) (notesOf RunAsSelf)
    assertEqual "runuser" (Just ["runs as nobody via runuser"]) (notesOf nobody)
    assertEqual "sudo" (Just ["runs as postgres via sudo"]) (notesOf (RunAsUser ViaSudo (User "postgres")))
    assertEqual "setpriv" (Just ["runs as app via setpriv (group app)"]) (notesOf (RunAsUser (ViaSetpriv (Group "app")) (User "app")))

noteOnNodeOnly :: IO ()
noteOnNodeOnly = do
    let o = probe (Invoker binary nobody identity) ["-c", "true"] "" silent
        notesIn = go (evalDeps o)
        go :: Cofree Graph Op -> [(Text, [Text])]
        go (x :< g) = (case x.node of Actions a -> [(a.shorthand, a.extension.notes)]; Actionless -> []) <> concatMap go (toListG g)
        toListG :: Graph a -> [a]
        toListG g = case g of
            Vertices xs -> xs
            Connect a b -> toListG a <> toListG b
            Overlay a b -> toListG a <> toListG b
    assertEqual
        "the probe has the note, its predecessors do not"
        [("probe", ["runs as nobody via runuser"]), ("identity", []), ("binary", [])]
        notesIn

wrapperRefusedCases :: IO ()
wrapperRefusedCases = do
    let sudo = RunAsUser ViaSudo (User "postgres")
        setpriv = RunAsUser (ViaSetpriv (Group "g")) (User "u")
        yes msg r c e = assertBool msg (wrapperRefused r c e)
        no msg r c e = assertBool msg (not (wrapperRefused r c e))
    yes "sudo -n without a rule" sudo 1 "sudo: a password is required\n"
    yes "sudo, unknown account" sudo 1 "sudo: unknown user postgres\n"
    yes "sudo, not in sudoers" sudo 1 "lucas is not in the sudoers file.\n"
    yes "sudo, not allowed" sudo 1 "Sorry, user lucas is not allowed to execute '/bin/sh' as postgres on box.\n"
    no "sudo, the command is not found under the account" sudo 1 "sudo: psql: command not found\n"
    no "sudo, the command's own failure" sudo 1 "ERROR: relation does not exist\n"
    no "sudo, the command printed a wrapper line after its own" sudo 1 "oops\nsudo: a password is required\n"
    no "an exit of 0 is never a failure" sudo 0 "sudo: a password is required\n"
    no "another wrapper's prefix" sudo 1 "runuser: may not be used by non-root users\n"
    no "the sudo-only lines under runuser" nobody 1 "lucas is not in the sudoers file.\n"
    yes "runuser, not root" nobody 1 "runuser: may not be used by non-root users\n"
    no "runuser could not start the command" nobody 127 "runuser: failed to execute psql: No such file or directory\n"
    yes "setpriv, not root" setpriv 127 "setpriv: setresuid failed: Operation not permitted\n"
    no "setpriv could not start the command" setpriv 127 "setpriv: failed to execute psql: No such file or directory\n"
    no "self has no wrapper" RunAsSelf 1 "sudo: a password is required\n"
    no "empty stderr" sudo 1 ""

wrapperFailedText :: IO ()
wrapperFailedText = do
    let e = WrapperFailed (RunAsUser ViaSudo (User "postgres")) (WrapperRefused 1) "sudo: SECRET-BYTES"
        t = show e
    assertBool ("names the identity: " <> t) ("postgres via sudo" `Text.isInfixOf` Text.pack t)
    assertBool ("names the exit: " <> t) ("exit 1" `Text.isInfixOf` Text.pack t)
    assertBool ("says the command did not run: " <> t) ("the command did not run" `Text.isInfixOf` Text.pack t)
    assertBool ("never what was printed: " <> t) (not ("SECRET" `Text.isInfixOf` Text.pack t))
    let m = show (WrapperFailed nobody WrapperMissing "")
    assertBool ("missing: " <> m) ("runuser is not on this process's PATH" `Text.isInfixOf` Text.pack m)

{- | Runs @sh -c 'echo SECRET-ON-STDERR >&2; exit 1'@ through a real
wrapper that refuses a caller that is not root: the failure must be
'WrapperFailed', and the command (whose stderr would say so) never ran.
-}
realRefusal :: FilePath -> RunAs -> IO ()
realRefusal prog r = do
    uid <- getRealUserID
    found <- findExecutable prog
    case (uid, found) of
        (0, _) -> hPutStrLn stderr ("SKIPPED: running as root, " <> prog <> " would not refuse")
        (_, Nothing) -> hPutStrLn stderr ("SKIPPED: " <> prog <> " is not on PATH")
        _ -> do
            res <- try (upOf (probe (Invoker binary r identity) ["-c", "echo SECRET-ON-STDERR >&2; exit 1"] "" silent))
            case res of
                Left (e :: WrapperFailed) -> do
                    assertEqual "the identity" r e.wrapperFailed_runAs
                    case e.wrapperFailed_failure of
                        WrapperRefused _ -> pure ()
                        other -> assertFailure ("expected a refusal, got " <> show other)
                    assertBool "the wrapper's own line kept" ((C8.pack prog <> ": ") `C8.isPrefixOf` e.wrapperFailed_stderr)
                    assertBool "the public text has no stderr" (not ("SECRET" `Text.isInfixOf` Text.pack (show e)))
                Right () -> assertFailure (prog <> " did not refuse")

noteOnce :: IO ()
noteOnce = do
    let inv = Invoker binary nobody identity
        o = withInvoker inv sh ["-c", "true"] (\_ -> withInvoker inv sh ["-c", "false"] (\_ -> bare "probe" "a probe" [] ""))
    assertEqual "one note" (Just ["runs as nobody via runuser"]) (fmap (\a -> a.extension.notes) (rootAct o))
