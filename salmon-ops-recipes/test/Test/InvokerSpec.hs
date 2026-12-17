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
-}
module Test.InvokerSpec (tests) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (Exception, throwIO, try)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as C8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Exit (ExitCode (..))
import System.Process (CmdSpec (..), CreateProcess (..), StdStream (..), proc)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Salmon.Builtin.Extension (Op, Track', evalDeps, help, nodeps, op, ref, up)
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), CommandFailed (..), Report (..))
import Salmon.Builtin.Nodes.RunAs
import Salmon.Builtin.Nodes.User (User (..))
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
