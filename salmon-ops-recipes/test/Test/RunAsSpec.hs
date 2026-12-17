{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.RunAs": every rendering of
'applyRunAs', as argv, and the properties the module promises (only
'cmdspec' changes, the @--@ boundary, the command verbatim after it, the
original kept, distinct identities rendering and keying distinctly). Pure:
nothing here runs a wrapper, switches identity or needs root.
-}
module Test.RunAsSpec (tests) where

import qualified Data.Text as Text
import System.Process (CmdSpec (..), CreateProcess (..), StdStream (..), proc, shell)
import Test.QuickCheck (Arbitrary (..), Gen, Property, counterexample, elements, forAll, listOf, oneof, (.&&.), (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Nodes.Binary (Command (..), CommandIO (..))
import Salmon.Builtin.Nodes.RunAs
import Salmon.Builtin.Nodes.User (Group (..), User (..))
import Salmon.Op.Ref (mkRef)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.RunAs"
        [ testGroup
            "renderings"
            [ testCase "RunAsSelf leaves the command as it was" $
                assertEqual "cmdspec" (RawCommand "psql" ["-f", "x.sql"]) (applyRunAs RunAsSelf psql).cmdspec
            , testCase "runuser" $
                assertEqual
                    "cmdspec"
                    (RawCommand "runuser" ["-u", "postgres", "--", "psql", "-f", "x.sql"])
                    (applyRunAs (RunAsUser ViaRunuser postgres) psql).cmdspec
            , testCase "sudo, never prompting" $
                assertEqual
                    "cmdspec"
                    (RawCommand "sudo" ["-n", "-u", "postgres", "--", "psql", "-f", "x.sql"])
                    (applyRunAs (RunAsUser ViaSudo postgres) psql).cmdspec
            , testCase "setpriv, with the group" $
                assertEqual
                    "cmdspec"
                    (RawCommand "setpriv" ["--reuid", "postgres", "--regid", "postgres", "--init-groups", "--", "psql", "-f", "x.sql"])
                    (applyRunAs (RunAsUser (ViaSetpriv (Group "postgres")) postgres) psql).cmdspec
            , testCase "a command starting with a dash stays after the --" $
                assertEqual
                    "cmdspec"
                    (RawCommand "runuser" ["-u", "builder", "--", "-weird", "--help"])
                    (applyRunAs (RunAsUser ViaRunuser (User "builder")) (proc "-weird" ["--help"])).cmdspec
            , testCase "a shell command becomes the wrapper running /bin/sh -c, unquoted" $
                assertEqual
                    "cmdspec"
                    (RawCommand "runuser" ["-u", "postgres", "--", "/bin/sh", "-c", "echo 'a b' && id -u"])
                    (applyRunAs (RunAsUser ViaRunuser postgres) (shell "echo 'a b' && id -u")).cmdspec
            , testCase "a shell command under sudo" $
                assertEqual
                    "cmdspec"
                    (RawCommand "sudo" ["-n", "-u", "postgres", "--", "/bin/sh", "-c", "true"])
                    (applyRunAs (RunAsUser ViaSudo postgres) (shell "true")).cmdspec
            , testCase "a shell command under setpriv" $
                assertEqual
                    "cmdspec"
                    (RawCommand "setpriv" ["--reuid", "postgres", "--regid", "dba", "--init-groups", "--", "/bin/sh", "-c", "true"])
                    (applyRunAs (RunAsUser (ViaSetpriv (Group "dba")) postgres) (shell "true")).cmdspec
            , testCase "cwd, env and streams are untouched" $ do
                let p = psql{cwd = Just "/srv/db", env = Just [("PGPORT", "5433")], std_in = CreatePipe, std_out = NoStream}
                    q = applyRunAs (RunAsUser ViaSudo postgres) p
                assertEqual "cwd" p.cwd q.cwd
                assertEqual "env" p.env q.env
                assertEqual "std_in" p.std_in q.std_in
                assertEqual "std_out" p.std_out q.std_out
            , testCase "the original command is kept beside the rewrite" $ do
                let rp = runAsProcess (RunAsUser ViaRunuser postgres) psql
                assertEqual "original" (RawCommand "psql" ["-f", "x.sql"]) rp.runAsProcess_original
                assertEqual "rewritten" (applyRunAs (RunAsUser ViaRunuser postgres) psql).cmdspec rp.runAsProcess_process.cmdspec
            , testCase "the default mechanism is runuser" $ do
                assertEqual "defaultMechanism" ViaRunuser defaultMechanism
                assertEqual "runAsUser" (RunAsUser ViaRunuser postgres) (runAsUser postgres)
            , testCase "descriptions" $ do
                assertEqual "self" "self" (describeRunAs RunAsSelf)
                assertEqual "runuser" "postgres via runuser" (describeRunAs (runAsUser postgres))
                assertEqual "sudo" "postgres via sudo" (describeRunAs (RunAsUser ViaSudo postgres))
                assertEqual "setpriv" "postgres via setpriv (group dba)" (describeRunAs (RunAsUser (ViaSetpriv (Group "dba")) postgres))
            , testCase "commandAs rewrites every rendering of a Command" $ do
                let cmd = Command (\path -> proc "psql" ["-f", path]) :: Command "psql" FilePath
                assertEqual
                    "cmdspec"
                    (RawCommand "runuser" ["-u", "postgres", "--", "psql", "-f", "y.sql"])
                    ((commandAs (runAsUser postgres) cmd).prepare "y.sql").cmdspec
            , testCase "commandIOAs rewrites a CommandIO's result" $ do
                let cmd = CommandIO (\path extra -> pure (proc "wg" [path, extra])) :: CommandIO "wg" FilePath String
                p <- (commandIOAs (RunAsUser ViaSudo (User "wg")) cmd).prepareIO "genkey" "x"
                assertEqual "cmdspec" (RawCommand "sudo" ["-n", "-u", "wg", "--", "wg", "genkey", "x"]) p.cmdspec
            ]
        , testGroup
            "properties"
            [ testProperty "RunAsSelf is the identity" prop_selfIsIdentity
            , testProperty "the command follows the first --, verbatim" prop_commandAfterBoundary
            , testProperty "a shell string is passed as one argument, untouched" prop_shellOneArgument
            , testProperty "only cmdspec changes" prop_onlyCmdspec
            , testProperty "the original cmdspec is recorded" prop_originalRecorded
            , testProperty "distinct identities render distinctly" prop_injective
            , testProperty "distinct identities key distinct Refs" prop_distinctRefs
            ]
        ]

postgres :: User
postgres = User "postgres"

psql :: CreateProcess
psql = proc "psql" ["-f", "x.sql"]

-------------------------------------------------------------------------------

-- | Names with the awkward cases in reach: empty, a leading dash, @--@, spaces.
genName :: Gen String
genName = oneof [elements ["postgres", "builder", "-u", "--", "a b", "", "root"], listOf (elements "ab-_ .$'\"")]

genArg :: Gen String
genArg = oneof [elements ["--", "-u", "-n", "--help", "", "x y"], listOf (elements "ab-= '\"$;")]

genMechanism :: Gen Mechanism
genMechanism = oneof [pure ViaSudo, pure ViaRunuser, ViaSetpriv . Group . Text.pack <$> genName]

genUserRunAs :: Gen RunAs
genUserRunAs = RunAsUser <$> genMechanism <*> (User . Text.pack <$> genName)

genRunAs :: Gen RunAs
genRunAs = oneof [pure RunAsSelf, genUserRunAs]

newtype AnyRunAs = AnyRunAs RunAs deriving (Show)
instance Arbitrary AnyRunAs where arbitrary = AnyRunAs <$> genRunAs

newtype UserRunAs = UserRunAs RunAs deriving (Show)
instance Arbitrary UserRunAs where arbitrary = UserRunAs <$> genUserRunAs

-- | A program that is never a wrapper's name, so a rendering cannot be mistaken for another's.
genRawCommand :: Gen CmdSpec
genRawCommand = RawCommand <$> elements ["psql", "cabal", "-x", "./build.sh", "/usr/bin/git"] <*> listOf genArg

genCmdSpec :: Gen CmdSpec
genCmdSpec = oneof [genRawCommand, ShellCommand <$> genArg]

withSpec :: CmdSpec -> CreateProcess
withSpec spec = (proc "unused" []){cmdspec = spec}

argvOf :: CmdSpec -> [String]
argvOf (RawCommand p as) = p : as
argvOf (ShellCommand s) = [s]

prop_selfIsIdentity :: Property
prop_selfIsIdentity = forAll genCmdSpec $ \spec ->
    (applyRunAs RunAsSelf (withSpec spec)).cmdspec === spec

prop_commandAfterBoundary :: UserRunAs -> Property
prop_commandAfterBoundary (UserRunAs r) = forAll genRawCommand $ \spec ->
    case ((applyRunAs r (withSpec spec)).cmdspec, wrapper r) of
        (RawCommand prog argv, Just (wprog, wopts)) ->
            counterexample (show argv) $
                prog === wprog
                    .&&. (take (length wopts) argv === wopts)
                    .&&. (last wopts === "--")
                    .&&. (drop (length wopts) argv === argvOf spec)
        (other, w) -> counterexample (show (other, w)) False

prop_shellOneArgument :: UserRunAs -> Property
prop_shellOneArgument (UserRunAs r) = forAll genArg $ \str ->
    case ((applyRunAs r (withSpec (ShellCommand str))).cmdspec, wrapper r) of
        (RawCommand _ argv, Just (_, wopts)) -> drop (length wopts) argv === ["/bin/sh", "-c", str]
        (other, w) -> counterexample (show (other, w)) False

prop_onlyCmdspec :: AnyRunAs -> Property
prop_onlyCmdspec (AnyRunAs r) = forAll genCmdSpec $ \spec ->
    let p = (withSpec spec){cwd = Just "/d", env = Just [("K", "v")], std_in = CreatePipe, close_fds = True, new_session = True}
        q = applyRunAs r p
     in q{cmdspec = spec} === p

prop_originalRecorded :: AnyRunAs -> Property
prop_originalRecorded (AnyRunAs r) = forAll genCmdSpec $ \spec ->
    let rp = runAsProcess r (withSpec spec)
     in (rp.runAsProcess_original === spec)
            .&&. (rp.runAsProcess_process.cmdspec === (applyRunAs r (withSpec spec)).cmdspec)

{- | Two different identities never render one command the same way: what
ran, and as whom, is recoverable from the argv alone (the wrapper's options
sit at fixed positions, so even an account named @--@ is not ambiguous).
-}
prop_injective :: AnyRunAs -> AnyRunAs -> Property
prop_injective (AnyRunAs r1) (AnyRunAs r2) = forAll genRawCommand $ \spec ->
    r1 /= r2 ==> (applyRunAs r1 (withSpec spec)).cmdspec /= (applyRunAs r2 (withSpec spec)).cmdspec

prop_distinctRefs :: AnyRunAs -> AnyRunAs -> Property
prop_distinctRefs (AnyRunAs r1) (AnyRunAs r2) =
    counterexample (show (r1, r2)) $
        (r1 == r2) === (mkRef "cmd" (r1, "psql" :: String) == mkRef "cmd" (r2, "psql" :: String))
