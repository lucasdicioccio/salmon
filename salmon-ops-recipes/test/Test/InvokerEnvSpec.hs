{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Coverage for an 'Invoker''s environment policy
("Salmon.Builtin.Nodes.RunAs.Env"): 'inheritEnv', the default, renders and
computes nothing (QuickCheck over every @withInvoker*@ and every identity);
'cleanEnv' and 'explicitEnv' resolve as documented (QuickCheck over
'resolveEnv'), render names and never values (argv, notes, 'Show'), and
reach a real child as its environment while every report carries the
'CreateProcess' without it (Layer 1, as self, no wrapper). Layer 2 runs the
rendered @runuser@ and @setpriv@ argv as root in a rootless podman
container of the guest builder image, with the environment 'resolveEnv'
computes, and a @cabal build@ as @builder@ that the image's @CABAL_DIR@
breaks under 'inheritEnv'. @sudo@ is Layer 0 only.
-}
module Test.InvokerEnvSpec (tests) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (bracket_, try)
import Control.Monad (unless, void)
import qualified Data.ByteString.Char8 as C8
import Data.Dynamic (toDyn)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hGetContents, hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (nullFileMode, setFileMode)
import System.Posix.User (getEffectiveUserID, getUserEntryForID, homeDirectory)
import qualified System.Posix.User as Posix
import System.Process (CmdSpec (..), CreateProcess (..), StdStream (..), proc, readProcessWithExitCode, waitForProcess)
import Test.QuickCheck (Gen, Property, counterexample, elements, forAll, listOf, oneof, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension, Op, Track', dynamics, evalDeps, help, nodeps, notes, op, ref, up)
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), CommandIO (..), Report (..))
import qualified Salmon.Builtin.Nodes.Cabal as Cabal
import qualified Salmon.Builtin.Nodes.Podman as Podman
import Salmon.Builtin.Nodes.RunAs
import Salmon.Builtin.Nodes.User (Group (..), User (..))
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Graph (Graph (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), silent)
import SreBox.GuestFixtures (builderTag)
import Test.Harness (freshContainerName, requireExecutable)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.RunAs.Env"
        [ testGroup
            "inheritEnv is the default and changes nothing"
            [ testProperty "applyRunAsEnv r inheritEnv is applyRunAs r" prop_inheritRenders
            , testProperty "an inheritEnv invoker renders every withInvoker* node as the invoker without a policy" prop_inheritNode
            , testCase "Invoker b r i carries inheritEnv" (assertBool "inherit" (isInheritEnv (Invoker binary nobody identity).invoker_env))
            ]
        , testGroup
            "resolution"
            [ testProperty "one entry per name, sorted" prop_resolveUnique
            , testProperty "set names have their last value, unset names are gone" prop_resolveSetUnset
            , testProperty "a clean base keeps only the allowed, identity and set names" prop_resolveClean
            , testProperty "every value comes from salmon's, the account or a set" prop_resolveProvenance
            , testProperty "the identity variables are the account's unless unset or set" prop_resolveIdentity
            , testProperty "an explicit policy with nothing to do is salmon's environment, first entry winning" prop_resolveNothing
            ]
        , testGroup
            "rendering: names, never values"
            [ testCase "each mechanism keeps the environment it is given" wrapperArgv
            , testProperty "no value in argv, the note or Show" prop_noValues
            , testProperty "a controlled policy only appends its note (after the identity's); the Ref and graph are unchanged" prop_controlledNode
            , testCase "the note's text" noteText
            , testCase "invalid names and the failure text" invalid
            ]
        , testGroup
            "Layer 1: real children, as self"
            [ testCase "cleanEnv: the child gets the allowed names and the account's HOME/USER/LOGNAME; reports carry no env" cleanAsSelf
            , testCase "explicitEnv over the command's own env: set, unset, caller identity kept" explicitOverCommandEnv
            , testCase "withInvokerIO applies the policy" ioAsSelf
            , testCase "an invalid name fails before anything is started" invalidBeforeStart
            , testCase "an unknown account fails before the wrapper is started" unknownAccount
            , testCase "EnvFromFile: the file's bytes, read at each start, in no report or note" fromFileAsSelf
            , testCase "EnvFromFile: a missing file or a NUL fails before anything starts, naming the path only" fromFileFailures
            ]
        , testCase "Layer 2: runuser -m and setpriv pass the computed environment; cabal build as builder" layer2
        ]

-------------------------------------------------------------------------------

binary :: Track' (Binary "sh")
binary = Track (const binaryNode)

binaryNode :: Op
binaryNode = op "binary" nodeps $ \a -> a{ref = mkRef "binary" ("sh" :: Text)}

identity :: Track' RunAs
identity = Track $ \r -> op "identity" nodeps $ \a -> a{ref = mkRef "identity" (describeRunAs r)}

nobody :: RunAs
nobody = RunAsUser ViaRunuser (User "nobody")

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

rootAct :: Op -> Maybe (Act Extension)
rootAct o = case o.node of
    Actions a -> Just a
    Actionless -> Nothing

rendered :: Op -> Maybe (Text, Dag.Representative)
rendered o = (\a -> (Text.pack (show a.extension.ref), Dag.representative a)) <$> rootAct o

bare :: Text -> [Text] -> Op
bare s ns = op s nodeps $ \a -> a{ref = mkRef "probe" s, help = "a probe", notes = ns, dynamics = [toDyn s]}

data Via = ViaPlain | ViaStdin | ViaStdinAtUp | ViaArgAtUp | ViaIO
    deriving (Show, Eq, Enum, Bounded)

sh :: Command "sh" [String]
sh = Command (proc "sh")

via :: Via -> Invoker "sh" -> Op -> Op
via v inv o = case v of
    ViaPlain -> withInvoker inv sh ["-c", "true"] (const o)
    ViaStdin -> withInvokerStdin inv sh ["-c", "true"] "x" (const o)
    ViaStdinAtUp -> withInvokerStdinAtUp inv sh ["-c", "true"] (const o)
    ViaArgAtUp -> withInvokerArgAtUp inv sh (const o)
    ViaIO -> withInvokerIO inv (CommandIO (\a () -> pure (proc "sh" a))) ["-c", "true"] (const o)

-------------------------------------------------------------------------------
-- Generators.

genName :: Gen String
genName = elements ["PATH", "HOME", "USER", "LOGNAME", "CABAL_DIR", "LANG", "A", "B", "SECRETISH"]

-- | Values that are easy to spot: every one contains @VALUE-@.
genValue :: Gen String
genValue = ("VALUE-" <>) <$> listOf (elements "xyz0/ =,")

genCaller :: Gen [(String, String)]
genCaller = listOf ((,) <$> genName <*> genValue)

genSpec :: Gen EnvSpec
genSpec =
    EnvSpec
        <$> oneof [pure FromCaller, OnlyFromCaller <$> listOf genName]
        <*> elements [True, False]
        <*> listOf genName
        <*> listOf ((,) <$> genName <*> genValue)
        <*> listOf (EnvFromFile <$> genName <*> elements ["/run/secrets/a", "/run/secrets/b"])

{- | What 'envAtSpawn' would have read for each 'EnvFromFile' of a spec, for
the pure properties: spotted by @VALUE-@ like the literal values.
-}
fileValues :: EnvSpec -> [String]
fileValues s = ["VALUE-file-" <> f.envFromFile_name <> "-" <> f.envFromFile_path | f <- s.envSpec_fromFile]

resolve :: EnvSpec -> Maybe AccountVars -> [(String, String)] -> [(String, String)]
resolve s = resolveEnv s `flip` fileValues s

-- | Every name a spec sets, literal and from files, with its value, in the order they apply.
allSets :: EnvSpec -> [(String, String)]
allSets s = s.envSpec_set <> zip (fmap (.envFromFile_name) s.envSpec_fromFile) (fileValues s)

genAcct :: Gen (Maybe AccountVars)
genAcct = oneof [pure Nothing, Just <$> (AccountVars <$> elements ["builder", "postgres"] <*> elements ["/home/builder", "/var/lib/postgresql"])]

genRunAs :: Gen RunAs
genRunAs =
    oneof
        [ pure RunAsSelf
        , RunAsUser <$> oneof [pure ViaSudo, pure ViaRunuser, ViaSetpriv . Group <$> elements ["g", "builder"]] <*> (User <$> elements ["builder", "postgres"])
        ]

genCmd :: Gen CmdSpec
genCmd = oneof [RawCommand <$> elements ["sh", "/usr/bin/env", "-x"] <*> listOf (elements ["-c", "a b", "--", ""]), ShellCommand <$> elements ["", "echo $HOME", "a; b"]]

-------------------------------------------------------------------------------
-- inheritEnv.

prop_inheritRenders :: Property
prop_inheritRenders =
    forAll ((,) <$> genRunAs <*> genCmd) $ \(r, c) ->
        let p = (proc "x" []){cmdspec = c}
            a = applyRunAsEnv r inheritEnv p
            b = applyRunAs r p
         in show a.cmdspec === show b.cmdspec .&&. show a === show b

prop_inheritNode :: Property
prop_inheritNode =
    forAll ((,,,) <$> genRunAs <*> elements ["p", "q"] <*> listOf (elements ["n", "runs as nobody via runuser"]) <*> elements [minBound .. maxBound]) $ \(r, s, ns, v) ->
        let o = bare s ns
            plain = via v (Invoker binary r identity) o
            explicit = via v (withEnvPolicy inheritEnv (InvokerWith binary r identity (cleanEnv ["PATH"]) inheritCwd)) o
         in counterexample (show v) $ rendered explicit === rendered plain .&&. shape explicit === shape plain

-------------------------------------------------------------------------------
-- Resolution.

prop_resolveUnique :: Property
prop_resolveUnique =
    forAll ((,,) <$> genSpec <*> genAcct <*> genCaller) $ \(s, a, c) ->
        let ks = fmap fst (resolve s a c) in ks === nub (sort ks)

prop_resolveSetUnset :: Property
prop_resolveSetUnset =
    forAll ((,,) <$> genSpec <*> genAcct <*> genCaller) $ \(s, a, c) ->
        let out = Map.fromList (resolve s a c)
            lastSet = Map.fromList (allSets s)
         in counterexample (show (Map.toList out)) $
                all (\(k, v) -> Map.lookup k out == Just v) (Map.toList lastSet)
                    && all (\k -> Map.member k lastSet || not (Map.member k out)) s.envSpec_unset

prop_resolveClean :: Property
prop_resolveClean =
    forAll ((,,,) <$> listOf genName <*> genSpec <*> genAcct <*> genCaller) $ \(allow, s0, a, c) ->
        let s = s0{envSpec_base = OnlyFromCaller allow}
            allowed k = k `elem` allow || k `elem` fmap fst (allSets s) || (s.envSpec_targetIdentity && isJust a && k `elem` identityNames)
         in all (allowed . fst) (resolve s a c)

prop_resolveProvenance :: Property
prop_resolveProvenance =
    forAll ((,,) <$> genSpec <*> genAcct <*> genCaller) $ \(s, a, c) ->
        let fromSet k v = Map.lookup k (Map.fromList (allSets s)) == Just v
            fromAcct k v = case a of
                Just acct | s.envSpec_targetIdentity -> (k == "HOME" && v == acct.account_home) || (k `elem` ["USER", "LOGNAME"] && v == acct.account_name)
                _ -> False
            fromCaller k v = lookup k c == Just v
         in all (\(k, v) -> fromSet k v || fromAcct k v || fromCaller k v) (resolve s a c)

prop_resolveIdentity :: Property
prop_resolveIdentity =
    forAll ((,,) <$> genSpec <*> genAcct <*> genCaller) $ \(s0, a, c) ->
        let s = s0{envSpec_targetIdentity = True}
            out = resolve s a c
            untouched k = k `notElem` s.envSpec_unset && k `notElem` fmap fst (allSets s)
         in case a of
                Nothing -> counterexample "no account: nothing added" (all (\(k, v) -> lookup k c == Just v || k `elem` fmap fst (allSets s)) out)
                Just acct ->
                    (if untouched "HOME" then lookup "HOME" out === Just acct.account_home else lookup "HOME" out === lookup "HOME" out)
                        .&&. (if untouched "USER" then lookup "USER" out === Just acct.account_name else lookup "USER" out === lookup "USER" out)
                        .&&. (if untouched "LOGNAME" then lookup "LOGNAME" out === Just acct.account_name else lookup "LOGNAME" out === lookup "LOGNAME" out)

prop_resolveNothing :: Property
prop_resolveNothing =
    forAll ((,) <$> genAcct <*> genCaller) $ \(a, c) ->
        resolveEnv (EnvSpec FromCaller False [] [] []) a [] c === Map.toList (Map.fromListWith (\_ old -> old) c)

-------------------------------------------------------------------------------
-- Rendering.

argvOf :: RunAs -> EnvPolicy -> [String] -> CmdSpec
argvOf r pol args = (applyRunAsEnv r pol (proc "cabal" args)).cmdspec

wrapperArgv :: IO ()
wrapperArgv = do
    let builder = User "builder"
        clean = cleanEnv ["PATH", "LANG"]
        expl = explicitEnv [("CABAL_DIR", "/home/builder/.cabal")] ["CABAL_CONFIG"]
    assertEqual "runuser keeps it with -m" (RawCommand "runuser" ["-m", "-u", "builder", "--", "cabal", "build"]) (argvOf (RunAsUser ViaRunuser builder) clean ["build"])
    assertEqual "runuser, inherit: as before" (RawCommand "runuser" ["-u", "builder", "--", "cabal", "build"]) (argvOf (RunAsUser ViaRunuser builder) inheritEnv ["build"])
    assertEqual
        "setpriv never touches it"
        (RawCommand "setpriv" ["--reuid", "builder", "--regid", "builder", "--init-groups", "--", "cabal", "build"])
        (argvOf (RunAsUser (ViaSetpriv (Group "builder")) builder) clean ["build"])
    assertEqual
        "sudo, clean: the names it may keep"
        (RawCommand "sudo" ["-n", "--preserve-env=HOME,LANG,LOGNAME,PATH,USER", "-u", "builder", "--", "cabal", "build"])
        (argvOf (RunAsUser ViaSudo builder) clean ["build"])
    assertEqual
        "sudo, clean, an unset name that is not set is not kept"
        (RawCommand "sudo" ["-n", "--preserve-env=PATH", "-u", "builder", "--", "cabal"])
        (argvOf (RunAsUser ViaSudo builder) (keepingCallerIdentity (unsettingEnv ["LANG"] clean)) [])
    assertEqual
        "sudo, explicit over salmon's: all of it"
        (RawCommand "sudo" ["-n", "--preserve-env", "-u", "builder", "--", "cabal"])
        (argvOf (RunAsUser ViaSudo builder) expl [])
    assertEqual
        "sudo, clean, a name set from a file is kept"
        (RawCommand "sudo" ["-n", "--preserve-env=PATH,TOKEN", "-u", "builder", "--", "cabal"])
        (argvOf (RunAsUser ViaSudo builder) (settingEnvFromFiles [EnvFromFile "TOKEN" "/run/secrets/t"] (keepingCallerIdentity (cleanEnv ["PATH"]))) [])
    assertEqual
        "runuser, a name set from a file: argv names neither it nor its path"
        (RawCommand "runuser" ["-m", "-u", "builder", "--", "cabal"])
        (argvOf (RunAsUser ViaRunuser builder) (settingEnvFromFiles [EnvFromFile "TOKEN" "/run/secrets/t"] clean) [])
    assertEqual "self: no wrapper" (RawCommand "cabal" ["build"]) (argvOf RunAsSelf clean ["build"])

genPolicy :: Gen EnvPolicy
genPolicy = oneof [pure inheritEnv, ControlledEnv <$> genSpec]

prop_noValues :: Property
prop_noValues =
    forAll ((,,) <$> genRunAs <*> genPolicy <*> genCmd) $ \(r, pol, c) ->
        let argv = case (applyRunAsEnv r pol (proc "x" []){cmdspec = c}).cmdspec of
                RawCommand p as -> p : as
                ShellCommand s -> [s]
            spot = ("VALUE-" `isInfixOf`)
         in counterexample (show argv) $
                not (any spot argv)
                    && not (maybe False (spot . Text.unpack) (describeEnvPolicy pol))
                    && not (spot (show pol))

prop_controlledNode :: Property
prop_controlledNode =
    forAll ((,,,,) <$> genRunAs <*> genSpec <*> elements ["p", "q"] <*> listOf (elements ["n", "environment: clean"]) <*> elements [minBound .. maxBound]) $ \(r, s, nm, ns, v) ->
        let o = bare nm ns
            pol = ControlledEnv s
            plain = via v (Invoker binary r identity) o
            controlled = via v (withEnvPolicy pol (Invoker binary r identity)) o
            Just envNote = describeEnvPolicy pol
            addOnce n xs = if n `elem` xs then xs else xs <> [n]
            expected = (\(k, rep) -> (k, rep{Dag.repNotes = addOnce envNote rep.repNotes})) <$> rendered plain
         in counterexample (show v) $ rendered controlled === expected .&&. shape controlled === shape plain

noteText :: IO ()
noteText = do
    assertEqual "inherit: none" Nothing (describeEnvPolicy inheritEnv)
    assertEqual "clean" (Just "environment: clean, keeping LANG, PATH; HOME, USER, LOGNAME of the target") (describeEnvPolicy (cleanEnv ["PATH", "LANG"]))
    assertEqual "clean, nothing" (Just "environment: clean") (describeEnvPolicy (keepingCallerIdentity (cleanEnv [])))
    assertEqual
        "explicit"
        (Just "environment: salmon's; HOME, USER, LOGNAME of the target; unsetting CABAL_DIR; setting CABAL_CONFIG, LANG")
        (describeEnvPolicy (explicitEnv [("LANG", "C"), ("CABAL_CONFIG", "/x")] ["CABAL_DIR"]))
    assertEqual
        "from a file: the name and the path"
        (Just "environment: clean, keeping PATH; HOME, USER, LOGNAME of the target; setting PGPASSWORD from /run/secrets/pg")
        (describeEnvPolicy (settingEnvFromFiles [EnvFromFile "PGPASSWORD" "/run/secrets/pg"] (cleanEnv ["PATH"])))
    assertEqual
        "inherit becomes explicit"
        (Just "environment: salmon's; HOME, USER, LOGNAME of the target; setting T from /t")
        (describeEnvPolicy (settingEnvFromFiles [EnvFromFile "T" "/t"] inheritEnv))
    let notesOf inv = fmap (\a -> a.extension.notes) (rootAct (via ViaPlain inv (bare "p" [])))
    assertEqual
        "the identity's note, then the policy's"
        (Just ["runs as nobody via runuser", "environment: clean, keeping PATH; HOME, USER, LOGNAME of the target"])
        (notesOf (withEnvPolicy (cleanEnv ["PATH"]) (Invoker binary nobody identity)))
    assertEqual "self: the policy's only" (Just ["environment: clean, keeping PATH; HOME, USER, LOGNAME of the target"]) (notesOf (withEnvPolicy (cleanEnv ["PATH"]) (asSelf binary)))
    let nested inv = withInvoker inv sh ["-c", "true"] (\_ -> withInvoker inv sh ["-c", "false"] (\_ -> bare "p" []))
    assertEqual
        "nested invokers note it once"
        (Just ["environment: clean"])
        (fmap (\a -> a.extension.notes) (rootAct (nested (withEnvPolicy (keepingCallerIdentity (cleanEnv [])) (asSelf binary)))))

invalid :: IO ()
invalid = do
    assertEqual "bad names" ["", "A=B", "A,B", "F=G"] (invalidNames (EnvSpec (OnlyFromCaller ["", "PATH"]) True ["A=B"] [("A,B", "VALUE-1"), ("OK", "VALUE-2")] [EnvFromFile "F=G" "/f", EnvFromFile "OK2" "/g"]))
    let t = show (EnvInvalidValue "TOKEN")
    assertBool t ("TOKEN" `isInfixOf` t && "did not run" `isInfixOf` t)
    let u = show (EnvNoAccount "builder")
    assertBool u ("builder" `isInfixOf` u)

-------------------------------------------------------------------------------
-- Layer 1.

-- | What a probe saw: its reports, unwrapped.
collect :: IO (Reporter Report, IO [Report])
collect = do
    seen <- newIORef []
    pure (ReporterM (\r -> modifyIORef' seen (unwrap r :)), reverse <$> readIORef seen)
  where
    unwrap (Requested _ r) = unwrap r
    unwrap r = r

envProbe :: Invoker "env" -> Command "env" () -> Reporter Report -> Op
envProbe inv cmd rep =
    withInvoker inv cmd () $ \runIt ->
        op "probe" nodeps $ \a -> a{ref = mkRef "probe" ("env" :: Text), up = runIt rep}

envBinary :: Track' (Binary "env")
envBinary = Track (const (op "binary" nodeps (\a -> a{ref = mkRef "binary" ("env" :: Text)})))

upOf :: Op -> IO ()
upOf o = case o.node of
    Actions a -> a.extension.up
    Actionless -> assertFailure "no action"

parseEnv :: C8.ByteString -> [(String, String)]
parseEnv = fmap ((\(k, v) -> (k, drop 1 v)) . break (== '=') . C8.unpack) . C8.lines

-- | The reports of one run of @env@, which must be a start and a stop with no @env@ in either.
envSeen :: [Report] -> IO [(String, String)]
envSeen reports = case reports of
    [CommandStart p0, CommandStopped p1 code out _] -> do
        assertEqual "exit" ExitSuccess code
        assertEqual "CommandStart carries no env" Nothing p0.env
        assertEqual "CommandStopped carries no env" Nothing p1.env
        pure (parseEnv out)
    _ -> assertFailure ("expected a start and a stop, got " <> show reports) >> pure []

cleanAsSelf :: IO ()
cleanAsSelf = do
    me <- getEffectiveUserID >>= getUserEntryForID
    (rep, seen) <- collect
    -- "env" by name, with no PATH in the child's environment: the program is found on salmon's PATH
    upOf (envProbe (withEnvPolicy (cleanEnv ["NO_SUCH_VAR_IN_SALMON_TEST"]) (asSelf envBinary)) (Command (\() -> proc "env" [])) rep)
    got <- seen >>= envSeen
    assertEqual "only the account's identity" [("HOME", homeDirectory me), ("LOGNAME", Posix.userName me), ("USER", Posix.userName me)] (sort got)

explicitOverCommandEnv :: IO ()
explicitOverCommandEnv = do
    (rep, seen) <- collect
    let cmd = Command (\() -> (proc "/usr/bin/env" []){env = Just [("KEEP", "1"), ("DROP", "2"), ("CABAL_DIR", "/root/.cabal"), ("HOME", "/root")]})
        pol = keepingCallerIdentity (explicitEnv [("CABAL_DIR", "/home/builder/.cabal"), ("NEW", "x")] ["DROP"])
    upOf (envProbe (withEnvPolicy pol (asSelf envBinary)) cmd rep)
    reports <- seen
    case reports of
        [CommandStart p0, CommandStopped _ code out _] -> do
            assertEqual "exit" ExitSuccess code
            assertEqual "the report keeps the command's own env, as rendered" (Just [("KEEP", "1"), ("DROP", "2"), ("CABAL_DIR", "/root/.cabal"), ("HOME", "/root")]) p0.env
            assertEqual "the child's" [("CABAL_DIR", "/home/builder/.cabal"), ("HOME", "/root"), ("KEEP", "1"), ("NEW", "x")] (sort (parseEnv out))
        _ -> assertFailure (show reports)

ioAsSelf :: IO ()
ioAsSelf = do
    out <- newIORef ""
    let cmd = CommandIO (\() () -> pure (proc "env" []){std_out = CreatePipe})
        pol = keepingCallerIdentity (cleanEnv [])
        o = withInvokerIO (withEnvPolicy (settingEnv [("ONLY", "this")] pol) (asSelf envBinary)) cmd () $ \start ->
            op "probe" nodeps $ \a ->
                a
                    { up = do
                        (_, Just h, _, ph) <- start ()
                        s <- hGetContents h
                        length s `seq` modifyIORef' out (const s)
                        void (waitForProcess ph)
                    }
    upOf o
    got <- readIORef out
    assertEqual "only the set name" "ONLY=this\n" got

invalidBeforeStart :: IO ()
invalidBeforeStart = do
    (rep, seen) <- collect
    res <- try (upOf (envProbe (withEnvPolicy (explicitEnv [("A=B", "VALUE-x")] []) (asSelf envBinary)) (Command (\() -> proc "env" [])) rep))
    case res of
        Left (e :: EnvPolicyFailed) -> assertBool (show e) (not ("VALUE-" `isInfixOf` show e))
        Right () -> assertFailure "an invalid name was started"
    seen >>= assertEqual "nothing reported" 0 . length

unknownAccount :: IO ()
unknownAccount = do
    (rep, seen) <- collect
    let r = RunAsUser ViaRunuser (User "salmon-no-such-account")
    res <- try (upOf (envProbe (withEnvPolicy (cleanEnv ["PATH"]) (Invoker envBinary r ignoreIdentity)) (Command (\() -> proc "env" [])) rep))
    case res of
        Left (e :: EnvPolicyFailed) -> assertBool (show e) ("salmon-no-such-account" `isInfixOf` show e)
        Right () -> assertFailure "an unknown account was started"
    seen >>= assertEqual "no wrapper started" 0 . length
  where
    ignoreIdentity = Track (const (op "identity" nodeps id))

-- | A value that must never show: with a byte that is not UTF-8, to check it reaches the child as it is.
secretBytes :: C8.ByteString
secretBytes = C8.pack "s3cr3t-\xff-in-file"

fromFileAsSelf :: IO ()
fromFileAsSelf = withSystemTempDirectory "salmon-envfile" $ \dir -> do
    let path = dir </> "token"
        pol =
            settingEnvFromFiles [EnvFromFile "TOKEN" path] $
                keepingCallerIdentity (explicitEnv [("TOKEN", "literal-loses")] [])
        fileOnly = settingEnvFromFiles [EnvFromFile "TOKEN" path] (keepingCallerIdentity (cleanEnv []))
        probe = envProbe (withEnvPolicy fileOnly (asSelf envBinary))
        secret = C8.unpack secretBytes
        leaks str = "s3cr3t" `isInfixOf` str
        runOnce = do
            (rep, seen) <- collect
            let o = probe (Command (\() -> proc "env" [])) rep
            upOf o
            reports <- seen
            -- the reported commands carry no value (the child's own stdout, here env printing it, does:
            -- what a command prints is its own, and stays captured)
            assertBool "no reported command shows the value" (not (leaks (show [p | CommandStart p <- reports] <> show [p | CommandStopped p _ _ _ <- reports])))
            got <- envSeen reports
            pure (o, got)
    C8.writeFile path (secretBytes <> "\n")
    (o, got) <- runOnce
    assertEqual "the file's bytes, the trailing newline dropped" [("TOKEN", secret)] got
    let noteOf = maybe [] (\a -> a.extension.notes) (rootAct o)
    assertEqual "the note names the variable and the path" ["environment: clean; setting TOKEN from " <> Text.pack path] noteOf
    assertBool "Show names the path, not the value" (let t = show pol in path `isInfixOf` t && not (leaks t))
    -- read again at each start: a changed file is the next start's value
    C8.writeFile path "s3cr3t-rotated\r\n"
    (_, got2) <- runOnce
    assertEqual "the new content, CRLF dropped" [("TOKEN", "s3cr3t-rotated")] got2
    -- over a literal set of the same name, the file wins
    (rep, seen) <- collect
    upOf (envProbe (withEnvPolicy pol (asSelf envBinary)) (Command (\() -> proc "env" [])) rep)
    got4 <- seen >>= envSeen
    assertEqual "over explicitEnv's literal" (Just "s3cr3t-rotated") (lookup "TOKEN" got4)

fromFileFailures :: IO ()
fromFileFailures = withSystemTempDirectory "salmon-envfile" $ \dir -> do
    let missing = dir </> "absent"
        nul = dir </> "nul"
    C8.writeFile nul "s3cr3t\0after"
    let attempt path = do
            (rep, seen) <- collect
            let pol = settingEnvFromFiles [EnvFromFile "TOKEN" path] (cleanEnv ["PATH"])
            res <- try (upOf (envProbe (withEnvPolicy pol (asSelf envBinary)) (Command (\() -> proc "env" [])) rep))
            n <- length <$> seen
            assertEqual "nothing started or reported" 0 n
            case res of
                Left (e :: EnvPolicyFailed) -> pure e
                Right () -> assertFailure ("started with " <> path) >> fail "unreachable"
    e1 <- attempt missing
    case e1 of
        EnvFileUnreadable "TOKEN" p _ -> assertEqual "the path" missing p
        _ -> assertFailure (show e1)
    assertBool (show e1) (missing `isInfixOf` show e1 && "TOKEN" `isInfixOf` show e1 && "did not run" `isInfixOf` show e1)
    e2 <- attempt nul
    case e2 of
        EnvFileInvalidValue "TOKEN" p -> assertEqual "the path" nul p
        _ -> assertFailure (show e2)
    assertBool (show e2) (nul `isInfixOf` show e2 && not ("s3cr3t" `isInfixOf` show e2))
    -- unreadable: mode 000, which only root reads anyway
    uid <- getEffectiveUserID
    if uid == 0
        then hPutStrLn stderr "SKIPPED: an unreadable file, as root"
        else do
            let locked = dir </> "locked"
            C8.writeFile locked "s3cr3t-locked"
            setFileMode locked nullFileMode
            e3 <- attempt locked
            case e3 of
                EnvFileUnreadable "TOKEN" p _ -> assertEqual "the path" locked p
                _ -> assertFailure (show e3)
            assertBool (show e3) (locked `isInfixOf` show e3 && not ("s3cr3t" `isInfixOf` show e3))

-------------------------------------------------------------------------------
-- Layer 2.

layer2 :: IO ()
layer2 = requireExecutable "podman" $ do
    (present, _, _) <- readProcessWithExitCode "podman" ["image", "exists", Text.unpack builderTag] ""
    case present of
        ExitFailure _ -> hPutStrLn stderr ("SKIPPED: " <> Text.unpack builderTag <> " is not built here (SreBox.GuestFixtures)")
        ExitSuccess -> do
            c <- Text.unpack . Podman.getContainerName <$> freshContainerName
            bracket_ (start c) (stopBox c) (scenario c)
  where
    start c = podman ["run", "-d", "--rm", "--network", "none", "--name", c, Text.unpack builderTag, "sleep", "infinity"]
    stopBox c = void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", c] "")
    podman args = do
        (code, out, err) <- readProcessWithExitCode "podman" args ""
        unless (code == ExitSuccess) (assertFailure ("podman " <> unwords args <> ": " <> show code <> "\n" <> out <> err))
        pure out
    -- what salmon would start: the wrapper argv, in the cwd, with exactly this environment
    exec :: String -> [(String, String)] -> CreateProcess -> IO (ExitCode, String, String)
    exec c envList p = case p.cmdspec of
        RawCommand prog args ->
            readProcessWithExitCode "podman" (["exec"] <> maybe [] (\d -> ["-w", d]) p.cwd <> [c, "env", "-i"] <> fmap (\(k, v) -> k <> "=" <> v) envList <> [prog] <> args) ""
        ShellCommand s -> assertFailure ("a shell command: " <> s) >> pure (ExitFailure 1, "", "")
    scenario c = do
        void . podman $
            ["exec", c, "sh", "-c"]
                <> [ unlines
                        [ "set -e"
                        , "useradd -m builder"
                        , "mkdir -p /srv/app && cd /srv/app"
                        , "printf 'cabal-version: 2.4\\nname: app\\nversion: 0.1\\nexecutable app\\n  main-is: Main.hs\\n  build-depends: base\\n  default-language: Haskell2010\\n' > app.cabal"
                        , "echo 'main = putStrLn \"hi\"' > Main.hs"
                        , "chown -R builder /srv/app"
                        , "mkdir -p /home/builder/.cabal && echo 'jobs: 1' > /home/builder/.cabal/config && chown -R builder /home/builder/.cabal"
                        ]
                   ]
        -- salmon's environment in that box: root's, with the image's CABAL_DIR
        caller <- parseEnv . C8.pack <$> podman ["exec", c, "env"]
        assertBool "the image sets CABAL_DIR" (isJust (lookup "CABAL_DIR" caller))
        let builder = User "builder"
            acct = Just (AccountVars "builder" "/home/builder")
            clean = cleanEnv ["PATH"]
            ControlledEnv spec = clean
            computed = resolveEnv spec acct [] caller
            envCmd = proc "env" []
        assertEqual "computed" ["HOME", "LOGNAME", "PATH", "USER"] (fmap fst computed)
        -- 1. runuser -m and setpriv hand the command exactly the computed environment
        let mechs = [RunAsUser ViaRunuser builder, RunAsUser (ViaSetpriv (Group "builder")) builder]
        mapM_
            ( \r -> do
                (code, out, err) <- exec c computed (applyRunAsEnv r clean envCmd)
                assertEqual (show r <> ": " <> err) ExitSuccess code
                assertEqual (show r) computed (sort (parseEnv (C8.pack out)))
            )
            mechs
        -- 2. what inheritEnv gives under runuser: the image's CABAL_DIR reaches the account
        (_, inh, _) <- exec c caller (applyRunAsEnv (RunAsUser ViaRunuser builder) inheritEnv envCmd)
        assertEqual "inherit: root's CABAL_DIR" (lookup "CABAL_DIR" caller) (lookup "CABAL_DIR" (parseEnv (C8.pack inh)))
        -- 3. cabal build as builder: fails under inheritEnv, succeeds under cleanEnv ["PATH"]
        let build = prepare Cabal.cabalRun (Cabal.Build [] (Cabal.Cabal "/srv/app" "app"))
            runuser = RunAsUser ViaRunuser builder
        (leaked, lo, le) <- exec c caller (applyRunAsEnv runuser inheritEnv build)
        assertBool ("inherit: cabal build fails on root's CABAL_DIR: " <> lo <> le) (leaked /= ExitSuccess)
        (ok, oo, oe) <- exec c computed (applyRunAsEnv runuser clean build)
        assertEqual ("clean: cabal build: " <> oo <> oe) ExitSuccess ok
        owner <- podman ["exec", c, "stat", "-c", "%U", "/srv/app/dist-newstyle"]
        assertEqual "the build's owner" "builder" (filter (/= '\n') owner)
        -- argv never carried a value: the computed environment travelled as the process environment
        -- (USER and LOGNAME are the account name, which the wrapper names anyway; PATH and HOME are not in argv)
        let valuesOf ks = [v | (k, v) <- computed, k `elem` ks]
        assertBool "no PATH or HOME value in argv" (not (any (\v -> any (v `isInfixOf`) (argvWords (applyRunAsEnv runuser clean build))) (valuesOf ["PATH", "HOME"])))
    argvWords :: CreateProcess -> [String]
    argvWords p = case p.cmdspec of
        RawCommand prog args -> prog : args
        ShellCommand s -> [s]

