{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Coverage for an 'Invoker''s working-directory policy
("Salmon.Builtin.Nodes.RunAs.Cwd"), the 'CwdUnreachable' diagnosis, and
the refusal of a relative clone directory where it is ambiguous
("Salmon.Builtin.Nodes.Git".'Git.relativeCloneDir').

Layer 0: 'inheritCwd' renders nothing (QuickCheck over every
@withInvoker*@ and identity); 'absoluteCwd''s rewrite and note; the
search-permission model ('searchable', 'ancestors'); the refusal table.
Layer 1 (real children and real stat calls, as self, no wrapper): a child
started under 'absoluteCwd' runs there; a relative base and a relative
clone are refused before anything starts; 'diagnoseCwd' and 'guardWrapper'
against this host's @nobody@ account. Layer 2 (rootless podman, the guest
builder image): with salmon's working directory @\/root@ (0700), the
relative clone @builder@ would get fails, and a command rendered under
'absoluteCwd' runs in its directory.
-}
module Test.InvokerCwdSpec (tests) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (Exception, SomeException, bracket_, throwIO, toException, try)
import Control.Monad (unless, void)
import Data.Bits ((.&.))
import qualified Data.ByteString.Char8 as C8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, joinPath, normalise, (</>))
import System.IO (hGetContents, hPutStrLn, stderr)
import System.Posix.Files (setFileMode)
import System.Posix.Types (FileMode)
import System.Process (CmdSpec (..), CreateProcess (..), StdStream (..), proc, readProcessWithExitCode, waitForProcess)
import Test.QuickCheck (Gen, Property, choose, counterexample, elements, forAll, listOf, listOf1, oneof, (.&&.), (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension, Op, Track', dynamics, evalDeps, help, nodeps, notes, op, ref, up)
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), CommandFailed (..), CommandIO (..), Report (..), guardWrapper, untrackedInvokerExec)
import qualified Salmon.Builtin.Nodes.Git as Git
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
import SreBox.CabalBuilding (cabalRepoOnlyBuildAs)
import SreBox.GuestFixtures (builderTag)
import Test.Harness (freshContainerName, requireExecutable, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.RunAs.Cwd"
        [ testGroup
            "inheritCwd is the default and changes nothing"
            [ testProperty "applyCwdPolicy inheritCwd is the identity" prop_inheritRenders
            , testProperty "an inheritCwd invoker renders every withInvoker* node as the invoker without a policy" prop_inheritNode
            , testCase "Invoker b r i carries inheritCwd" (assertBool "inherit" (isInheritCwd (Invoker binary nobody identity).invoker_cwd))
            ]
        , testGroup
            "absoluteCwd"
            [ testProperty "no cwd becomes the base, a relative one goes under it, an absolute one is kept; nothing else changes" prop_absoluteRewrite
            , testProperty "only appends its note, last; the Ref and graph are unchanged" prop_absoluteNode
            , testCase "the note's text, and the refusal's" noteText
            ]
        , testGroup
            "who can enter a directory"
            [ testProperty "root may search anything" prop_rootSearches
            , testProperty "the owner class alone decides for the owner" prop_ownerClass
            , testProperty "the group class alone decides for a member who is not the owner" prop_groupClass
            , testProperty "the other class decides for everyone else" prop_otherClass
            , testProperty "firstUnsearchable is the first entry that is not searchable" prop_firstUnsearchable
            , testProperty "ancestors: from / to the path, each a prefix of the next" prop_ancestors
            , testCase "CwdUnreachable's text names the directory, its mode and the command's failure" unreachableText
            ]
        , testGroup
            "relative clone directories"
            [ testProperty "refused exactly when relative and not under the plain self invoker" prop_relativeClone
            , testCase "the recipe: builder's nodes note the clone base, self's do not" recipeNotes
            ]
        , testGroup
            "Layer 1: real children and real stat calls, as self"
            [ testCase "a command without cwd starts in the absoluteCwd base; the report names it" childInBase
            , testCase "withInvokerIO applies the policy" ioInBase
            , testCase "a relative base is refused before anything starts" relativeBaseRefused
            , testCase "untrackedInvokerExec: runs in the absoluteCwd base; a relative base is refused before anything starts" untrackedInBase
            , testCase "a relative clone under another identity is refused before anything starts" relativeCloneRefused
            , testCase "diagnoseCwd: nobody cannot enter a 0700 directory, can enter /" diagnoseNobody
            , testCase "guardWrapper: a failure in a directory nobody cannot enter is CwdUnreachable, others are kept" guardNobody
            ]
        , testCase "Layer 2: builder's relative clone from /root fails; a command under absoluteCwd runs in its base" layer2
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

builder :: RunAs
builder = runAsUser (User "builder")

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
bare s ns = op s nodeps $ \a -> a{ref = mkRef "probe" s, notes = ns}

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

upOf :: Op -> IO ()
upOf o = case o.node of
    Actions a -> a.extension.up
    Actionless -> assertFailure "no action"

collect :: IO (Reporter Report, IO [Report])
collect = do
    seen <- newIORef []
    pure (ReporterM (\r -> modifyIORef' seen (unwrap r :)), reverse <$> readIORef seen)
  where
    unwrap (Requested _ r) = unwrap r
    unwrap r = r

-------------------------------------------------------------------------------
-- Generators.

genRunAs :: Gen RunAs
genRunAs =
    oneof
        [ pure RunAsSelf
        , RunAsUser <$> oneof [pure ViaSudo, pure ViaRunuser, ViaSetpriv . Group <$> elements ["g", "builder"]] <*> (User <$> elements ["builder", "postgres"])
        ]

genComponent :: Gen String
genComponent = elements ["a", "b", "srv", "build", "x y", ".hidden"]

genAbsolute :: Gen FilePath
genAbsolute = ("/" </>) . joinPath <$> listOf genComponent

genRelative :: Gen FilePath
genRelative = oneof [joinPath <$> listOf1 genComponent, ("./" <>) . joinPath <$> listOf1 genComponent]

genCwd :: Gen (Maybe FilePath)
genCwd = oneof [pure Nothing, Just <$> genAbsolute, Just <$> genRelative]

genCmd :: Gen CmdSpec
genCmd = oneof [RawCommand <$> elements ["sh", "/usr/bin/env"] <*> listOf (elements ["-c", "a b", "--"]), ShellCommand <$> elements ["", "pwd", "a; b"]]

genProcess :: Gen CreateProcess
genProcess = do
    c <- genCmd
    d <- genCwd
    e <- oneof [pure Nothing, Just <$> listOf ((,) <$> elements ["A", "PATH"] <*> elements ["1", "/bin"])]
    pure (proc "x" []){cmdspec = c, cwd = d, env = e}

genId :: Gen Int
genId = choose (0, 5)

genMode :: Gen FileMode
genMode = fromIntegral <$> choose (0 :: Int, 0o7777)

genEntry :: Gen DirEntry
genEntry = DirEntry <$> genAbsolute <*> (fromIntegral <$> genId) <*> (fromIntegral <$> genId) <*> genMode

genPrincipal :: Gen Principal
genPrincipal = Principal <$> (fromIntegral <$> genId) <*> (fmap fromIntegral <$> listOf genId)

-------------------------------------------------------------------------------
-- inheritCwd.

prop_inheritRenders :: Property
prop_inheritRenders = forAll genProcess $ \p -> show (applyCwdPolicy inheritCwd p) === show p

prop_inheritNode :: Property
prop_inheritNode =
    forAll ((,,,) <$> genRunAs <*> elements ["p", "q"] <*> listOf (elements ["n", "runs as nobody via runuser"]) <*> elements [minBound .. maxBound]) $ \(r, s, ns, v) ->
        let o = bare s ns
            plain = via v (Invoker binary r identity) o
            reset = via v (withCwdPolicy inheritCwd (withCwdPolicy (absoluteCwd "/srv") (Invoker binary r identity))) o
            spelled = via v (InvokerWith binary r identity inheritEnv inheritCwd) o
         in counterexample (show v) $
                rendered reset === rendered plain
                    .&&. shape reset === shape plain
                    .&&. rendered spelled === rendered plain
                    .&&. shape spelled === shape plain

-------------------------------------------------------------------------------
-- absoluteCwd.

prop_absoluteRewrite :: Property
prop_absoluteRewrite =
    forAll ((,) <$> genAbsolute <*> genProcess) $ \(base, p) ->
        let q = applyCwdPolicy (absoluteCwd base) p
            expected = case p.cwd of
                Nothing -> base
                Just d
                    | isAbsolute d -> d
                    | otherwise -> base </> d
         in q.cwd === Just expected
                .&&. counterexample "absolute" (maybe False isAbsolute q.cwd)
                .&&. show q{cwd = p.cwd} === show p

prop_absoluteNode :: Property
prop_absoluteNode =
    forAll ((,,,) <$> genRunAs <*> genAbsolute <*> listOf (elements ["n", "m"]) <*> elements [minBound .. maxBound]) $ \(r, base, ns, v) ->
        let o = bare "p" ns
            plain = via v (Invoker binary r identity) o
            placed = via v (withCwdPolicy (absoluteCwd base) (Invoker binary r identity)) o
            note = "working directory: " <> Text.pack base
            appended rep = rep{Dag.repNotes = rep.repNotes <> [note]}
         in counterexample (show v) $
                fmap (fmap appended) (rendered plain) === rendered placed
                    .&&. shape placed === shape plain

noteText :: IO ()
noteText = do
    assertEqual "inherit" Nothing (describeCwdPolicy inheritCwd)
    assertEqual "absolute" (Just "working directory: /srv/build") (describeCwdPolicy (absoluteCwd "/srv/build"))
    let o = bare "p" []
        both = via ViaPlain (withCwdPolicy (absoluteCwd "/srv/build") (withEnvPolicy (cleanEnv ["PATH"]) (Invoker binary nobody identity))) o
    assertEqual
        "after the identity's and the environment's"
        (Just (["runs as nobody via runuser"] <> maybe [] pure (describeEnvPolicy (cleanEnv ["PATH"])) <> ["working directory: /srv/build"]))
        ((\a -> a.extension.notes) <$> rootAct both)
    assertEqual "once" ["working directory: /x"] ((cwdPolicyNote (absoluteCwd "/x") . cwdPolicyNote (absoluteCwd "/x")) (emptyExt o)).notes
    assertBool "the refusal names the base" ("\"rel/dir\" is not an absolute directory" `isInfixOf` show (CwdBaseNotAbsolute "rel/dir"))
  where
    emptyExt o = case rootAct o of
        Just a -> a.extension
        Nothing -> error "no action"

-------------------------------------------------------------------------------
-- Search permission.

prop_rootSearches :: Property
prop_rootSearches = forAll ((,) <$> (fmap fromIntegral <$> listOf genId) <*> genEntry) $ \(gs, d) -> searchable (Principal 0 gs) d

prop_ownerClass :: Property
prop_ownerClass =
    forAll ((,) <$> genPrincipal <*> genEntry) $ \(p, d0) ->
        p.principal_uid /= 0 ==>
            let d = d0{dir_owner = p.principal_uid}
             in searchable p d === (d.dir_mode .&. 0o100 /= 0)

prop_groupClass :: Property
prop_groupClass =
    forAll ((,,) <$> genPrincipal <*> genEntry <*> (fromIntegral <$> genId)) $ \(p0, d0, g) ->
        p0.principal_uid /= 0 ==>
            let p = p0{principal_gids = g : p0.principal_gids}
                d = d0{dir_owner = p.principal_uid + 1, dir_group = g}
             in searchable p d === (d.dir_mode .&. 0o010 /= 0)

prop_otherClass :: Property
prop_otherClass =
    forAll ((,) <$> genPrincipal <*> genEntry) $ \(p0, d0) ->
        p0.principal_uid /= 0 ==>
            let d = d0{dir_owner = p0.principal_uid + 1}
                p = p0{principal_gids = filter (/= d.dir_group) p0.principal_gids}
             in searchable p d === (d.dir_mode .&. 0o001 /= 0)

prop_firstUnsearchable :: Property
prop_firstUnsearchable =
    forAll ((,) <$> genPrincipal <*> listOf genEntry) $ \(p, ds) ->
        case firstUnsearchable p ds of
            Nothing -> counterexample "all searchable" (all (searchable p) ds)
            Just d ->
                let before = takeWhile (/= d) ds
                 in counterexample "a blocking entry" (not (searchable p d))
                        .&&. counterexample "everything before it searchable" (all (searchable p) before)

prop_ancestors :: Property
prop_ancestors =
    forAll genAbsolute $ \p ->
        let as = ancestors p
         in counterexample (show as) $
                take 1 as === ["/"]
                    .&&. drop (length as - 1) as === [normalise p]
                    .&&. counterexample "prefixes" (and (zipWith isPrefixOf as (drop 1 as)))

unreachableText :: IO ()
unreachableText = do
    cause <- try (throwIO (userError "boom from the command")) :: IO (Either SomeException ())
    let e = case cause of
            Left c -> CwdUnreachable builder "/root/git-repos/app" (DirEntry "/root" 0 0 0o40700) c
            Right () -> error "no exception"
        t = show e
    assertBool t ("running as builder via runuser" `isInfixOf` t)
    assertBool t ("/root/git-repos/app" `isInfixOf` t)
    assertBool t ("/root is owned by uid 0, gid 0, mode 700" `isInfixOf` t)
    assertBool t ("boom from the command" `isInfixOf` t)

-------------------------------------------------------------------------------
-- Relative clone directories.

genRepo :: Gen Git.Repo
genRepo = Git.Repo <$> oneof [genAbsolute, genRelative] <*> elements ["app", "lib"] <*> pure (Git.Remote "https://git.example/app.git") <*> pure (Git.Branch "main")

genCwdPolicy :: Gen CwdPolicy
genCwdPolicy = oneof [pure inheritCwd, absoluteCwd <$> genAbsolute]

prop_relativeClone :: Property
prop_relativeClone =
    forAll ((,,) <$> genRunAs <*> genCwdPolicy <*> genRepo) $ \(r, pol, repo) ->
        let inv = withCwdPolicy pol (Invoker (Track (const binaryNode)) r identity)
            plainSelf = r == RunAsSelf && isInheritCwd pol
            expected = not (isAbsolute repo.repoClonedir) && not plainSelf
         in counterexample (show (r, pol, repo)) $ isJust (Git.relativeCloneDir inv repo) === expected

recipeNotes :: IO ()
recipeNotes = do
    let args r base = cabalRepoOnlyBuildAs silent r identity base "app" "/unused" (op "sysdeps" nodeps id) "exe:app" (Git.Remote "https://git.example/app.git") "main" "" []
        notesOf o = [(s, ns) | (s, ns) <- nodes o, s `elem` ["git-repo", "cabal-build"]]
        note = "working directory: /srv/build"
    assertBool "builder: both carry the base" (all (\(_, ns) -> note `elem` ns) (notesOf (args builder "/srv/build")) && length (notesOf (args builder "/srv/build")) == 2)
    assertBool "self: no working-directory note" (all (\(_, ns) -> not (any ("working directory" `Text.isPrefixOf`) ns)) (notesOf (args RunAsSelf "./git-repos/")))
  where
    nodes :: Op -> [(Text, [Text])]
    nodes = go . evalDeps
      where
        go (x :< g) = here x <> concatMap go (flat g)
        here :: Op -> [(Text, [Text])]
        here x = case x.node of
            Actions a -> [(a.shorthand, a.extension.notes)]
            Actionless -> []
        flat g = case g of
            Vertices xs -> xs
            Connect a b -> flat a <> flat b
            Overlay a b -> flat a <> flat b

-------------------------------------------------------------------------------
-- Layer 1.

newtype Stopped = Stopped CreateProcess

instance Show Stopped where
    show _ = "stopped at CommandStart"

instance Exception Stopped

childInBase :: IO ()
childInBase = withTempDir $ \tmp -> do
    (rep, seen) <- collect
    let o = withInvoker (withCwdPolicy (absoluteCwd tmp) (asSelf binary)) sh ["-c", "pwd -P"] $ \runIt ->
            op "probe" nodeps $ \a -> a{ref = mkRef "probe" ("pwd" :: Text), up = runIt rep}
    upOf o
    reports <- seen
    (_, physical, _) <- readProcessWithExitCode "sh" ["-c", "cd \"$1\" && pwd -P", "sh", tmp] ""
    case reports of
        [CommandStart p0, CommandStopped _ code out _] -> do
            assertEqual "exit" ExitSuccess code
            assertEqual "the report names the base" (Just tmp) p0.cwd
            assertEqual "the child ran there" physical (C8.unpack out)
        _ -> assertFailure (show reports)

ioInBase :: IO ()
ioInBase = withTempDir $ \tmp -> do
    out <- newIORef ""
    let cmd = CommandIO (\a () -> pure (proc "sh" a){std_out = CreatePipe})
        o = withInvokerIO (withCwdPolicy (absoluteCwd tmp) (asSelf binary)) cmd ["-c", "pwd -P"] $ \start ->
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
    (_, physical, _) <- readProcessWithExitCode "sh" ["-c", "cd \"$1\" && pwd -P", "sh", tmp] ""
    assertEqual "the child ran in the base" physical got

relativeBaseRefused :: IO ()
relativeBaseRefused = do
    (rep, seen) <- collect
    let o = withInvoker (withCwdPolicy (absoluteCwd "relative/base") (asSelf binary)) sh ["-c", "true"] $ \runIt ->
            op "probe" nodeps $ \a -> a{ref = mkRef "probe" ("x" :: Text), up = runIt rep}
    res <- try (upOf o)
    case res of
        Left (CwdBaseNotAbsolute b) -> assertEqual "the base" "relative/base" b
        Right () -> assertFailure "ran"
    reports <- seen
    assertEqual "nothing started" 0 (length reports)

{- | 'untrackedInvokerExec' (the path of a node that spells out its own
notes, as @Postgres.userPassFileAs@) honours the policy as 'withInvoker'
does: the child starts in the base and the report names it; a relative
base is refused by 'checkCwdPolicy' with nothing reported.
-}
untrackedInBase :: IO ()
untrackedInBase = withTempDir $ \tmp -> do
    (rep, seen) <- collect
    untrackedInvokerExec (withCwdPolicy (absoluteCwd tmp) (asSelf binary)) sh ["-c", "pwd -P"] "" rep
    reports <- seen
    (_, physical, _) <- readProcessWithExitCode "sh" ["-c", "cd \"$1\" && pwd -P", "sh", tmp] ""
    case reports of
        [CommandStart p0, CommandStopped _ code out _] -> do
            assertEqual "exit" ExitSuccess code
            assertEqual "the report names the base" (Just tmp) p0.cwd
            assertEqual "the child ran there" physical (C8.unpack out)
        _ -> assertFailure (show reports)
    (rep', seen') <- collect
    res <- try (untrackedInvokerExec (withCwdPolicy (absoluteCwd "relative/base") (asSelf binary)) sh ["-c", "true"] "" rep')
    case res of
        Left (CwdBaseNotAbsolute b) -> assertEqual "the base" "relative/base" b
        Right () -> assertFailure "ran"
    reports' <- seen'
    assertEqual "nothing started" 0 (length reports')

relativeCloneRefused :: IO ()
relativeCloneRefused = do
    (rep, seen) <- collect
    let repo = Git.Repo "./git-repos/" "app" (Git.Remote "/srv/origin") (Git.Branch "main")
        gitR (Git.CloneRepo _ x) = report x
        gitR (Git.PullRepo _ x) = report x
        gitR _ = pure ()
        report x = case rep of ReporterM f -> f x
        o = Git.repo (ReporterM gitR) (Invoker (Track (const binaryNode)) builder identity) repo
    res <- try (upOf o)
    case res of
        Left (e :: Git.RelativeCloneDir) -> do
            assertBool (show e) ("\"./git-repos/\"" `isInfixOf` show e)
            assertBool (show e) ("builder via runuser" `isInfixOf` show e)
        Right () -> assertFailure "cloned"
    reports <- seen
    assertEqual "nothing started" 0 (length reports)

-- | Runs the test with this host's @nobody@ account, or says loudly why not.
withNobody :: IO () -> IO ()
withNobody act = do
    p <- principalOf nobody
    case p of
        Nothing -> hPutStrLn stderr "SKIPPED: no 'nobody' account on this host"
        Just _ -> act

-- | A directory under a 0700 temporary directory, which @nobody@ cannot enter.
withClosedDir :: (FilePath -> IO ()) -> IO ()
withClosedDir act = withTempDir $ \tmp -> do
    let inner = tmp </> "closed" </> "inner"
    createDirectory (tmp </> "closed")
    createDirectory inner
    setFileMode (tmp </> "closed") 0o700
    act inner

diagnoseNobody :: IO ()
diagnoseNobody = withNobody $ withClosedDir $ \inner -> do
    let cause = toException (userError "the command failed")
    d <- diagnoseCwd nobody (proc "true" []){cwd = Just inner} cause
    case d of
        Nothing -> assertFailure "nobody entered a 0700 directory"
        Just u -> do
            assertEqual "the directory" inner u.cwdUnreachable_cwd
            assertBool "an ancestor of it" (u.cwdUnreachable_blocking.dir_path `elem` ancestors inner)
            assertBool "not searchable by its other bits" (u.cwdUnreachable_blocking.dir_mode .&. 0o001 == 0)
    open <- diagnoseCwd nobody (proc "true" []){cwd = Just "/"} cause
    assertBool "/ is searchable" (isNothing open)
    self <- diagnoseCwd RunAsSelf (proc "true" []){cwd = Just inner} cause
    assertBool "self is never diagnosed" (isNothing self)
    unknown <- diagnoseCwd (RunAsUser ViaRunuser (User "no-such-account-salmon-test")) (proc "true" []){cwd = Just inner} cause
    assertBool "an unknown account is not diagnosed" (isNothing unknown)

guardNobody :: IO ()
guardNobody = withNobody $ withClosedDir $ \inner -> do
    let failed dir err = CommandFailed (proc "runuser" ["-u", "nobody", "--", "git", "status"]){cwd = Just dir} 128 "" err
    a <- try (guardWrapper nobody (throwIO (failed inner "fatal: cannot change to '.': Permission denied")))
    case a of
        Left (u :: CwdUnreachable) -> assertBool (show u) ("Permission denied" `isInfixOf` show u && "command failed (exit 128)" `isInfixOf` show u)
        Right () -> assertFailure "no exception"
    b <- try (guardWrapper nobody (throwIO (failed "/" "fatal: not a git repository")))
    case b of
        Left (e :: CommandFailed) -> assertEqual "kept" 128 e.commandFailed_exitCode
        Right () -> assertFailure "no exception"
    c <- try (guardWrapper nobody (throwIO (failed inner "runuser: cannot set groups: Operation not permitted")))
    case c of
        Left (e :: WrapperFailed) -> assertEqual "the wrapper's" (WrapperRefused 128) e.wrapperFailed_failure
        Right () -> assertFailure "no exception"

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
    root c script = podman ["exec", c, "sh", "-c", script]
    -- what salmon would start: the wrapper argv, in the cwd (salmon's own, /root, when the command has none)
    exec :: String -> CreateProcess -> IO (ExitCode, String, String)
    exec c p = case p.cmdspec of
        RawCommand prog args -> readProcessWithExitCode "podman" (["exec", "-w", maybe "/root" id p.cwd, c, prog] <> args) ""
        ShellCommand s -> assertFailure ("a shell command: " <> s) >> pure (ExitFailure 1, "", "")
    scenario c = do
        root c $
            unlines
                [ "set -e"
                , "useradd -m builder"
                , "chmod 700 /root"
                , "mkdir -p /srv/origin /srv/build/out /root/git-repos/app && chown builder /srv/origin /srv/build/out /root/git-repos/app"
                , "runuser -u builder -- sh -c 'cd /srv/origin && git init -q -b main && git config user.email b@example && git config user.name b && touch f && git add f && git commit -qm init'"
                ]
        -- 1. the gap: a relative clone directory, as builder, from salmon's working directory /root
        let clone = Git.Clone Git.Full (Git.Remote "/srv/origin") (Git.Branch "main") "./git-repos/app"
            relative = applyRunAs builder (prepare Git.gitDLcommand clone)
        (code1, _, err1) <- exec c relative
        assertBool ("refused for permissions: " <> err1) (code1 /= ExitSuccess && "Permission denied" `isInfixOf` err1)
        -- 2. under absoluteCwd: a command with no cwd and a relative path runs in the base
        let placed = withCwdPolicy (absoluteCwd "/srv/build/out") (Invoker binary builder identity)
        started <- newIORef Nothing
        let stopper = ReporterM $ \r -> case unwrapR r of
                CommandStart p -> modifyIORef' started (const (Just p)) >> throwIO (Stopped p)
                _ -> pure ()
            o' = withInvoker placed (Command (\() -> proc "sh" ["-c", "touch made-here && pwd"])) () $ \runIt ->
                op "probe" nodeps $ \a -> a{up = runIt stopper}
        _ <- try (upOf o') :: IO (Either Stopped ())
        mp <- readIORef started
        case mp of
            Nothing -> assertFailure "nothing rendered"
            Just p -> do
                assertEqual "the rendered cwd" (Just "/srv/build/out") p.cwd
                (code2, out2, err2) <- exec c p
                assertEqual ("ran: " <> err2) ExitSuccess code2
                assertEqual "in the base" "/srv/build/out\n" out2
                (_, owner, _) <- readProcessWithExitCode "podman" ["exec", c, "stat", "-c", "%U", "/srv/build/out/made-here"] ""
                assertEqual "made by builder" "builder\n" owner
    unwrapR (Requested _ r) = unwrapR r
    unwrapR r = r
