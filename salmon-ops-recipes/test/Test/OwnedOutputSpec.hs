{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Opt-in 'Ownership' for the build nodes' output directories (feature
@55ccc294@): "Salmon.Builtin.Nodes.Cabal"'s 'Cabal.installWith' and
'Cabal.sdistWith', "Salmon.Builtin.Nodes.Spago"'s 'Spago.bundleAppWith',
all standing on 'FS.ownedOutputDir', which "Salmon.Builtin.Nodes.Git"'s
clone directory now uses too.

Pinned: 'noOwnership' (and 'invokerOwnership' of a self invoker) renders
every node of the graph as the plain constructor and as a copy of it as it
was (QuickCheck, literal 'Ref's); an ownership changes only the output
directory's notes. Run in temp directories: an existing tree holding an
entry of another owner (or group) is refused before anything is touched;
a tree already the owner's is handed over (a real @chown@ of the group, to
a supplementary group of the test's user). The root case (a @chown@ to
another user) runs only as uid 0, e.g. under @podman unshare@, and is
skipped loudly otherwise.
-}
module Test.OwnedOutputSpec (tests) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (IOException, try)
import Control.Monad (forM_, when)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import qualified System.Posix.Files as Posix
import qualified System.Posix.Types as PosixT
import qualified System.Posix.User as PosixUser
import Test.QuickCheck (Gen, Property, counterexample, elements, forAll, listOf, listOf1, oneof, withNumTests, (.&&.), (=/=), (===), (==>))
import Test.QuickCheck.Monadic (assert, monadicIO)
import qualified Test.QuickCheck.Monadic as QCM
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Op, Track', check, deps, dynamics, evalDeps, help, nodeps, notes, op, ref, up)
import Salmon.Builtin.Nodes.Binary (Binary, withBinary)
import qualified Salmon.Builtin.Nodes.Cabal as Cabal
import Salmon.Builtin.Nodes.Filesystem (Directory (..), ForeignTree (..), Ownership (..), dir, dirWith, noOwnership, ownedOutputDir, ownershipNotes)
import qualified Salmon.Builtin.Nodes.Git as Git
import Salmon.Builtin.Nodes.RunAs
import qualified Salmon.Builtin.Nodes.Spago as Spago
import Salmon.Builtin.Nodes.User (Group (..), User (..))
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Graph (Graph (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (Ref (..), mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)

import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "Opt-in Ownership of build output directories"
        [ testGroup
            "no ownership renders as before"
            [ testProperty "installWith/sdistWith/bundleAppWith noOwnership: the whole graph, as the plain and the pre-change constructor" prop_noOwnershipAsBefore
            , testProperty "the same for invokerOwnership of a self invoker" prop_selfInvokerOwnership
            , testProperty "ownedOutputDir noOwnership is dir" prop_ownedOutputDirNone
            , testCase "every Ref of the three graphs, pinned" pinnedGraphRefs
            ]
        , testGroup
            "with an ownership"
            [ testProperty "only the output directory changes: same Ref, the ownership and refusal notes" prop_onlyDirectoryChanges
            , testProperty "two ownerships are two representatives of one directory" prop_ownershipsDistinct
            , testCase "runAsOwnership: nothing for self, the account (and setpriv's group) otherwise" runAsOwnerships
            , testCase "a clone under another identity declares its clone directory with the refusal" cloneDirRefuses
            ]
        , testGroup
            "an existing tree (temp dirs)"
            [ testCase "entries of another owner: check fails, up throws ForeignTree, nothing touched" refusesForeignOwner
            , testCase "entries of another group: refused, then handed over once they are the group's" groupHandover
            , testCase "an empty directory, or a missing one, is not refused" emptyNotRefused
            , testCase "salmon's working directory is never handed over" refusesDot
            , testCase "a symlink in the tree is judged by its own owner, never followed" symlinkNotFollowed
            , testProperty "a tree all the owner's is never refused; one foreign entry anywhere always is" prop_treeRefusal
            , testCase "as root: chown to another account, refusal of another account's tree" asRoot
            ]
        ]

-------------------------------------------------------------------------------
-- Rendering.

data Rendered = Rendered (Maybe (Ref, Dag.Representative)) (Graph Rendered)
    deriving (Eq, Show)

render :: Op -> Rendered
render = go . evalDeps
  where
    go (x :< g) = Rendered (label x) (fmap go g)
    label :: Op -> Maybe (Ref, Dag.Representative)
    label x = case x.node of
        Actionless -> Nothing
        Actions a -> Just (a.extension.ref, Dag.representative a)

-- | Every action node: shorthand, Ref, notes.
nodesOf :: Op -> [(Text, Ref, [Text])]
nodesOf = go . evalDeps
  where
    go (x :< g) = here x <> concatMap go (flat g)
    here :: Op -> [(Text, Ref, [Text])]
    here x = case x.node of
        Actions a -> [(a.shorthand, a.extension.ref, a.extension.notes)]
        Actionless -> []
    flat :: Graph a -> [a]
    flat g = case g of
        Vertices xs -> xs
        Connect a b -> flat a <> flat b
        Overlay a b -> flat a <> flat b

binaryOf :: Text -> Track' (Binary x)
binaryOf n = Track (const (op "binary" nodeps (\a -> a{ref = mkRef "binary" n})))

identity :: Track' RunAs
identity = Track $ \r -> op "identity" nodeps $ \a -> a{ref = mkRef "identity" (describeRunAs r)}

data Inputs = Inputs {inCabal :: Cabal.Cabal, inFlags :: Cabal.CabalFlags, inPath :: FilePath, inBundle :: FilePath, inMain :: Text}

instance Show Inputs where
    show i = unwords [show i.inCabal, show (length i.inFlags), i.inPath, i.inBundle, show i.inMain]

genText :: Gen Text
genText = Text.pack <$> oneof [elements ["", "app", "exe:app", "a b"], listOf1 (elements "abz-_. :")]

genPath :: Gen FilePath
genPath = oneof [elements ["/opt/builds/bin", "./out", "/srv/www/app.js", "app.js", "rel", "/"], ("/" <>) <$> listOf1 (elements "ab/_.")]

genInputs :: Gen Inputs
genInputs = Inputs <$> (Cabal.Cabal <$> genPath <*> genText) <*> listOf (pure Cabal.AllowNewer) <*> genPath <*> genPath <*> genText

genOwnership :: Gen Ownership
genOwnership =
    Ownership
        <$> oneof [pure Nothing, Just <$> elements ["builder", "ci", "www-data"]]
        <*> oneof [pure Nothing, Just <$> elements ["builders", "staff"]]
        <*> oneof [pure Nothing, Just <$> elements [0o700, 0o750, 0o755]]

data Case = Install | SDist | Bundle
    deriving (Show, Eq, Enum, Bounded)

-- | The constructor taking an ownership, under the given invoker.
withOwnership :: Case -> Ownership -> (forall x. Track' (Binary x) -> Invoker x) -> Inputs -> Op
withOwnership c o inv i = case c of
    Install -> Cabal.installWith o silent (inv (binaryOf "cabal")) i.inFlags i.inCabal i.inPath
    SDist -> Cabal.sdistWith o silent (inv (binaryOf "cabal")) i.inCabal i.inPath
    Bundle -> Spago.bundleAppWith o silent (inv (binaryOf "spago")) (Spago.Spago i.inCabal.cabalDir) i.inMain i.inBundle

-- | The plain constructor.
plain :: Case -> (forall x. Track' (Binary x) -> Invoker x) -> Inputs -> Op
plain c inv i = case c of
    Install -> Cabal.install silent (inv (binaryOf "cabal")) i.inFlags i.inCabal i.inPath
    SDist -> Cabal.sdist silent (inv (binaryOf "cabal")) i.inCabal i.inPath
    Bundle -> Spago.bundleApp silent (inv (binaryOf "spago")) (Spago.Spago i.inCabal.cabalDir) i.inMain i.inBundle

-- | A copy of each constructor as it was before this change (less its @up@).
legacy :: Case -> Inputs -> Op
legacy c i = case c of
    Install ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.Install i.inFlags i.inCabal i.inPath) $ \_ ->
            op "cabal-install" (deps [dir (Directory i.inPath)]) $ \a -> a{help = "cabal builds a target", ref = mkRef "cabal-install" (show i.inCabal)}
    SDist ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.SDist i.inCabal i.inPath) $ \_ ->
            op "cabal-sdist" (deps [dir (Directory i.inPath)]) $ \a -> a{help = "cabal sdist a package", ref = mkRef "cabal-sdist" (i.inPath, i.inCabal.cabalTarget)}
    Bundle ->
        let s = Spago.Spago i.inCabal.cabalDir
         in withBinary (binaryOf "spago") Spago.spagoRun (Spago.BundleApp s i.inMain i.inBundle) $ \_ ->
                op "spago-build" (deps [dir (Directory (takeDirectory i.inBundle))]) $ \a -> a{help = "spago bundles a target", ref = mkRef "spago-bundle" i.inBundle}

builder :: RunAs
builder = runAsUser (User "builder")

asBuilder :: Track' (Binary x) -> Invoker x
asBuilder t = Invoker t builder identity

-------------------------------------------------------------------------------
-- No ownership.

prop_noOwnershipAsBefore :: Property
prop_noOwnershipAsBefore =
    forAll ((,) <$> genInputs <*> elements [minBound .. maxBound]) $ \(i, c) ->
        let before = render (legacy c i)
         in counterexample (show c) $
                render (withOwnership c noOwnership asSelf i) === before
                    .&&. render (plain c asSelf i) === before
                    -- and under another identity, the plain constructor is the noOwnership one
                    .&&. render (plain c asBuilder i) === render (withOwnership c noOwnership asBuilder i)

prop_selfInvokerOwnership :: Property
prop_selfInvokerOwnership =
    forAll ((,) <$> genInputs <*> elements [minBound .. maxBound]) $ \(i, c) ->
        invokerOwnership (asSelf (binaryOf "x") :: Invoker "x") === noOwnership
            .&&. render (withOwnership c (invokerOwnership (asSelf (binaryOf "x") :: Invoker "x")) asSelf i) === render (legacy c i)

prop_ownedOutputDirNone :: Property
prop_ownedOutputDirNone = forAll genPath $ \p -> render (ownedOutputDir noOwnership (Directory p)) === render (dir (Directory p))

fixed :: Inputs
fixed = Inputs (Cabal.Cabal "/srv/build/app" "exe:app") [Cabal.AllowNewer] "/opt/builds/bin" "/srv/www/app.js" "Main"

-- | Every node's Ref, as literals: the noOwnership graphs are what they were.
pinnedGraphRefs :: IO ()
pinnedGraphRefs = do
    let got c = [(s, unRef r) | (s, r, _) <- nodesOf (withOwnership c noOwnership asSelf fixed)]
        was c = [(s, unRef r) | (s, r, _) <- nodesOf (legacy c fixed)]
    forM_ [minBound .. maxBound] $ \c -> assertEqual (show c <> ": as the pre-change constructor") (was c) (got c)
    assertEqual "install" [("cabal-install", "4480818774397835139"), ("binary", "n2353498031221605639"), ("directory", "4255856697494812155")] (got Install)
    assertEqual "sdist" [("cabal-sdist", "n6557396578056968309"), ("binary", "n2353498031221605639"), ("directory", "4255856697494812155")] (got SDist)
    assertEqual "bundle" [("spago-build", "3932560552734451463"), ("binary", "3045479633474044082"), ("directory", "4182935023121913039")] (got Bundle)

-------------------------------------------------------------------------------
-- With an ownership.

refusalNote :: Text
refusalNote = "refuses an existing tree holding an entry of another owner"

prop_onlyDirectoryChanges :: Property
prop_onlyDirectoryChanges =
    forAll ((,,) <$> genInputs <*> elements [minBound .. maxBound] <*> genOwnership) $ \(i, c, o) ->
        (o /= noOwnership) ==>
            let owned = nodesOf (withOwnership c o asBuilder i)
                bare = nodesOf (plain c asBuilder i)
                isDir (s, _, _) = s == "directory"
             in counterexample (show c) $
                    [(s, r) | (s, r, _) <- owned] === [(s, r) | (s, r, _) <- bare]
                        .&&. filter (not . isDir) owned === filter (not . isDir) bare
                        .&&. [ns | n@(_, _, ns) <- owned, isDir n] === [["create dir recursively", "does not delete contents of the directory", "the leaf is created with its owner and mode", refusalNote] <> ownershipNotes o]

prop_ownershipsDistinct :: Property
prop_ownershipsDistinct =
    forAll ((,,,) <$> genInputs <*> elements [minBound .. maxBound] <*> genOwnership <*> genOwnership) $ \(i, c, o1, o2) ->
        (o1 /= o2) ==> render (withOwnership c o1 asBuilder i) =/= render (withOwnership c o2 asBuilder i)

runAsOwnerships :: IO ()
runAsOwnerships = do
    assertEqual "self" noOwnership (runAsOwnership RunAsSelf)
    assertEqual "runuser" (Ownership (Just "builder") Nothing Nothing) (runAsOwnership builder)
    assertEqual "sudo" (Ownership (Just "builder") Nothing Nothing) (runAsOwnership (RunAsUser ViaSudo (User "builder")))
    assertEqual "setpriv" (Ownership (Just "builder") (Just "builders") Nothing) (runAsOwnership (RunAsUser (ViaSetpriv (Group "builders")) (User "builder")))
    assertEqual "of an invoker" (runAsOwnership builder) (invokerOwnership (asBuilder (binaryOf "cabal") :: Invoker "cabal"))
    -- what a caller writes: the install directory owned by whoever runs cabal
    let inv = asBuilder (binaryOf "cabal") :: Invoker "cabal"
        dirs = [ns | ("directory", _, ns) <- nodesOf (Cabal.installWith (invokerOwnership inv) silent inv [] fixed.inCabal "/opt/builds/bin")]
    assertEqual "the install directory is the builder's" [True] (fmap (\ns -> "owner builder" `elem` ns && refusalNote `elem` ns) dirs)

cloneDirRefuses :: IO ()
cloneDirRefuses = do
    let repo = Git.Repo "/srv/build" "app" (Git.Remote "/srv/origin") (Git.Branch "main")
        dirs inv = [(r, ns) | ("directory", r, ns) <- nodesOf (Git.repo silent inv repo)]
        clonedir = mkRef "directory" ("/srv/build/app" :: FilePath)
    assertEqual "self: unchanged, the enclosing dir only" [mkRef "directory" ("/srv/build" :: FilePath)] (fmap fst (dirs (asSelf (binaryOf "git"))))
    assertEqual "builder: the clone directory refuses a foreign tree" (Just True) ((refusalNote `elem`) <$> lookup clonedir (dirs (asBuilder (binaryOf "git"))))

-------------------------------------------------------------------------------
-- An existing tree, in temp directories.

checkOf :: Op -> IO CheckResult
checkOf o = case o.node of
    Actions a -> a.extension.check
    Actionless -> assertFailure "no action" >> error "unreachable"

upOf :: Op -> IO ()
upOf o = case o.node of
    Actions a -> a.extension.up
    Actionless -> assertFailure "no action"

isFailure :: CheckResult -> Bool
isFailure r = case r of
    Failure _ -> True
    _ -> False

failureText :: CheckResult -> Text
failureText r = case r of
    Failure t -> t
    _ -> ""

ownerGroupMode :: FilePath -> IO (PosixT.UserID, PosixT.GroupID, PosixT.FileMode)
ownerGroupMode p = do
    st <- Posix.getSymbolicLinkStatus p
    pure (Posix.fileOwner st, Posix.fileGroup st, Posix.fileMode st)

-- | An owner the test is not, that exists everywhere.
rootOwned :: Ownership
rootOwned = Ownership (Just "root") Nothing Nothing

refusesForeignOwner :: IO ()
refusesForeignOwner = do
    uid <- PosixUser.getEffectiveUserID
    if uid == 0
        then hPutStrLn stderr "SKIPPED: running as root, every entry may be root's (see 'as root')"
        else withTempDir $ \tmp -> do
            let out = tmp </> "out"
            createDirectoryIfMissing True (out </> "sub")
            writeFile (out </> "sub" </> "artifact") "x"
            before <- traverse ownerGroupMode [out, out </> "sub", out </> "sub" </> "artifact"]
            let node = ownedOutputDir rootOwned (Directory out)
            c <- checkOf node
            assertBool ("check fails: " <> show c) (isFailure c)
            assertBool ("names the entry: " <> show c) ("has another owner (wrong owner: " `Text.isInfixOf` failureText c && Text.pack (out </> "sub") `Text.isInfixOf` failureText c)
            res <- try (upOf node)
            case res of
                Left (ForeignTree p _) -> assertEqual "the path" out p
                Right () -> assertFailure "up handed over a tree of another owner"
            after <- traverse ownerGroupMode [out, out </> "sub", out </> "sub" </> "artifact"]
            assertEqual "nothing touched" before after

-- | A supplementary group of the test's user, other than its effective one.
otherGroup :: IO (Maybe (Text, PosixT.GroupID))
otherGroup = do
    egid <- PosixUser.getEffectiveGroupID
    gids <- PosixUser.getGroups
    case filter (/= egid) gids of
        [] -> pure Nothing
        g : _ -> do
            e <- try (PosixUser.groupName <$> PosixUser.getGroupEntryForID g) :: IO (Either IOException String)
            pure (either (const Nothing) (\n -> Just (Text.pack n, g)) e)

groupHandover :: IO ()
groupHandover =
    otherGroup >>= \mg -> case mg of
        Nothing -> hPutStrLn stderr "SKIPPED: the test's user has no supplementary group"
        Just (gname, gid) -> withTempDir $ \tmp -> do
            me <- Text.pack <$> PosixUser.getEffectiveUserName
            let out = tmp </> "out"
                o = Ownership (Just me) (Just gname) (Just 0o750)
                node = ownedOutputDir o (Directory out)
            createDirectoryIfMissing True (out </> "sub")
            writeFile (out </> "sub" </> "artifact") "x"
            c <- checkOf node
            assertBool ("wrong group refused: " <> show c) ("wrong group: " `Text.isInfixOf` failureText c)
            res <- try (upOf node)
            case res of
                Left (ForeignTree _ _) -> pure ()
                Right () -> assertFailure "up handed over a tree of another group"
            (_, g0, _) <- ownerGroupMode out
            assertBool "the leaf's group unchanged" (g0 /= gid)
            -- the operator hands the contents over once; then the node takes the leaf
            forM_ [out </> "sub", out </> "sub" </> "artifact"] $ \p -> Posix.setOwnerAndGroup p (-1) gid
            upOf node
            (_, g1, m1) <- ownerGroupMode out
            assertEqual "the leaf's group" gid g1
            assertEqual "the leaf's mode" 0o750 (m1 `mod` 0o10000)
            checkOf node >>= \c -> assertBool ("then satisfied: " <> show c) (isSuccess c)

emptyNotRefused :: IO ()
emptyNotRefused = withTempDir $ \tmp -> do
    me <- Text.pack <$> PosixUser.getEffectiveUserName
    let o = Ownership (Just me) Nothing (Just 0o700)
        missing = tmp </> "a" </> "b"
        empty = tmp </> "empty"
    checkOf (ownedOutputDir o (Directory missing)) >>= \c -> assertBool ("missing: " <> show c) ("missing: " `Text.isInfixOf` failureText c)
    upOf (ownedOutputDir o (Directory missing))
    doesDirectoryExist missing >>= assertBool "created"
    checkOf (ownedOutputDir o (Directory missing)) >>= \c -> assertBool ("then satisfied: " <> show c) (isSuccess c)
    createDirectory empty
    Posix.setFileMode empty 0o755
    checkOf (ownedOutputDir o (Directory empty)) >>= \c -> assertBool ("the mode: " <> show c) ("wanted 0o700" `Text.isInfixOf` failureText c)
    upOf (ownedOutputDir o (Directory empty))
    checkOf (ownedOutputDir o (Directory empty)) >>= \c -> assertBool ("then satisfied: " <> show c) (isSuccess c)
    -- and the root-owned wish on an empty directory is attempted, not refused (and fails as any chown would)
    uid <- PosixUser.getEffectiveUserID
    when (uid /= 0) $ do
        res <- try (upOf (ownedOutputDir rootOwned (Directory empty)))
        case res of
            Left (e :: IOException) -> assertBool ("a chown failure, not a refusal: " <> show e) ("permitted" `isInfixOf` show e || "permission" `isInfixOf` show e)
            Right () -> assertFailure "chowned to root as an unprivileged user"

isSuccess :: CheckResult -> Bool
isSuccess r = case r of
    Success -> True
    _ -> False

refusesDot :: IO ()
refusesDot = do
    me <- Text.pack <$> PosixUser.getEffectiveUserName
    let o = Ownership (Just me) Nothing Nothing
    forM_ [".", "./", "/", ""] $ \p -> do
        c <- checkOf (ownedOutputDir o (Directory p))
        assertBool (p <> ": " <> show c) ("will not hand over" `Text.isInfixOf` failureText c)
        res <- try (upOf (ownedOutputDir o (Directory p)))
        case res of
            Left (ForeignTree _ _) -> pure ()
            Right () -> assertFailure (p <> " handed over")
    -- a bundle target with no directory part is that case
    let bundle = Spago.bundleAppWith o silent (asSelf (binaryOf "spago")) (Spago.Spago "/srv/web") "Main" "app.js"
    assertEqual "app.js stands on ." [mkRef "directory" ("." :: FilePath)] [r | ("directory", r, _) <- nodesOf bundle]

symlinkNotFollowed :: IO ()
symlinkNotFollowed = withTempDir $ \tmp -> do
    me <- Text.pack <$> PosixUser.getEffectiveUserName
    uid <- PosixUser.getEffectiveUserID
    let out = tmp </> "out"
    createDirectory out
    -- a link of ours to a root-owned directory: the link is ours, its target is not walked
    Posix.createSymbolicLink "/etc" (out </> "etc")
    c <- checkOf (ownedOutputDir (Ownership (Just me) Nothing Nothing) (Directory out))
    assertBool ("a link of ours is ours: " <> show c) (isSuccess c)
    when (uid /= 0) $ do
        c' <- checkOf (ownedOutputDir rootOwned (Directory out))
        assertBool ("the link itself is judged: " <> show c') ("etc" `Text.isInfixOf` failureText c')

-- | Random trees of files and directories, all the test's: never refused
-- for the test's own user; refused for root (any entry is foreign).
prop_treeRefusal :: Property
prop_treeRefusal =
    withNumTests 40 $ forAll (listOf genEntry) $ \entries -> monadicIO $ do
        (mine, roots, nonEmpty) <- QCM.run $ withTempDir $ \tmp -> do
            me <- Text.pack <$> PosixUser.getEffectiveUserName
            uid <- PosixUser.getEffectiveUserID
            let out = tmp </> "out"
            createDirectory out
            -- directories are made of a/b/c, files are always named f, so never collide
            forM_ entries $ \(path, isDir) -> do
                let p = out </> path
                createDirectoryIfMissing True p
                if isDir then pure () else writeFile (p </> "f") "x"
            m <- checkOf (ownedOutputDir (Ownership (Just me) Nothing Nothing) (Directory out))
            r <- checkOf (ownedOutputDir rootOwned (Directory out))
            pure (isSuccess m, if uid == 0 then Nothing else Just ("has another owner" `Text.isInfixOf` failureText r), not (null entries))
        assert mine
        assert (maybe True (== nonEmpty) roots)
  where
    genEntry = (,) <$> (foldr1 (</>) <$> listOf1 (elements ["a", "b", "c"])) <*> elements [False, True]

-------------------------------------------------------------------------------
-- As root (e.g. under @podman unshare@): a real chown to another account.

asRoot :: IO ()
asRoot = do
    uid <- PosixUser.getEffectiveUserID
    accounts <- traverse (\n -> try (PosixUser.userID <$> PosixUser.getUserEntryForName n)) ["daemon", "bin"] :: IO [Either IOException PosixT.UserID]
    case (uid, accounts) of
        (0, [Right daemon, Right bin]) -> withTempDir $ \tmp -> do
            let out = tmp </> "out"
                toDaemon = Ownership (Just "daemon") Nothing (Just 0o750)
                node = ownedOutputDir toDaemon (Directory out)
            -- created owned by the account
            upOf node
            (o1, _, m1) <- ownerGroupMode out
            assertEqual "the leaf is daemon's" (daemon) o1
            assertEqual "its mode" 0o750 (m1 `mod` 0o10000)
            -- what the account writes keeps it satisfied
            writeFile (out </> "artifact") "x"
            Posix.setOwnerAndGroup (out </> "artifact") (daemon) (-1)
            checkOf node >>= \c -> assertBool ("satisfied: " <> show c) (isSuccess c)
            -- an entry of another account (or root's): refused, nothing re-owned
            writeFile (out </> "roots") "x"
            Posix.setOwnerAndGroup (out </> "artifact") (bin) (-1)
            checkOf node >>= \c -> assertBool ("refused: " <> show c) (isFailure c)
            -- handing that tree to bin: bin's artifact is fine, root's file is not, so nothing moves
            res <- try (upOf (ownedOutputDir (Ownership (Just "bin") Nothing Nothing) (Directory out)))
            case res of
                Left (ForeignTree _ _) -> pure ()
                Right () -> assertFailure "handed root's file to bin"
            (o2, _, _) <- ownerGroupMode out
            assertEqual "the leaf is still daemon's" (daemon) o2
            (o3, _, _) <- ownerGroupMode (out </> "roots")
            assertEqual "root's file is still root's" 0 o3
        _ -> hPutStrLn stderr "SKIPPED: as root: not uid 0 (run under `podman unshare` with -p '/as root/'), or no daemon/bin accounts"
