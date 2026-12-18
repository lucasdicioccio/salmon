{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Step 6 of L1 in @specs/multi-user-privilege-separation.md@: "Cabal",
"Git", "Npm" and "Spago" take an 'Invoker' rather than a
@'Track'' ('Binary' x)@.

Two things are pinned. Every existing declaration (an 'asSelf' invoker)
renders exactly as it did when the constructors took a binary: the whole
expanded graph (shape, every 'Ref', every representative) is compared with
a copy of each constructor as it was ('legacy'), by QuickCheck and by
literal 'Ref's. Another identity changes the root node's 'Ref' (the
'RunAs' joins its key, CLAUDE.md's convention), appends the @runs as@ note,
puts the identity's provisioning in the graph, and renders every command
under the wrapper; for "Git"'s clones it also declares the clone directory
owned by that account.

The Layer 2 case runs what the nodes render (the wrapper argv and the
@cwd@) inside a rootless podman container where the test is root: a clone,
a pull and a @cabal build@ as a @builder@ account. It also pins what the
conversion does /not/ make work on its own (see the module notes).
-}
module Test.InvokerBuildToolsSpec (tests) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (Exception, bracket_, throwIO, try)
import Control.Monad (unless, void)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, takeDirectory, (</>))
import System.Process (CmdSpec (..), CreateProcess (..), readProcessWithExitCode)
import Test.QuickCheck (Gen, Property, counterexample, elements, forAll, listOf, listOf1, oneof, (.&&.), (=/=), (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Op, Track', deps, dynamics, evalDeps, help, nodeps, noop, notes, op, ref, up)
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), Report (..), withBinary)
import qualified Salmon.Builtin.Nodes.Cabal as Cabal
import Salmon.Builtin.Nodes.Filesystem (Directory (..), File (..), dir, fileOp)
import qualified Salmon.Builtin.Nodes.Git as Git
import qualified Salmon.Builtin.Nodes.Npm as Npm
import Salmon.Builtin.Nodes.RunAs
import qualified Salmon.Builtin.Nodes.Spago as Spago
import Salmon.Builtin.Nodes.User (Group (..), User (..))
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Graph (Graph (..))
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Ref (Ref (..), mkRef)
import Salmon.Op.Track (Track (..), run)
import Salmon.Reporter (Reporter, ReporterM (..), runReporter, silent)
import SreBox.CabalBuilding (cabalRepoOnlyBuild, cabalRepoOnlyBuildAs, cabalRepoOnlyBuildWith)
import SreBox.GuestFixtures (builderTag)

import qualified Salmon.Builtin.Nodes.Podman as Podman
import System.IO (hPutStrLn, stderr)
import Test.Harness (freshContainerName, requireExecutable, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Cabal, Git, Npm, Spago take an Invoker"
        [ testGroup
            "run as self, every declaration renders as before"
            [ testProperty "the whole graph equals the pre-Invoker constructor's, for every constructor" prop_selfAsBefore
            , testCase "the Refs, pinned" pinnedRefs
            , testCase "invokerRef: the bare key for self, (key, runAs) otherwise" invokerRefKeys
            , testCase "cabalRepoOnlyBuild is cabalRepoOnlyBuildWith inheritEnv RunAsSelf" recipeSelf
            ]
        , testGroup
            "run as another identity"
            [ testProperty "only the root's Ref changes and a runs-as note is appended" prop_otherRoot
            , testProperty "two identities are two Refs" prop_identitiesDistinct
            , testCase "the Ref keys are (old key, runAs)" otherRefKeys
            , testCase "every command renders under the wrapper, cwd kept" otherArgv
            , testCase "a clone declares its clone directory owned by the account" cloneDirOwned
            , testCase "the recipe runs the clone and the build as builder" recipeBuilder
            , testCase "the recipe's clone and build run in a clean env keeping PATH; only their notes change" recipeCleanEnv
            ]
        , testCase "Layer 2: clone, pull and cabal build as builder in a container" layer2Builder
        ]

-------------------------------------------------------------------------------
-- Rendering a whole graph: every node's Ref and representative, and the shape.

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

rootOf :: Op -> Maybe (Ref, Dag.Representative)
rootOf o = case render o of Rendered l _ -> l

-- | Every action node in the expanded graph.
nodesOf :: Op -> [(Text, Ref, [Text])]
nodesOf = go . evalDeps
  where
    go (x :< g) = here x <> concatMap go (toList' g)
    here :: Op -> [(Text, Ref, [Text])]
    here x = case x.node of
        Actions a -> [(a.shorthand, a.extension.ref, a.extension.notes)]
        Actionless -> []
    toList' :: Graph a -> [a]
    toList' g = case g of
        Vertices xs -> xs
        Connect a b -> toList' a <> toList' b
        Overlay a b -> toList' a <> toList' b

-------------------------------------------------------------------------------
-- Inputs.

binaryOf :: Text -> Track' (Binary x)
binaryOf n = Track (const (op "binary" nodeps (\a -> a{ref = mkRef "binary" n})))

identity :: Track' RunAs
identity = Track $ \r -> op "identity" nodeps $ \a -> a{ref = mkRef "identity" (describeRunAs r)}

mkrepo :: Track' Git.Repo
mkrepo = Track $ \r -> op "mkrepo" nodeps $ \a -> a{ref = mkRef "mkrepo" (Git.clonedir r)}

mkauthor :: Track' Git.Author
mkauthor = Track $ \au -> op "mkauthor" nodeps $ \a -> a{ref = mkRef "mkauthor" au.getAuthor}

mktar :: Track' FilePath
mktar = Track $ \p -> op "mktar" nodeps $ \a -> a{ref = mkRef "mktar" p}

data Inputs = Inputs
    { inCabal :: Cabal.Cabal
    , inFlags :: Cabal.CabalFlags
    , inPath :: FilePath
    , inPath2 :: FilePath
    , inRepo :: Git.Repo
    , inFiles :: [FilePath]
    , inText :: Text
    , inText2 :: Text
    , inMsg :: Maybe Text
    }

instance Show Inputs where
    show i =
        unwords
            [ show i.inCabal
            , show (length i.inFlags)
            , i.inPath
            , i.inPath2
            , show i.inRepo
            , show i.inFiles
            , show i.inText
            , show i.inText2
            , show i.inMsg
            ]

genText :: Gen Text
genText = Text.pack <$> oneof [elements ["", "app", "exe:app", "a b"], listOf1 (elements "abz-_. :")]

genPath :: Gen FilePath
genPath = oneof [elements ["/srv/build", "./git-repos/", "/opt/builds/bin/x.tgz", "rel"], ("/" <>) <$> listOf1 (elements "ab/_.")]

genInputs :: Gen Inputs
genInputs =
    Inputs
        <$> (Cabal.Cabal <$> genPath <*> genText)
        <*> listOf (pure Cabal.AllowNewer)
        <*> genPath
        <*> genPath
        <*> (Git.Repo <$> genPath <*> genText <*> (Git.Remote <$> genText) <*> (Git.Branch <$> genText))
        <*> listOf genPath
        <*> genText
        <*> genText
        <*> oneof [pure Nothing, Just <$> genText]

genUserRunAs :: Gen RunAs
genUserRunAs = RunAsUser <$> genMechanism <*> (User <$> genText)
  where
    genMechanism = oneof [pure ViaSudo, pure ViaRunuser, ViaSetpriv . Group <$> genText]

-------------------------------------------------------------------------------
-- Every converted constructor, and a copy of it as it was before.

data Case
    = CabalBuild
    | CabalInstall
    | CabalTest
    | CabalSDist
    | CabalUpload
    | CabalPublish
    | NpmInstall
    | SpagoBuild
    | SpagoBundle
    | GitRepo
    | GitRepoFull
    | GitAddFiles
    | GitCommit
    | GitTag
    | GitRemote
    | GitPush
    deriving (Show, Eq, Enum, Bounded)

files :: Inputs -> [File "change"]
files i = fmap PreExisting i.inFiles

commitMsg :: Inputs -> Git.CommitMessage
commitMsg i = Git.CommitMessage (Git.Headline i.inText) i.inText2

modrepo :: Op
modrepo = op "modrepo" nodeps $ \a -> a{ref = mkRef "modrepo" ("m" :: Text)}

-- | The constructor under an invoker built from the given identity.
new :: Case -> (forall x. Track' (Binary x) -> Invoker x) -> Inputs -> Op
new c inv i = case c of
    CabalBuild -> Cabal.build silent (inv (binaryOf "cabal")) i.inFlags i.inCabal
    CabalInstall -> Cabal.install silent (inv (binaryOf "cabal")) i.inFlags i.inCabal i.inPath
    CabalTest -> Cabal.test silent (inv (binaryOf "cabal")) i.inFlags i.inCabal i.inPath
    CabalSDist -> Cabal.sdist silent (inv (binaryOf "cabal")) i.inCabal i.inPath
    CabalUpload -> Cabal.upload silent (inv (binaryOf "cabal")) mktar i.inPath
    CabalPublish -> Cabal.publish silent (inv (binaryOf "cabal")) mktar i.inPath
    NpmInstall -> Npm.install silent (inv (binaryOf "npm")) (Npm.Npm i.inPath)
    SpagoBuild -> Spago.build silent (inv (binaryOf "spago")) (Spago.Spago i.inPath)
    SpagoBundle -> Spago.bundleApp silent (inv (binaryOf "spago")) (Spago.Spago i.inPath) i.inText i.inPath2
    GitRepo -> Git.repo silent (inv (binaryOf "git")) i.inRepo
    GitRepoFull -> Git.repoFull silent (inv (binaryOf "git")) i.inRepo
    GitAddFiles -> Git.addfiles silent (inv (binaryOf "git")) mkrepo i.inRepo (files i)
    GitCommit -> Git.commit silent (inv (binaryOf "git")) mkrepo mkauthor i.inRepo (Git.Author i.inText2) (commitMsg i) modrepo
    GitTag -> Git.tag silent (inv (binaryOf "git")) mkrepo i.inRepo (Git.TagName i.inText) i.inMsg
    GitRemote -> Git.remote silent (inv (binaryOf "git")) mkrepo i.inRepo (Git.RemoteName i.inText) (Git.Remote i.inText2)
    GitPush -> Git.push silent (inv (binaryOf "git")) mkrepo i.inRepo (Git.Remote i.inText2) (Git.RemoteName i.inText) modrepo

{- | The constructors as they were on master before this change (taking a
@'Track'' ('Binary' x)@ and calling 'withBinary'), less their @up@, which no
representative reads.
-}
legacy :: Case -> Inputs -> Op
legacy c i = case c of
    CabalBuild ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.Build i.inFlags i.inCabal) $ \_ ->
            op "cabal-build" nodeps $ \a -> a{help = "cabal builds a target", ref = mkRef "cabal-build" (show i.inCabal)}
    CabalInstall ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.Install i.inFlags i.inCabal i.inPath) $ \_ ->
            op "cabal-install" (deps [dir (Directory i.inPath)]) $ \a -> a{help = "cabal builds a target", ref = mkRef "cabal-install" (show i.inCabal)}
    CabalTest ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.Test i.inCabal) $ \_ ->
            op "cabal-test" (deps [dir (Directory i.inPath)]) $ \a -> a{help = "cabal tests a target", ref = mkRef "cabal-test" (show i.inCabal)}
    CabalSDist ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.SDist i.inCabal i.inPath) $ \_ ->
            op "cabal-sdist" (deps [dir (Directory i.inPath)]) $ \a -> a{help = "cabal sdist a package", ref = mkRef "cabal-sdist" (i.inPath, i.inCabal.cabalTarget)}
    CabalUpload ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.Upload Cabal.Candidate i.inPath) $ \_ ->
            op "cabal-upload" (deps [run mktar i.inPath]) $ \a -> a{help = "cabal uploads a package", ref = mkRef "cabal-upload" i.inPath}
    CabalPublish ->
        withBinary (binaryOf "cabal") Cabal.cabalRun (Cabal.Upload Cabal.Public i.inPath) $ \_ ->
            op "cabal-publishes" (deps [run mktar i.inPath]) $ \a -> a{help = "cabal publishes a package", ref = mkRef "cabal-publish" i.inPath}
    NpmInstall ->
        withBinary (binaryOf "npm") Npm.npmRun (Npm.Install (Npm.Npm i.inPath)) $ \_ ->
            op "npm-install" nodeps $ \a -> a{help = "npm installs a project", ref = mkRef "npm-install" (show (Npm.Npm i.inPath))}
    SpagoBuild ->
        withBinary (binaryOf "spago") Spago.spagoRun (Spago.Build (Spago.Spago i.inPath)) $ \_ ->
            op "spago-build" nodeps $ \a -> a{help = "spago builds a target", ref = mkRef "spago-build" (show (Spago.Spago i.inPath))}
    SpagoBundle ->
        withBinary (binaryOf "spago") Spago.spagoRun (Spago.BundleApp (Spago.Spago i.inPath) i.inText i.inPath2) $ \_ ->
            op "spago-build" (deps [dir (Directory (takeDirectory i.inPath2))]) $ \a -> a{help = "spago bundles a target", ref = mkRef "spago-bundle" i.inPath2}
    GitRepo -> legacyRepo Git.Shallow
    GitRepoFull -> legacyRepo Git.Full
    GitAddFiles -> case files i of
        [] -> noop "git-add-nothing"
        fs ->
            let repodir = Git.clonedir i.inRepo
                paths = fmap (makeRelative repodir) i.inFiles
             in withBinary (binaryOf "git") Git.gitModCommand (Git.AddFiles repodir paths) $ \_ ->
                    op "git-add" (deps (fmap (\x -> fileOp x `inject` run mkrepo i.inRepo) fs)) $ \a ->
                        a
                            { help = Text.unwords ["add", Text.pack (show (length fs)), "in repo", i.inRepo.repoLocalName]
                            , notes = fmap Text.pack paths
                            , ref = mkRef "git-add" (repodir, paths)
                            }
    GitCommit ->
        withBinary (binaryOf "git") Git.gitModCommand (Git.Commit (Git.clonedir i.inRepo) (Git.Author i.inText2) (commitMsg i)) $ \_ ->
            op "git-commit" (deps [run mkauthor (Git.Author i.inText2), modrepo `inject` run mkrepo i.inRepo]) $ \a ->
                a
                    { help = Text.unwords ["commits", i.inText, "on repo", i.inRepo.repoLocalName]
                    , ref = mkRef "commit" (i.inText, i.inRepo.repoLocalName)
                    }
    GitTag ->
        withBinary (binaryOf "git") Git.gitModCommand (Git.VerifyClean (Git.clonedir i.inRepo)) $ \_ ->
            withBinary (binaryOf "git") Git.gitModCommand (Git.Tag (Git.clonedir i.inRepo) (Git.TagName i.inText) i.inMsg) $ \_ ->
                op "git-tag" (deps [run mkrepo i.inRepo]) $ \a ->
                    a
                        { help = Text.unwords ["apply git tag", i.inText, "on repo", i.inRepo.repoLocalName]
                        , ref = mkRef "tag" (i.inText, i.inRepo.repoLocalName)
                        }
    GitRemote -> legacyRemote
    GitPush ->
        let branch = i.inRepo.repoBranch
         in withBinary (binaryOf "git") Git.gitULCommand (Git.Push (Git.clonedir i.inRepo) (Git.Remote i.inText2) branch) $ \_ ->
                op "git-push" (deps [legacyRemote, modrepo `inject` run mkrepo i.inRepo]) $ \a ->
                    a
                        { help = Text.unwords ["pushes", branch.getBranch, "of repo", i.inRepo.repoLocalName, "to", i.inText2]
                        , ref = mkRef "push" (i.inRepo.repoLocalName, i.inText2, branch.getBranch)
                        }
  where
    legacyRepo depth =
        let cd = Git.clonedir i.inRepo
         in withBinary (binaryOf "git") Git.gitDLcommand (Git.Clone depth i.inRepo.repoRemote i.inRepo.repoBranch cd) $ \_ ->
                withBinary (binaryOf "git") Git.gitDLcommand (Git.Pull i.inRepo.repoRemote i.inRepo.repoBranch cd) $ \_ ->
                    op "git-repo" (deps [dir (Directory i.inRepo.repoClonedir)]) $ \a ->
                        a{help = "clones and force sync a repo", ref = mkRef "repo" cd}
    legacyRemote =
        withBinary (binaryOf "git") Git.gitModCommand (Git.AddRemote (Git.clonedir i.inRepo) (Git.RemoteName i.inText) (Git.Remote i.inText2)) $ \_ ->
            op "git-add-remote" (deps [run mkrepo i.inRepo]) $ \a ->
                a
                    { help = Text.unwords ["add remote", i.inText, "on repo", i.inRepo.repoLocalName]
                    , ref = mkRef "remote" (i.inText, i.inRepo.repoLocalName)
                    }

-------------------------------------------------------------------------------
-- Run as self.

prop_selfAsBefore :: Property
prop_selfAsBefore =
    forAll ((,) <$> genInputs <*> elements [minBound .. maxBound]) $ \(i, c) ->
        let before = render (legacy c i)
         in counterexample (show c) $
                -- a RunAsSelf invoker with a provisioning track that must never run
                render (new c (\t -> Invoker t RunAsSelf identity) i) === before
                    .&&. render (new c asSelf i) === before

fixed :: Inputs
fixed =
    Inputs
        { inCabal = Cabal.Cabal "/srv/build/app" "exe:app"
        , inFlags = [Cabal.AllowNewer]
        , inPath = "/opt/builds/bin"
        , inPath2 = "/srv/www/app.js"
        , inRepo = Git.Repo "/srv/build" "app" (Git.Remote "https://git.example/app.git") (Git.Branch "main")
        , inFiles = ["/srv/build/app/README"]
        , inText = "v1"
        , inText2 = "origin"
        , inMsg = Nothing
        }

{- | The 'Ref' of each root under 'asSelf', as literals: what these nodes
were before the conversion, so a change to a key (or to 'mkRef') shows here
and not only as two sides of one expression moving together.
-}
pinnedRefs :: IO ()
pinnedRefs = do
    let got = [(c, fmap fst (rootOf (new c asSelf fixed))) | c <- [minBound .. maxBound]]
        was = [(c, fmap fst (rootOf (legacy c fixed))) | c <- [minBound .. maxBound]]
    assertEqual "the same Refs as the pre-Invoker constructors" was got
    assertEqual "pinned" pinned [(c, fmap unRef r) | (c, r) <- got]

pinned :: [(Case, Maybe Text)]
pinned =
    [ (CabalBuild, Just "6313079704581472951")
    , (CabalInstall, Just "4480818774397835139")
    , (CabalTest, Just "7329644667750469909")
    , (CabalSDist, Just "n6557396578056968309")
    , (CabalUpload, Just "6000975574857155032")
    , (CabalPublish, Just "n4413028494040879470")
    , (NpmInstall, Just "1811247666294267521")
    , (SpagoBuild, Just "5834817016756421630")
    , (SpagoBundle, Just "3932560552734451463")
    , (GitRepo, Just "n7459987332807810934")
    , (GitRepoFull, Just "n7459987332807810934")
    , (GitAddFiles, Just "878495804740066708")
    , (GitCommit, Just "n2199541767243108946")
    , (GitTag, Just "n6288920695383450173")
    , (GitRemote, Just "n2465508792882388204")
    , (GitPush, Just "n3534545114360251254")
    ]

invokerRefKeys :: IO ()
invokerRefKeys = do
    let bin = binaryOf "x" :: Track' (Binary "x")
        builder = runAsUser (User "builder")
    assertEqual "self: the bare key" (mkRef "k" ("a" :: Text, 1 :: Int)) (invokerRef (asSelf bin) "k" ("a" :: Text, 1 :: Int))
    assertEqual "other: the key and the identity" (mkRef "k" (("a" :: Text, 1 :: Int), builder)) (invokerRef (Invoker bin builder identity) "k" ("a" :: Text, 1 :: Int))
    assertBool "self and other differ" (invokerRef (asSelf bin) "k" ("a" :: Text) /= invokerRef (Invoker bin builder identity) "k" ("a" :: Text))

recipeArgs :: RunAs -> Op
recipeArgs r =
    cabalRepoOnlyBuildAs silent r identity (recipeBase r) "app" "/unused" modrepo "exe:app" (Git.Remote "https://git.example/app.git") "main" "" []

-- | Relative for self (what 'cabalRepoOnlyBuild' passes), absolute otherwise.
recipeBase :: RunAs -> FilePath
recipeBase r = if r == RunAsSelf then "./git-repos/" else "/srv/build"

recipeWith :: EnvPolicy -> RunAs -> Op
recipeWith pol r =
    cabalRepoOnlyBuildWith pol silent r identity (recipeBase r) "app" "/unused" modrepo "exe:app" (Git.Remote "https://git.example/app.git") "main" "" []

recipeSelf :: IO ()
recipeSelf =
    assertEqual
        "the same graph"
        (render (cabalRepoOnlyBuild silent "app" "/unused" modrepo "exe:app" (Git.Remote "https://git.example/app.git") "main" "" []))
        (render (recipeWith inheritEnv RunAsSelf))

{- | 'cabalRepoOnlyBuildAs' is 'cabalRepoOnlyBuildWith' @'cleanEnv' ["PATH"]@
(owner's answer on PR #378), for self too: against the same recipe under
'inheritEnv' (what it was before), only the clone's and the build's notes
change (the policy's note added, before builder's @working directory:@ note,
which stays last), every 'Ref' and the shape stay.
-}
recipeCleanEnv :: IO ()
recipeCleanEnv = do
    let envNote = "environment: clean, keeping PATH; HOME, USER, LOGNAME of the target"
        working s = s `elem` ["git-repo", "cabal-build"]
        -- the env note goes before the working-directory one, which is last
        withEnvNote ns = let (h, t) = break ("working directory: " `Text.isPrefixOf`) ns in h <> [envNote] <> t
    mapM_
        ( \r -> do
            let now = nodesOf (recipeArgs r)
                before = nodesOf (recipeWith inheritEnv r)
                expected = [(s, rf, if working s then withEnvNote ns else ns) | (s, rf, ns) <- before]
            assertEqual (show r <> ": only the working nodes' notes change") expected now
            assertEqual (show r <> ": the same graph as cleanEnv [PATH]") (render (recipeWith (cleanEnv ["PATH"]) r)) (render (recipeArgs r))
            assertBool (show r <> ": both working nodes are there") (length [() | (s, _, _) <- now, working s] == 2)
        )
        [RunAsSelf, builder]

-------------------------------------------------------------------------------
-- Run as another identity.

prop_otherRoot :: Property
prop_otherRoot =
    forAll ((,,) <$> genInputs <*> elements [minBound .. maxBound] <*> genUserRunAs) $ \(i, c, r) ->
        let self = rootOf (new c asSelf i)
            other = rootOf (new c (\t -> Invoker t r identity) i)
            withNote rep = rep{Dag.repNotes = rep.repNotes <> ["runs as " <> describeRunAs r]}
         in counterexample (show c) $ case (self, other, c, i.inFiles) of
                (_, _, GitAddFiles, []) -> other === self -- a noop: nothing runs, nothing to key
                (Just (sref, srep), Just (oref, orep), _, _) ->
                    orep === withNote srep .&&. oref =/= sref
                _ -> counterexample "a root without an action" False

prop_identitiesDistinct :: Property
prop_identitiesDistinct =
    forAll ((,,,) <$> genInputs <*> elements (filter (/= GitAddFiles) [minBound .. maxBound]) <*> genUserRunAs <*> genUserRunAs) $ \(i, c, r1, r2) ->
        (r1 /= r2) ==> (fmap fst (rootOf (new c (\t -> Invoker t r1 identity) i)) =/= fmap fst (rootOf (new c (\t -> Invoker t r2 identity) i)))

otherRefKeys :: IO ()
otherRefKeys = do
    let b = runAsUser (User "builder")
        inv :: Track' (Binary x) -> Invoker x
        inv t = Invoker t b identity
        refOf c = fmap fst (rootOf (new c inv fixed))
    assertEqual "cabal-build" (Just (mkRef "cabal-build" (show fixed.inCabal, b))) (refOf CabalBuild)
    assertEqual "cabal-sdist" (Just (mkRef "cabal-sdist" ((fixed.inPath, fixed.inCabal.cabalTarget), b))) (refOf CabalSDist)
    assertEqual "npm-install" (Just (mkRef "npm-install" (show (Npm.Npm fixed.inPath), b))) (refOf NpmInstall)
    assertEqual "spago-bundle" (Just (mkRef "spago-bundle" (fixed.inPath2, b))) (refOf SpagoBundle)
    assertEqual "repo" (Just (mkRef "repo" (Git.clonedir fixed.inRepo, b))) (refOf GitRepo)
    assertEqual "push" (Just (mkRef "push" (("app" :: Text, "origin" :: Text, "main" :: Text), b))) (refOf GitPush)

-- | Thrown by a reporter on 'CommandStart', before any process is created.
newtype Stopped = Stopped CreateProcess

instance Show Stopped where
    show (Stopped p) = "Stopped " <> show p.cmdspec

instance Exception Stopped

stopAtStart :: Reporter Report
stopAtStart = ReporterM $ \r -> case unwrap r of
    CommandStart p -> throwIO (Stopped p)
    _ -> pure ()
  where
    unwrap (Requested _ x) = unwrap x
    unwrap x = x

upOf :: Op -> IO ()
upOf o = case o.node of
    Actions a -> a.extension.up
    Actionless -> assertFailure "no action"

-- | What the node's @up@ would start first: argv and cwd, with no process made.
firstCommand :: Op -> IO (CmdSpec, Maybe FilePath)
firstCommand o = do
    res <- try (upOf o)
    case res of
        Left (Stopped p) -> pure (p.cmdspec, p.cwd)
        Right () -> assertFailure "nothing was started" >> error "unreachable"

builder :: RunAs
builder = runAsUser (User "builder")

asBuilder :: Track' (Binary x) -> Invoker x
asBuilder t = Invoker t builder identity

stop :: Report -> IO ()
stop = runReporter stopAtStart

otherArgv :: IO ()
otherArgv = do
    let wrap xs = RawCommand "runuser" (["-u", "builder", "--"] <> xs)
    withTempDir $ \tmp -> do
        b <- firstCommand (Cabal.build cabalR (asBuilder (binaryOf "cabal")) [] (Cabal.Cabal "/srv/build/app" "app"))
        assertEqual "cabal build" (wrap ["cabal", "build", "app"], Just "/srv/build/app") b
        n <- firstCommand (Npm.install (ReporterM (\(Npm.NpmInstall _ x) -> stop x)) (asBuilder (binaryOf "npm")) (Npm.Npm "/srv/web"))
        assertEqual "npm install" (wrap ["npm", "install"], Just "/srv/web") n
        s <- firstCommand (Spago.build (ReporterM spagoR) (asBuilder (binaryOf "spago")) (Spago.Spago "/srv/web"))
        assertEqual "spago build" (wrap ["spago", "build"], Just "/srv/web") s
        let repo = Git.Repo tmp "app" (Git.Remote "/srv/origin") (Git.Branch "main")
        cl <- firstCommand (Git.repo (ReporterM gitR) (asBuilder (binaryOf "git")) repo)
        assertEqual "git clone" (wrap ["git", "clone", "--recurse-submodules", "-b", "main", "--depth", "1", "/srv/origin", tmp </> "app"], Nothing) cl
        -- with a .git there, the clone is skipped and the pull is first
        createDirectoryIfMissing True (tmp </> "app" </> ".git")
        pl <- firstCommand (Git.repo (ReporterM gitR) (asBuilder (binaryOf "git")) repo)
        assertEqual "git pull, in the clone" (wrap ["git", "pull", "/srv/origin", "main"], Just (tmp </> "app")) pl

cabalR :: Reporter Cabal.Report
cabalR = ReporterM $ \r -> case r of
    Cabal.CabalBuild _ x -> stop x
    Cabal.CabalInstall _ x -> stop x
    Cabal.CabalTest _ x -> stop x
    Cabal.CabalSDist _ x -> stop x
    Cabal.CabalUpload _ _ x -> stop x

spagoR :: Spago.Report -> IO ()
spagoR r = case r of
    Spago.SpagoBuild _ x -> stop x
    Spago.SpagoBundle _ _ x -> stop x

gitR :: Git.Report -> IO ()
gitR r = case r of
    Git.CloneRepo _ x -> stop x
    Git.PullRepo _ x -> stop x
    _ -> pure ()

cloneDirOwned :: IO ()
cloneDirOwned = do
    let repo = Git.Repo "/srv/build" "app" (Git.Remote "/srv/origin") (Git.Branch "main")
        dirs inv = [(rf, ns) | ("directory", rf, ns) <- nodesOf (Git.repo silent inv repo)]
        clonedirRef = mkRef "directory" ("/srv/build/app" :: FilePath)
        parentRef = mkRef "directory" ("/srv/build" :: FilePath)
    assertEqual "self: the enclosing directory only" [parentRef] (fmap fst (dirs (asSelf (binaryOf "git"))))
    let owned = dirs (asBuilder (binaryOf "git"))
    assertEqual "builder: the clone directory, then the enclosing one" [clonedirRef, parentRef] (fmap fst owned)
    assertEqual "the clone directory is the builder's" (Just ["owner builder"]) (ownerNotes <$> lookup clonedirRef owned)
    assertEqual "the enclosing directory is not given away" (Just []) (ownerNotes <$> lookup parentRef owned)
    let setpriv = RunAsUser (ViaSetpriv (Group "builders")) (User "builder")
        viaSetpriv = dirs (Invoker (binaryOf "git") setpriv identity)
    assertEqual "setpriv: the group too" (Just ["owner builder", "group builders"]) (ownerNotes <$> lookup clonedirRef viaSetpriv)
    -- the same clone as two accounts is one clone directory: the fold says so
    let two = deps [Git.repo silent (asBuilder (binaryOf "git")) repo, Git.repo silent (Invoker (binaryOf "git") (runAsUser (User "ci")) identity) repo]
        dag = Dag.foldDag Dag.sameRepresentative (evalDeps (op "both" two id))
    assertBool "two repo nodes" (length [() | (s, _, _) <- nodesOf (op "both" two id), s == "git-repo"] == 2)
    assertEqual "the clone directory conflicts" 1 (length (Dag.dagConflicts dag))
  where
    ownerNotes = filter (\n -> "owner " `Text.isPrefixOf` n || "group " `Text.isPrefixOf` n)

recipeBuilder :: IO ()
recipeBuilder = do
    let nodes = nodesOf (recipeArgs builder)
        selfNodes = nodesOf (recipeArgs RunAsSelf)
        note = "runs as builder via runuser"
        working = [(s, rf, ns) | (s, rf, ns) <- nodes, s `elem` ["git-repo", "cabal-build"]]
    assertEqual "a clone and a build" ["cabal-build", "git-repo"] (fmap (\(s, _, _) -> s) working)
    assertBool "both carry the runs-as note" (all (\(_, _, ns) -> note `elem` ns) working)
    assertBool "the account is provisioned" (any (\(s, _, _) -> s == "identity") nodes)
    assertBool "no other node runs as builder" (all (\(s, _, ns) -> s `elem` ["git-repo", "cabal-build"] || note `notElem` ns) nodes)
    assertBool
        "neither keeps its self Ref"
        (null [rf | (_, rf, _) <- working, rf `elem` [r | (s, r, _) <- selfNodes, s `elem` ["git-repo", "cabal-build"]]])

-------------------------------------------------------------------------------
-- Layer 2.

{- | In a rootless podman container of the guest builder image (the test is
root there, as salmon would be): the argv and @cwd@ the nodes render for
the @builder@ account, run with @podman exec@, which applies the @cwd@
before running the wrapper, as salmon does.

What a node does in-process (the clone directory's @dirWith@) cannot run on
this side (the account exists only in the container), so it is reproduced
with @mkdir@ and @chown@; @dirWith@'s own chown is covered by
"Test.FilesystemSpec".
-}
layer2Builder :: IO ()
layer2Builder = requireExecutable "podman" $ do
    (present, _, _) <- readProcessWithExitCode "podman" ["image", "exists", Text.unpack builderTag] ""
    case present of
        ExitFailure _ -> hPutStrLn stderr ("SKIPPED: " <> Text.unpack builderTag <> " is not built here (SreBox.GuestFixtures)")
        ExitSuccess -> do
            cname <- Text.unpack . Podman.getContainerName <$> freshContainerName
            bracket_ (start cname) (stopBox cname) (scenario cname)
  where
    start c = podman ["run", "-d", "--rm", "--network", "none", "--name", c, Text.unpack builderTag, "sleep", "infinity"]
    stopBox c = void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", c] "")
    podman args = do
        (code, out, err) <- readProcessWithExitCode "podman" args ""
        unless (code == ExitSuccess) (assertFailure ("podman " <> unwords args <> ": " <> show code <> "\n" <> out <> err))
    inBox c args = readProcessWithExitCode "podman" (["exec", c] <> args) ""
    root c script = podman ["exec", c, "sh", "-c", script]
    -- what salmon would start: the wrapper argv, in the cwd, with salmon's environment
    exec c env (RawCommand prog args, cwd) = inBox' c (maybe [] (\d -> ["-w", d]) cwd <> concatMap (\e -> ["-e", e]) env) (prog : args)
    exec _ _ (ShellCommand s, _) = assertFailure ("a shell command: " <> s) >> pure (ExitFailure 1, "", "")
    inBox' c opts args = readProcessWithExitCode "podman" (["exec"] <> opts <> [c] <> args) ""
    ownerOf c path = (\(_, o, _) -> filter (/= '\n') o) <$> inBox c ["stat", "-c", "%U", path]
    repoAt n = Git.Repo "/srv/build" n (Git.Remote "/srv/origin") (Git.Branch "main")
    scenario c = do
        root c $
            unlines
                [ "set -e"
                , "useradd -m builder"
                , "mkdir -p /srv/origin /srv/build && chown builder /srv/origin"
                , "runuser -u builder -- sh -c 'cd /srv/origin && git init -q -b main && git config user.email b@example && git config user.name b"
                    <> " && printf \"cabal-version: 2.4\\nname: app\\nversion: 0.1\\nexecutable app\\n  main-is: Main.hs\\n  build-depends: base\\n  default-language: Haskell2010\\n\" > app.cabal"
                    <> " && echo \"main = putStrLn \\\"hi\\\"\" > Main.hs && git add . && git commit -qm init'"
                , -- an offline cabal: no repository to bootstrap (the container has no network)
                  "mkdir -p /home/builder/.cabal && echo 'jobs: 1' > /home/builder/.cabal/config && chown -R builder /home/builder/.cabal"
                ]
        -- 1. without the clone directory it owns, builder cannot clone into root's /srv/build
        refused <- firstCommand (Git.repo (ReporterM gitR) (asBuilder (binaryOf "git")) (repoAt "elsewhere")) >>= exec c []
        case refused of
            (ExitFailure _, _, err) -> assertBool ("refused for permissions: " <> err) ("Permission denied" `isInfixOf` err)
            _ -> assertFailure "builder cloned into a directory it does not own"
        -- 2. with it (what cloneDirs declares), the clone is builder's
        root c "mkdir /srv/build/app && chown builder /srv/build/app"
        cloned <- firstCommand (Git.repo (ReporterM gitR) (asBuilder (binaryOf "git")) (repoAt "app")) >>= exec c []
        assertEqual "clone" ExitSuccess (fst3 cloned)
        ownerOf c "/srv/build/app/.git" >>= assertEqual "the clone's owner" "builder"
        -- 3. the pull, in the clone (rendered as Git.repo renders it once .git exists; see otherArgv)
        let pullCmd = prepare (commandAs builder Git.gitDLcommand) (Git.Pull (Git.Remote "/srv/origin") (Git.Branch "main") "/srv/build/app")
        pulled <- exec c [] (pullCmd.cmdspec, pullCmd.cwd)
        assertEqual ("pull: " <> thd3 pulled) ExitSuccess (fst3 pulled)
        -- 4. the build, in the clone, as builder
        built <- firstCommand (Cabal.build cabalR (asBuilder (binaryOf "cabal")) [] (Cabal.Cabal "/srv/build/app" "app"))
        -- salmon's own environment reaches the build: this image's CABAL_DIR is root's
        leaked <- exec c [] built
        case leaked of
            (ExitFailure _, out, err) -> assertBool ("the leaked CABAL_DIR: " <> out <> err) ("/cabal" `isInfixOf` (out <> err))
            _ -> assertFailure "cabal build as builder used root's CABAL_DIR and succeeded"
        ok <- exec c ["CABAL_DIR=/home/builder/.cabal"] built
        assertEqual ("cabal build: " <> snd3 ok <> thd3 ok) ExitSuccess (fst3 ok)
        ownerOf c "/srv/build/app/dist-newstyle" >>= assertEqual "the build's owner" "builder"
        -- 5. root's git refuses the builder's clone: a later root node in this repo fails
        (rootGit, _, rootErr) <- inBox c ["git", "-C", "/srv/build/app", "status", "--porcelain"]
        assertBool ("root's git in builder's clone: " <> rootErr) (rootGit /= ExitSuccess && "dubious ownership" `isInfixOf` rootErr)
    fst3 (a, _, _) = a
    snd3 (_, b, _) = b
    thd3 (_, _, x) = x
