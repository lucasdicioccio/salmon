{- | Layer 0: what @salmon-dev-host@ declares, read as the fold reads it. No
node's @up@ or @down@ is run: they would call @apt-get@ and @setcap@ on the
machine running the suite.
-}
module Test.DevHostSpec (tests) where

import qualified Data.Aeson as Aeson
import Data.Dynamic (fromDynamic)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

-- `Dag.foldDag` needs these selectors in scope (GHC solves `HasField` only then).
import Salmon.Builtin.Extension (Extension, dynamics, evalDeps, help, notes, ref)
import Salmon.Builtin.Nodes.Debian.Package (Package (..), isPackageNode)
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))

import DevHost

tests :: TestTree
tests =
    testGroup
        "salmon-dev-host (the dev host's prerequisites)"
        [ testCase "the packages are the listed ones, each once" packagesAreTheListedOnes
        , testCase "without the rootfs, no debootstrap node and the same packages" withoutRootfs
        , testCase "each grant waits for the package that brings its binary" grantsWaitForTheirPackage
        , testCase "the smoke rootfs is the smoke fixture's nodes" smokeRootfsIsTheFixtures
        , testCase "every package says why it is there" everyPackageSaysWhy
        , testCase "nothing collides" nothingCollides
        , testCase "the directive survives JSON" directiveRoundTrips
        ]

spec :: Spec
spec = defaultSpec "operator"

dagOf :: Spec -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps . run program

packagesOf :: Spec -> [Package]
packagesOf s =
    [ pkg
    | act <- Map.elems (Dag.dagNodes (dagOf s))
    , isPackageNode act.extension
    , pkg <- mapMaybe fromDynamic act.extension.dynamics
    ]

listed :: Set.Set Package
listed = Set.fromList [pkg | p <- [minBound .. maxBound], (pkg, _) <- hostPackages p]

-- debootstrap's chown brings coreutils; nothing else is pulled in beyond the lists.
expected :: Set.Set Package
expected = Set.insert (Package (Text.pack "coreutils")) listed

packagesAreTheListedOnes :: IO ()
packagesAreTheListedOnes = do
    let pkgs = packagesOf spec
    assertEqual "one node per package" (length pkgs) (Set.size (Set.fromList pkgs))
    assertEqual "the package set" expected (Set.fromList pkgs)

withoutRootfs :: IO ()
withoutRootfs = do
    let bare = spec{specSmokeRootfs = False}
        refs = Map.keysSet (Dag.dagNodes (dagOf bare))
    assertBool "no debootstrap node" (not (Set.member (mkRef (Text.pack "debootstrap") (smokeRootfsOf bare.specRoot)) refs))
    assertEqual "the listed packages" listed (Set.fromList (packagesOf bare))

debRef :: String -> Ref
debRef name = mkRef (Text.pack "debian-deb") (Text.pack name)

grantRef :: FilePath -> [Text.Text] -> Ref
grantRef path caps = mkRef (Text.pack "grant-capabilities") (path, Text.intercalate (Text.pack ",") caps)

grantsWaitForTheirPackage :: IO ()
grantsWaitForTheirPackage = do
    let dag = dagOf spec
        has r = Map.member r (Dag.dagNodes dag)
        capsh = grantRef capshPath capshCapabilities
        qemu = grantRef qemuPath qemuCapabilities
    assertBool "capsh grant declared" (has capsh)
    assertBool "qemu grant declared" (has qemu)
    assertBool "capsh's grant after libcap2-bin" (debRef "libcap2-bin" `elem` Dag.dependenciesOf dag capsh)
    assertBool "qemu's grant after qemu-system-x86" (debRef "qemu-system-x86" `elem` Dag.dependenciesOf dag qemu)

smokeRootfsIsTheFixtures :: IO ()
smokeRootfsIsTheFixtures = do
    let dag = dagOf spec
        rootfs = "/var/lib/salmon-test-vms/smoke/root"
        tree = mkRef (Text.pack "debootstrap") rootfs
    assertEqual "where Test.QemuSmokeSpec looks" rootfs (smokeRootfsOf spec.specRoot)
    assertBool "debootstrapped there" (Map.member tree (Dag.dagNodes dag))
    assertBool "after debootstrap is installed" (debRef "debootstrap" `elem` Dag.dependenciesOf dag tree)
    assertBool "after Debian's keyring is installed" (debRef "debian-archive-keyring" `elem` Dag.dependenciesOf dag tree)

everyPackageSaysWhy :: IO ()
everyPackageSaysWhy = do
    let groups =
            [ act.extension
            | act <- Map.elems (Dag.dagNodes (dagOf spec))
            , Text.isPrefixOf (Text.pack "packages for") act.extension.help
            ]
        reasons = concatMap (.notes) groups
    assertEqual "two groups" 2 (length groups)
    assertEqual
        "one reason per package"
        (Set.map pkgName listed)
        (Set.fromList [Text.takeWhile (/= ':') n | n <- reasons])
    assertBool "no empty reason" (all (\n -> Text.length (Text.dropWhile (/= ':') n) > 2) reasons)

nothingCollides :: IO ()
nothingCollides = assertEqual "conflicts" 0 (length (Dag.dagConflicts (dagOf spec)))

directiveRoundTrips :: IO ()
directiveRoundTrips = do
    assertEqual "default" (Just spec) (Aeson.decode (Aeson.encode spec))
    let bare = spec{specSmokeRootfs = False, specRoot = "/srv/vms"}
    assertEqual "changed" (Just bare) (Aeson.decode (Aeson.encode bare))
