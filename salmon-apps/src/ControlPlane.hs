{- | @salmon-control-plane@: one declaration unfolded into a Postgres pair,
its bouncers, application instances, nginx load balancers and a DNS
fan-out (@specs\/pg-ha-control-plane.md@, §4 and phase 5).

> salmon-control-plane config --file deployment.json | salmon-control-plane run up

The Seed -> Spec -> Ops split mirrors @salmon-migrator@:
"ControlPlane.Seed" is what an operator writes, "ControlPlane.Gen" derives
the directive from it (pure), "ControlPlane.Spec" is the directive, and
"ControlPlane.Ops" the graph.

The database tier is the operator-driven pair ("SreBox.PostgresPair"), which
by the owner's decision (spec, open questions) is the tier for tests,
disaster drills and low-SLA services, or, for a declaration with a
@cp_patroni@ key, a Patroni cluster ("ControlPlane.Patroni.Gen"), the
tier for real traffic.

Every secret is pre-provisioned on the machine that reads it: the pair's
passfiles where "SreBox.PostgresPairPrereqs" says, and each application
role's @.pgpass@ under the declared directories. This binary moves none.
-}
module ControlPlane (main, configure, Declaration (..), declarationWarnings, loadDeclaration, loadDeclarationWith, loadSeed, loadSeedWith, loadPatroniWith) where

import Control.Exception (throwIO)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Options.Applicative (fullDesc, header, info, progDesc)
import Options.Generic (ParseRecord (..))
import System.Directory (makeAbsolute)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (stderr)

import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Nodes.Self as Self
import Salmon.Op.Configure (Configure (..))
import Salmon.Reporter (reportPrint)
import SreBox.TerraformState (OutputsHandle (..), TerraformSource (..), readOutputs, renderReadError)

import qualified ControlPlane.Gen as Gen
import qualified ControlPlane.Patroni.Gen as PatroniGen
import ControlPlane.Patroni.Seed (PatroniControlPlaneSeed)
import qualified ControlPlane.Patroni.Seed as PatroniSeed
import qualified ControlPlane.Terraform as Terraform
-- the graph: its Debian packages are kept on run down (packagesKeptTrack there)
import ControlPlane.Ops (program)
import ControlPlane.Seed
import ControlPlane.Spec

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "A Postgres pair, its bouncers, application instances, load balancers and DNS, from one declaration"
                <> header "salmon-control-plane"
    cmd <- CLI.parseCommandLine (info parseRecord desc)
    CLI.execCommandOrSeedWith Serve.reportText reportPrint configure program cmd

{- | Reads the declaration and derives the directive, refusing (with every
problem) before anything is printed that a @run up@ could act on. What is
only worth a warning ('declarationWarnings') goes to stderr, and the
directive is printed all the same.
-}
configure :: Configure IO Seed Spec
configure = Configure $ \seed -> do
    result <- loadDeclarationWith seed.seedTerraformOutputs seed.seedFile
    decl <- either (\why -> throwIO (userError ("salmon-control-plane: " <> why))) pure result
    self <- Self.readSelfPath_linux
    spec <- case decl of
        PairDeclaration cp -> either refuse (pure . ControlPlane) (Gen.gen self cp)
        PatroniDeclaration cp -> either refuse (pure . PatroniControlPlane) (PatroniGen.genPatroni self cp)
    mapM_ (Text.hPutStrLn stderr . ("salmon-control-plane: warning: " <>)) (declarationWarnings decl)
    pure spec
  where
    refuse problems = throwIO (userError ("salmon-control-plane: " <> Text.unpack (Text.intercalate "; " problems)))

-- | A declaration, by its database tier.
data Declaration
    = PairDeclaration ControlPlaneSeed
    | PatroniDeclaration PatroniControlPlaneSeed
    deriving (Eq, Show)

-- | What an accepted declaration is worth warning about; it is unfolded all the same.
declarationWarnings :: Declaration -> [Text]
declarationWarnings (PairDeclaration _) = []
declarationWarnings (PatroniDeclaration cp) = PatroniGen.memberConnectionWarnings cp

-- | 'loadDeclarationWith' with the declaration's own Terraform outputs, if any.
loadDeclaration :: FilePath -> IO (Either String Declaration)
loadDeclaration = loadDeclarationWith Nothing

{- | The declaration in a file: a Patroni one when it has a @cp_patroni@ key
(read by 'loadPatroniWith'), else a pair's, read by 'loadSeedWith'. One with
both @cp_patroni@ and @cp_pair@ is refused rather than half-read.
-}
loadDeclarationWith :: Maybe FilePath -> FilePath -> IO (Either String Declaration)
loadDeclarationWith outputsOverride path = do
    bytes <- LByteString.readFile path
    case Aeson.eitherDecode bytes of
        Right (Aeson.Object o)
            | KeyMap.member "cp_patroni" o ->
                if present "cp_pair" o
                    then pure (Left "a declaration with cp_patroni has no cp_pair: the database tier is one or the other")
                    else fmap PatroniDeclaration <$> loadPatroniWith outputsOverride path
        _ -> fmap PairDeclaration <$> loadSeedWith outputsOverride path
  where
    present k o = maybe False (/= Aeson.Null) (KeyMap.lookup k o)

{- | The declaration in a file, the applications' binaries anchored at its
directory when relative, and the addresses it leaves to Terraform filled
in (see "ControlPlane.Terraform").
-}
loadSeed :: FilePath -> IO (Either String ControlPlaneSeed)
loadSeed = loadSeedWith Nothing

{- | 'loadSeed', with a captured @terraform output -json@ in place of the
source the declaration names (a captured file or a live root). A relative
path in the declaration (a captured file, or a @live_workdir@) is read from
the declaration's directory; one given here, from the current directory.
-}
loadSeedWith :: Maybe FilePath -> FilePath -> IO (Either String ControlPlaneSeed)
loadSeedWith = loadWith Terraform.PairShape (\home cp -> cp{cp_apps = [app{app_binary = anchorPath home app.app_binary} | app <- cp.cp_apps]})

{- | A Patroni declaration in a file ('loadSeedWith' for that shape): its
binaries anchored, and the addresses its @cp_terraform@ leaves to Terraform
(members, HAProxy boxes, bouncers, instances, load balancer boxes) filled in.
-}
loadPatroniWith :: Maybe FilePath -> FilePath -> IO (Either String PatroniControlPlaneSeed)
loadPatroniWith = loadWith Terraform.PatroniShape (\home cp -> cp{PatroniSeed.cp_apps = [app{app_binary = anchorPath home app.app_binary} | app <- cp.cp_apps]})

-- | Read, fill from Terraform (on the JSON, before decoding), decode, anchor.
loadWith :: (Aeson.FromJSON a) => Terraform.Shape -> (FilePath -> a -> a) -> Maybe FilePath -> FilePath -> IO (Either String a)
loadWith shape anchored outputsOverride path = do
    bytes <- LByteString.readFile path
    home <- takeDirectory <$> makeAbsolute path
    override <- traverse makeAbsolute outputsOverride
    case Aeson.eitherDecode bytes >>= Aeson.parseEither terraformOf of
        Left why -> pure (Left why)
        Right (decl, tf) -> do
            filled <- case (tf, override) of
                (Nothing, Nothing) -> pure (Right decl)
                (Nothing, Just _) -> pure (Left "--terraform-outputs was given, but the declaration has no cp_terraform naming what to read from it")
                (Just t, _) -> do
                    let t' = t{Terraform.tf_outputs = withSource (maybe (anchorSource home) (const . CapturedOutputs) override) t.tf_outputs}
                    r <- readOutputs t'.tf_outputs
                    pure $ do
                        outs <- first (Text.unpack . renderReadError) r
                        v <- first (Text.unpack . Text.intercalate "; ") (Terraform.fillFromOutputsIn shape outs t' decl)
                        pure (setKey "cp_terraform" (Aeson.toJSON t') v)
            pure (anchored home <$> (filled >>= Aeson.parseEither Aeson.parseJSON))
  where
    terraformOf v = Aeson.withObject "ControlPlaneSeed" (\o -> (,) v <$> o Aeson..:? "cp_terraform") v
    withSource f h = h{handleSource = f h.handleSource}
    anchorSource home (CapturedOutputs p) = CapturedOutputs (anchorPath home p)
    anchorSource home (LiveWorkdir d ws) = LiveWorkdir (anchorPath home d) ws
    setKey k x (Aeson.Object o) = Aeson.Object (KeyMap.insert k x o)
    setKey _ _ v = v

-- | A relative path, read from the declaration's directory.
anchorPath :: FilePath -> FilePath -> FilePath
anchorPath home p
    | null p || isAbsolute p = p
    | otherwise = home </> p
