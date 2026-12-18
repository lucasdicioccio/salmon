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
disaster drills and low-SLA services; the Patroni tier for real traffic is
not wired here yet.

Every secret is pre-provisioned on the machine that reads it: the pair's
passfiles where "SreBox.PostgresPairPrereqs" says, and each application
role's @.pgpass@ under the declared directories. This binary moves none.
-}
module ControlPlane (main, configure, loadSeed, loadSeedWith) where

import Control.Exception (throwIO)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Text as Text
import Options.Applicative (execParser, fullDesc, header, info, progDesc)
import Options.Generic (ParseRecord (..))
import System.Directory (makeAbsolute)
import System.FilePath (isAbsolute, takeDirectory, (</>))

import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Nodes.Self as Self
import Salmon.Op.Configure (Configure (..))
import Salmon.Reporter (reportPrint)
import SreBox.TerraformState (OutputsHandle (..), TerraformSource (..), readOutputs, renderReadError)

import qualified ControlPlane.Gen as Gen
import qualified ControlPlane.Terraform as Terraform
import ControlPlane.Ops (program)
import ControlPlane.Seed
import ControlPlane.Spec

main :: IO ()
main = do
    let desc =
            fullDesc
                <> progDesc "A Postgres pair, its bouncers, application instances, load balancers and DNS, from one declaration"
                <> header "salmon-control-plane"
    cmd <- execParser (info parseRecord desc)
    CLI.execCommandOrSeedWith Serve.reportText reportPrint configure program cmd

{- | Reads the declaration and derives the directive, refusing (with every
problem) before anything is printed that a @run up@ could act on.
-}
configure :: Configure IO Seed Spec
configure = Configure $ \seed -> do
    result <- loadSeedWith seed.seedTerraformOutputs seed.seedFile
    cp <- either (\why -> throwIO (userError ("salmon-control-plane: " <> why))) pure result
    self <- Self.readSelfPath_linux
    case Gen.gen self cp of
        Right plan -> pure (ControlPlane plan)
        Left problems -> throwIO (userError ("salmon-control-plane: " <> Text.unpack (Text.intercalate "; " problems)))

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
loadSeedWith outputsOverride path = do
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
                        v <- first (Text.unpack . Text.intercalate "; ") (Terraform.fillFromOutputs outs t' decl)
                        pure (setKey "cp_terraform" (Aeson.toJSON t') v)
            pure (anchored home <$> (filled >>= Aeson.parseEither Aeson.parseJSON))
  where
    terraformOf v = Aeson.withObject "ControlPlaneSeed" (\o -> (,) v <$> o Aeson..:? "cp_terraform") v
    withSource f h = h{handleSource = f h.handleSource}
    anchorSource home (CapturedOutputs p) = CapturedOutputs (anchor home p)
    anchorSource home (LiveWorkdir d ws) = LiveWorkdir (anchor home d) ws
    setKey k x (Aeson.Object o) = Aeson.Object (KeyMap.insert k x o)
    setKey _ _ v = v
    anchored home cp = cp{cp_apps = [app{app_binary = anchor home app.app_binary} | app <- cp.cp_apps]}
    anchor home p
        | null p || isAbsolute p = p
        | otherwise = home </> p
