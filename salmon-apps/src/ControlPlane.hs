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
module ControlPlane (main, configure, loadSeed) where

import Control.Exception (throwIO)
import qualified Data.Aeson as Aeson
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

import qualified ControlPlane.Gen as Gen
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
    result <- loadSeed seed.seedFile
    cp <- either (\why -> throwIO (userError ("salmon-control-plane: " <> why))) pure result
    self <- Self.readSelfPath_linux
    case Gen.gen self cp of
        Right plan -> pure (ControlPlane plan)
        Left problems -> throwIO (userError ("salmon-control-plane: " <> Text.unpack (Text.intercalate "; " problems)))

{- | The declaration in a file, the applications' binaries anchored at its
directory when relative.
-}
loadSeed :: FilePath -> IO (Either String ControlPlaneSeed)
loadSeed path = do
    bytes <- LByteString.readFile path
    home <- takeDirectory <$> makeAbsolute path
    pure (anchored home <$> Aeson.eitherDecode bytes)
  where
    anchored home cp = cp{cp_apps = [app{app_binary = anchor home app.app_binary} | app <- cp.cp_apps]}
    anchor home p
        | null p || isAbsolute p = p
        | otherwise = home </> p
