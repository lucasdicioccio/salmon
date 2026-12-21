{- | The guest half of "Test.DebianPackageVmSpec": "SreBox.DebianPackageSmoke"
as an application binary, run on a real Debian machine.

It is an ordinary seed → directive → ops binary
('Salmon.Builtin.CommandLine.execCommandOrSeedWithRewrites'):

> salmon-debian-packages-fixture config --package NAME ... > directive.json
> salmon-debian-packages-fixture run up < directive.json      # as root
> salmon-debian-packages-fixture run down < directive.json

with 'Salmon.Builtin.Nodes.Debian.Package.batchPackages' registered, as
@salmon-migrator@ registers it. Given @--unbatched@ first, nothing is
registered, as for a binary built with plain @execCommandOrSeed@:

> salmon-debian-packages-fixture --unbatched run up < directive.json

The Layer 3 guests have no salmon on them, so the spec copies this binary over.
Build it for a guest with

> salmon-guest-fixtures config build --static | salmon-guest-fixtures run up

(it is one of 'SreBox.GuestFixtures.defaultTargets').
-}
module Main (main) where

import Options.Applicative (execParserPure, handleParseResult, info, prefs)
import Options.Generic (ParseRecord (..))
import System.Environment (getArgs)

import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Console as Console
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import Salmon.Reporter (reportPrint)

import qualified SreBox.DebianPackageSmoke as Smoke

main :: IO ()
main = do
    -- before argv is read: UTF-8 whatever the locale ("Salmon.Builtin.Console")
    Console.setupConsole
    args <- getArgs
    let (rewrites, rest) = case args of
            ("--unbatched" : more) -> ([], more)
            _ -> ([Debian.batchPackages reportPrint], args)
    cmd <- handleParseResult (execParserPure (prefs mempty) (info parseRecord mempty) rest)
    -- The graph is 'Smoke.packagesGraph', whose packages are removed on
    -- @run down@ by choice ('Debian.packagesRemovedOnDown' there).
    CLI.execCommandOrSeedWithRewrites
        Serve.reportText
        reportPrint
        rewrites
        Smoke.configure
        (Smoke.program reportPrint)
        cmd
