{-# LANGUAGE DeriveGeneric #-}

{- | The Debian package graph a Layer 3 guest converges (projectz feature
@48d02cd9@, "Layer 3: Debian package graph converges on a clean VM"), and the
local package source it converges from.

The graph is what an application declares: one
'Salmon.Builtin.Nodes.Debian.Package.deb' per package, each with its
'Debian.aptIndex' node, under a root. Run by @salmon-debian-packages-fixture@
(a real 'Salmon.Builtin.CommandLine.execCommandOrSeedWithRewrites' binary,
with or without 'Debian.batchPackages' registered) on the smoke guest.

The guests have no route out (the test bridge is host-only), so the packages
come from a flat apt repository the guest builds for itself
('renderRepoScript'): synthetic @Architecture: all@ packages
('syntheticPackages', one depending on another and one with a @postinst@)
packed with the guest's own @dpkg-deb@ and indexed with its @apt-ftparchive@.
'renderAptSourcesScript' then makes that repository apt's only source and
empties the lists, so the first pass starts from an index that has never heard
of any of the packages, as on a fresh cloud image.

Nothing here decides where that runs: "Test.DebianPackageVmSpec" runs both
scripts and the passes in a chroot of a throwaway overlay of the guest's root.
-}
module SreBox.DebianPackageSmoke (
    -- * The graph
    Seed (..),
    Spec (..),
    configure,
    program,
    packagesGraph,

    -- * The local package source
    SyntheticFile (..),
    SyntheticPackage (..),
    syntheticPackages,
    debFileName,
    renderControl,
    renderRepoScript,
    renderAptSourcesScript,
    validPackageName,
    shellQuote,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Char (isAsciiLower, isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Generic (ParseRecord)
import System.FilePath (takeDirectory, (</>))

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.Package as Debian
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter

-------------------------------------------------------------------------------
-- The graph

-- | @config --package NAME [--package NAME ...]@
newtype Seed = Seed {package :: [Text]}
    deriving (Show, Generic)

instance ParseRecord Seed

-- | The packages to have installed, in the order given.
newtype Spec = Spec {specPackages :: [Text]}
    deriving (Show, Eq, Generic)

instance ToJSON Spec
instance FromJSON Spec

configure :: Configure IO Seed Spec
configure = Configure (pure . Spec . (.package))

program :: Reporter Debian.Report -> Track' Spec
program r = Track (packagesGraph r)

{- | One 'Debian.debWith' per package under a root, as a recipe declares them.
With no package the root has nothing under it. Its @run down@ removes them
('Debian.packagesRemovedOnDown'): the removal is what the Layer 3 cases test.
-}
packagesGraph :: Reporter Debian.Report -> Spec -> Op
packagesGraph r s =
    Debian.packagesRemovedOnDown $
        op "debian-packages" (deps [Debian.debWith r (Debian.Package p) | p <- s.specPackages]) $ \actions ->
            actions
                { help = "the Debian packages of the package-graph smoke test"
                , notes = s.specPackages
                , ref = mkRef "debian-package-smoke" s.specPackages
                }

-------------------------------------------------------------------------------
-- The local package source

data SyntheticFile = SyntheticFile
    { fileRelPath :: FilePath
    -- ^ under the package's root, without a leading @/@
    , fileMode :: Text
    -- ^ for @chmod@, e.g. @0644@
    , fileContents :: Text
    }
    deriving (Show, Eq)

data SyntheticPackage = SyntheticPackage
    { synName :: Text
    , synVersion :: Text
    , synDepends :: [Text]
    , synDescription :: Text
    , synFiles :: [SyntheticFile]
    , synPostinst :: Maybe Text
    }
    deriving (Show, Eq)

{- | Three packages: @salmon-smoke-base@ (a file and a @postinst@ that writes
@\/var\/lib\/salmon-smoke-base\/postinst-ran@), @salmon-smoke-app@ (a command,
depending on the base), and @salmon-smoke-extra@ (a file, no dependency).
-}
syntheticPackages :: [SyntheticPackage]
syntheticPackages =
    [ SyntheticPackage
        { synName = "salmon-smoke-base"
        , synVersion = "1.0-1"
        , synDepends = []
        , synDescription = "salmon package-graph smoke test: a dependency"
        , synFiles = [SyntheticFile "usr/share/salmon-smoke-base/README" "0644" "installed by salmon's package-graph smoke test\n"]
        , synPostinst =
            Just $
                Text.unlines
                    [ "#!/bin/sh"
                    , "set -e"
                    , "if [ \"$1\" = configure ]; then"
                    , "  mkdir -p /var/lib/salmon-smoke-base"
                    , "  echo configured > /var/lib/salmon-smoke-base/postinst-ran"
                    , "fi"
                    ]
        }
    , SyntheticPackage
        { synName = "salmon-smoke-app"
        , synVersion = "1.0-1"
        , synDepends = ["salmon-smoke-base"]
        , synDescription = "salmon package-graph smoke test: a command with a dependency"
        , synFiles = [SyntheticFile "usr/bin/salmon-smoke-app" "0755" "#!/bin/sh\ncat /usr/share/salmon-smoke-base/README\n"]
        , synPostinst = Nothing
        }
    , SyntheticPackage
        { synName = "salmon-smoke-extra"
        , synVersion = "1.0-1"
        , synDepends = []
        , synDescription = "salmon package-graph smoke test: no dependency"
        , synFiles = [SyntheticFile "usr/share/salmon-smoke-extra/README" "0644" "extra\n"]
        , synPostinst = Nothing
        }
    ]

-- | Debian's rule: lowercase letters, digits, @+ - .@, two characters at least, starting alphanumeric.
validPackageName :: Text -> Bool
validPackageName t = case Text.unpack t of
    (c : rest@(_ : _)) -> alnum c && all (\x -> alnum x || x `elem` ("+-." :: String)) rest
    _ -> False
  where
    alnum x = isAsciiLower x || isDigit x

debFileName :: SyntheticPackage -> FilePath
debFileName p = Text.unpack (p.synName <> "_" <> p.synVersion <> "_all.deb")

-- | The @DEBIAN\/control@ file.
renderControl :: SyntheticPackage -> Text
renderControl p =
    Text.unlines $
        [ "Package: " <> p.synName
        , "Version: " <> p.synVersion
        , "Architecture: all"
        , "Maintainer: salmon tests <salmon-tests@localhost>"
        , "Section: misc"
        , "Priority: optional"
        ]
            <> ["Depends: " <> Text.intercalate ", " p.synDepends | not (null p.synDepends)]
            <> ["Description: " <> p.synDescription]

shellQuote :: Text -> Text
shellQuote t = "'" <> Text.replace "'" "'\\''" t <> "'"

qp :: FilePath -> Text
qp = shellQuote . Text.pack

{- | A @sh@ script that builds the packages into a flat repository at @repo@
(@.deb@ files, @Packages@, @Release@), readable by everyone (apt fetches as
@_apt@). Needs @dpkg-deb@ and @apt-ftparchive@ (@apt-utils@). Starts over
each time it runs.
-}
renderRepoScript :: FilePath -> [SyntheticPackage] -> Text
renderRepoScript repo pkgs =
    Text.unlines $
        [ "set -eu"
        , "rm -rf " <> qp repo
        , "mkdir -p " <> qp build
        ]
            <> concatMap package pkgs
            <> [ "rm -rf " <> qp build
               , "cd " <> qp repo
               , "apt-ftparchive packages . > Packages"
               , "apt-ftparchive release . > Release"
               , "chmod -R a+rX " <> qp repo
               ]
  where
    build = repo </> "build"
    package p =
        let root = build </> Text.unpack p.synName
            write path mode contents =
                [ "mkdir -p " <> qp (takeDirectory path)
                , "printf '%s' " <> shellQuote contents <> " > " <> qp path
                , "chmod " <> mode <> " " <> qp path
                ]
         in write (root </> "DEBIAN/control") "0644" (renderControl p)
                <> maybe [] (write (root </> "DEBIAN/postinst") "0755") p.synPostinst
                <> concat [write (root </> f.fileRelPath) f.fileMode f.fileContents | f <- p.synFiles]
                <> ["dpkg-deb --root-owner-group --build " <> qp root <> " " <> qp (repo </> debFileName p) <> " > /dev/null"]

{- | A @sh@ script that makes the repository at @repo@ apt's only source and
throws away the lists and caches apt had: the next question apt is asked
finds no candidate for anything until an @apt-get update@.
-}
renderAptSourcesScript :: FilePath -> Text
renderAptSourcesScript repo =
    Text.unlines
        [ "set -eu"
        , "rm -f /etc/apt/sources.list.d/*.list /etc/apt/sources.list.d/*.sources"
        , "printf '%s\\n' " <> shellQuote ("deb [trusted=yes] file:" <> Text.pack repo <> " ./") <> " > /etc/apt/sources.list"
        , "rm -rf /var/lib/apt/lists"
        , "mkdir -p /var/lib/apt/lists/partial"
        , "rm -f /var/cache/apt/*.bin"
        ]
