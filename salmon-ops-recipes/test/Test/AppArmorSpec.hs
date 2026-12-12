{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "Salmon.Builtin.Nodes.AppArmor": the rendered local file,
the @apparmor_parser@ argv, the node's ref, help and notes, and the file
logic of @check@\/@up@\/@down@ in a temporary directory standing in for
@\/etc\/apparmor.d@, with a fake reload. Nothing here runs
@apparmor_parser@ or touches the host's AppArmor.
-}
module Test.AppArmorSpec (tests) where

import Control.Exception (ErrorCall (..), SomeException, throwIO, try)
import qualified Data.ByteString as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.ListLike (CmdSpec (..), cmdspec)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import qualified Salmon.Builtin.Nodes.AppArmor as AA
import Salmon.Builtin.Nodes.Binary (Command (..))
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.AppArmor: local overrides (Layer 0)"
        [ testCase "renders the marker, the header and one line per rule" $
            assertEqual
                ""
                ( Text.unlines
                    [ "# salmon apparmor local override for wg"
                    , "# Written by salmon: edits are overwritten, and salmon's down removes this file."
                    , "/var/lib/salmon-tunnel/edge/wireguard/private.key r,"
                    , "deny \"/home/some one/**\" w,"
                    , "capability net_admin,"
                    ]
                )
                (AA.renderLocalOverride wgOverride)
        , testCase "reload argv is apparmor_parser -r PROFILE" $
            case cmdspec (prepare AA.parsercommand (AA.ReloadProfile "/etc/apparmor.d/wg")) of
                RawCommand bin args -> do
                    assertEqual "binary" "apparmor_parser" bin
                    assertEqual "args" ["-r", "/etc/apparmor.d/wg"] args
                other -> assertFailure ("not a raw command: " <> show other)
        , testCase "paths follow the layout" $ do
            assertEqual "profile" "/etc/apparmor.d/wg" (AA.profilePath AA.defaultLayout "wg")
            assertEqual "local" "/etc/apparmor.d/local/wg" (AA.localPath AA.defaultLayout "wg")
        , testCase "node: shorthand, ref, help and notes" $ do
            let ext = theNode (AA.localOverride silent ignoreTrack AA.defaultLayout wgOverride)
            assertEqual "ref" (mkRef "apparmor-local-override" ("/etc/apparmor.d/local/wg" :: FilePath)) ext.ref
            assertEqual "help" "AppArmor local override for profile wg: 1 allow, 1 deny, 1 raw" ext.help
            assertBool "notes list the rules" ("rule: deny \"/home/some one/**\" w," `elem` ext.notes)
            assertBool "notes carry a content hash" (any ("content-hash: " `Text.isPrefixOf`) ext.notes)
        , testCase "a rule change changes the notes (a representative change)" $ do
            let notesOf o = (theNode (AA.localOverride silent ignoreTrack AA.defaultLayout o)).notes
            assertBool "" (notesOf wgOverride /= notesOf wgOverride{AA.overrideRules = [AA.Allow "/srv/x" "r"]})
        , testCase "problems: bad name, relative path, bad access, raw without comma, newline" $ do
            assertEqual "valid" [] (AA.overrideProblems wgOverride)
            let bad =
                    AA.LocalOverride
                        "../wg"
                        [AA.Allow "etc/x" "r", AA.Deny "/x" "rz", AA.RawRule "network inet", AA.Allow "/a\n/b" "r"]
                        AA.AbsentFails
            assertEqual "count" 5 (length (AA.overrideProblems bad))
        , testCase "includeOf: optional, mandatory, old style, comments ignored" $ do
            assertEqual "optional" (Just AA.OptionalInclude) (AA.includeOf "wg" "profile wg /usr/bin/wg {\n  include if exists <local/wg>\n}\n")
            assertEqual "mandatory" (Just AA.MandatoryInclude) (AA.includeOf "wg" "  include <local/wg>\n")
            assertEqual "old style" (Just AA.MandatoryInclude) (AA.includeOf "wg" "  #include <local/wg>\n")
            assertEqual "comment" Nothing (AA.includeOf "wg" "  # include <local/wg>\n")
            assertEqual "other profile" Nothing (AA.includeOf "wg" "  include if exists <local/wg-quick>\n")
        , testCase "absent profile: fails by default, skips when asked" $ withLayout $ \layout -> do
            checkAt layout wgOverride >>= assertFailureResult
            r <- try (AA.applyLocalOverride (assertFailure "no reload") layout wgOverride)
            assertThrew r
            checkAt layout skipping >>= assertEqual "" Success
            AA.applyLocalOverride (assertFailure "no reload") layout skipping
            exists <- doesFileExist (AA.localPath layout "wg")
            assertBool "nothing written" (not exists)
        , testCase "a profile without the include is refused" $ withLayout $ \layout -> do
            writeProfile layout "profile wg /usr/bin/wg {\n}\n"
            checkAt layout wgOverride >>= assertFailureResult
            r <- try (AA.applyLocalOverride (assertFailure "no reload") layout wgOverride)
            assertThrew r
        , testCase "up writes then reloads once; check then answers Success; down removes and reloads" $ withLayout $ \layout -> do
            writeProfile layout optionalProfile
            checkAt layout wgOverride >>= assertFailureResult
            (reload, count) <- countingReload
            AA.applyLocalOverride reload layout wgOverride
            count >>= assertEqual "one reload" 1
            checkAt layout wgOverride >>= assertEqual "" Success
            Text.readFile (AA.localPath layout "wg") >>= assertEqual "" (AA.renderLocalOverride wgOverride)
            AA.removeLocalOverride reload layout wgOverride
            count >>= assertEqual "reloaded on down" 2
            doesFileExist (AA.localPath layout "wg") >>= assertEqual "removed" False
            AA.removeLocalOverride (assertFailure "nothing to reload") layout wgOverride
        , testCase "a mandatory include: down empties the file instead" $ withLayout $ \layout -> do
            writeProfile layout "profile wg {\n  #include <local/wg>\n}\n"
            AA.applyLocalOverride (pure ()) layout wgOverride
            AA.removeLocalOverride (pure ()) layout wgOverride
            ByteString.readFile (AA.localPath layout "wg") >>= assertEqual "empty" ""
        , testCase "a failed reload puts the previous file back" $ withLayout $ \layout -> do
            writeProfile layout optionalProfile
            let stub = "# Site-specific additions and overrides for 'wg'.\n"
            writeLocal layout stub
            r <- try (AA.applyLocalOverride (throwIO (ErrorCall "parser said no")) layout wgOverride)
            assertThrew r
            Text.readFile (AA.localPath layout "wg") >>= assertEqual "restored" stub
            checkAt layout wgOverride >>= assertFailureResult
        , testCase "a failed reload on a fresh file removes it" $ withLayout $ \layout -> do
            writeProfile layout optionalProfile
            r <- try (AA.applyLocalOverride (throwIO (ErrorCall "parser said no")) layout wgOverride)
            assertThrew r
            doesFileExist (AA.localPath layout "wg") >>= assertEqual "removed" False
        , testCase "a comment-only stub is taken over" $ withLayout $ \layout -> do
            writeProfile layout optionalProfile
            writeLocal layout "# Site-specific additions and overrides for 'wg'.\n\n"
            AA.applyLocalOverride (pure ()) layout wgOverride
            checkAt layout wgOverride >>= assertEqual "" Success
        , testCase "a local file with someone else's rules is refused by up and left by down" $ withLayout $ \layout -> do
            writeProfile layout optionalProfile
            let theirs = "# ours, not salmon's\n/srv/theirs r,\n"
            writeLocal layout theirs
            checkAt layout wgOverride >>= assertFailureResult
            r <- try (AA.applyLocalOverride (assertFailure "no reload") layout wgOverride)
            case r of
                Left (_ :: AA.NotSalmons) -> pure ()
                Right () -> assertFailure "up overwrote a foreign local file"
            AA.removeLocalOverride (assertFailure "no reload") layout wgOverride
            Text.readFile (AA.localPath layout "wg") >>= assertEqual "untouched" theirs
        , testCase "an edited salmon file is noticed and rewritten" $ withLayout $ \layout -> do
            writeProfile layout optionalProfile
            AA.applyLocalOverride (pure ()) layout wgOverride
            Text.appendFile (AA.localPath layout "wg") "/extra r,\n"
            checkAt layout wgOverride >>= assertFailureResult
            AA.applyLocalOverride (pure ()) layout wgOverride
            checkAt layout wgOverride >>= assertEqual "" Success
        , testCase "a failed reload on down puts salmon's file back" $ withLayout $ \layout -> do
            writeProfile layout optionalProfile
            AA.applyLocalOverride (pure ()) layout wgOverride
            r <- try (AA.removeLocalOverride (throwIO (ErrorCall "parser said no")) layout wgOverride)
            assertThrew r
            checkAt layout wgOverride >>= assertEqual "" Success
        ]

wgOverride :: AA.LocalOverride
wgOverride =
    AA.LocalOverride
        { AA.overrideProfile = "wg"
        , AA.overrideRules =
            [ AA.Allow "/var/lib/salmon-tunnel/edge/wireguard/private.key" "r"
            , AA.Deny "/home/some one/**" "w"
            , AA.RawRule "capability net_admin,"
            ]
        , AA.overrideIfProfileAbsent = AA.AbsentFails
        }

skipping :: AA.LocalOverride
skipping = wgOverride{AA.overrideIfProfileAbsent = AA.AbsentSkips}

optionalProfile :: Text
optionalProfile = "abi <abi/4.0>,\ninclude <tunables/global>\nprofile wg /usr/bin/wg {\n  /etc/wireguard/** r,\n  include if exists <local/wg>\n}\n"

theNode :: Op -> Extension
theNode o = case [a.extension | a <- Map.elems (Dag.dagNodes dag), a.shorthand == "apparmor-local-override"] of
    [e] -> e
    es -> error ("expected one apparmor node, got " <> show (length es))
  where
    dag = Dag.foldDag Dag.sameRepresentative (evalDeps o)

checkAt :: AA.Layout -> AA.LocalOverride -> IO CheckResult
checkAt = AA.checkLocalOverride

withLayout :: (AA.Layout -> IO ()) -> Assertion
withLayout k = withSystemTempDirectory "salmon-apparmor" $ \dir -> do
    let root = dir </> "apparmor.d"
    createDirectoryIfMissing True root
    k (AA.Layout root)

writeProfile :: AA.Layout -> Text -> IO ()
writeProfile layout = Text.writeFile (AA.profilePath layout "wg")

writeLocal :: AA.Layout -> Text -> IO ()
writeLocal layout t = do
    createDirectoryIfMissing True (AA.apparmorDir layout </> "local")
    Text.writeFile (AA.localPath layout "wg") t

countingReload :: IO (IO (), IO Int)
countingReload = do
    ref <- newIORef (0 :: Int)
    pure (modifyIORef' ref (+ 1), readIORef ref)

assertFailureResult :: CheckResult -> Assertion
assertFailureResult r = case r of
    Failure _ -> pure ()
    other -> assertFailure ("expected Failure, got " <> show other)

assertThrew :: Either SomeException () -> Assertion
assertThrew r = case r of
    Left _ -> pure ()
    Right () -> assertFailure "expected an exception"
