{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for @salmon-pg-backup --over@: how the dump, which only its owner
can read on the other machine, is fetched.
-}
module Test.PgBackupSpec (tests) where

import qualified Data.Aeson as Aeson
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

-- foldDag needs these selectors in scope (GHC solves HasField only then).
import Salmon.Builtin.Extension (Extension, dynamics, evalDeps, help, notes, ref)
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Track (run)

import PgBackup
import qualified SreBox.PostgresBackup as Backup

tests :: TestTree
tests =
    testGroup
        "salmon-pg-backup"
        [ testCase "a root login fetches the dump as before" $
            assertEqual "" ["copies /data/backups/postgresql/app_7.sql.gz from root@db1 over rsync"] (fetches "root")
        , testCase "another login reads it under sudo: it belongs to root, for root alone" $
            assertEqual "" ["copies /data/backups/postgresql/app_7.sql.gz from admin@db1 over rsync, read as root"] (fetches "admin")
        , testCase "a directive survives JSON" $
            assertEqual "" (Just (spec "admin")) (Aeson.decode (Aeson.encode (spec "admin")))
        ]

fetches :: Text -> [Text]
fetches user =
    [ text
    | act <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (run program (spec user)))))
    , let text = (act.extension :: Extension).help
    , "app_7" `Text.isInfixOf` text
    , "over rsync" `Text.isInfixOf` text
    ]

spec :: Text -> Spec
spec user =
    Spec
        { role = Controller
        , action = DumpNow
        , backup = (Backup.defaultBackupConfig "app" Nothing){Backup.pgb_fixedTimestamp = Just "7"}
        , stamp = Just "7"
        , remote = Just RemoteSpec{rs_user = user, rs_host = "db1", rs_selfDir = "/tmp", rs_identity = Nothing, rs_knownHosts = Nothing}
        , fetchInto = Just "/srv/dumps"
        , selfPath = Just (Self.SelfPath "/opt/salmon-pg-backup")
        }
