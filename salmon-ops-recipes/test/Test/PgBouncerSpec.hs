{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- 'PgBouncer.AuthUser' (cleartext) is deprecated; these specs pin what it renders on purpose.
{-# OPTIONS_GHC -Wno-deprecations #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.PgBouncer"'s rendering.

Two of the fields here exist for @specs\/pg-switchover.md@ phase 4, and both
are about the same thing: moving traffic without dropping it. The admin
console is how a pause and a reload are asked for at all, and the routing
file is what keeps the node that moves traffic from fighting the node that
owns the service -- the ini is watched, so a change to it is applied by a
restart, and a restart drops every client the bouncer is holding.
-}
module Test.PgBouncerSpec (tests) where

import Control.Exception (IOException, evaluate, try)
import qualified Data.ByteString as ByteString
import Data.List (intercalate, isInfixOf)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Test.QuickCheck (Gen, counterexample, elements, forAll, listOf1, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension (Extension (..), Op, Track', evalDeps, ignoreTrack, nodeps, op)
import Salmon.Builtin.Nodes.Bwrap (Access (..), BindMount (..), Uts (..))
import qualified Salmon.Builtin.Nodes.Bwrap as Bwrap
import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.Nodes.PgBouncer as PgBouncer
import qualified Salmon.Builtin.Nodes.PgBouncer.AuthQuery as AuthQuery
import qualified Salmon.Builtin.Nodes.Postgres as Postgres
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import System.FilePath ((</>))
import Test.Harness (requireExecutable, withTempDir)
import Test.SystemdSpec (authoredServiceNotes)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.PgBouncer"
        [ testCase "the ini and the auth file wait for pgbouncer's install, under every setup (feature 2ade0f8d: dpkg's conffile prompt, the postgres user)" $ do
            let fileRef path = mkRef "file-contents" path
                files = [fileRef (PgBouncer.configPath cfg), fileRef (PgBouncer.userlistPath cfg)]
                check name g = do
                    let dag = Dag.foldDag Dag.sameRepresentative (evalDeps g)
                    mapM_
                        ( \f -> do
                            assertBool (name <> ": the file node is there") (Map.member f (Dag.dagNodes dag))
                            assertBool (name <> ": the file depends on pgbouncer's install") (installRef "pgbouncer" `elem` Dag.dependenciesOf dag f)
                        )
                        files
            check "setup" (PgBouncer.setup silent (installs "systemctl") (installs "pgbouncer") cfg)
            check "setupHardened" (PgBouncer.setupHardened silent (installs "systemctl") (installs "pgbouncer") cfg)
            check "setupSandboxed" (PgBouncer.setupSandboxed silent (installs "systemctl") (installs "bwrap") (installs "pgbouncer") cfg)
            -- configFiles alone has no install to wait for (SharedDirSpec uses it)
            assertEqual "configFiles: no install" Set.empty (Set.filter (== installRef "pgbouncer") (graphRefs (PgBouncer.configFiles cfg)))
        , testCase "run down disables pgbouncer.service: its service node carries one note, the default down of an authored service (feature 1760ba6f)" $
            assertEqual "" [["run down disables pgbouncer.service (systemctl disable --now), so /etc/systemd/system/multi-user.target.wants/pgbouncer.service does not dangle"]] (authoredServiceNotes (PgBouncer.setup silent ignoreTrack ignoreTrack cfg))
        , -- Systemd.Service grew a hardening field (feature 2c7439ad); noHardening must render
          -- nothing, since a changed unit file restarts the running service.
          testCase "the unit file renders the bytes it rendered before Systemd.Service had hardening (feature 2c7439ad)" $
            assertEqual
                ""
                "[Unit]\nDescription=PgBouncer (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=postgres\nGroup=postgres\nUMask=0022\nExecStart=/usr/sbin/pgbouncer /etc/pgbouncer/pgbouncer.ini\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/etc/pgbouncer\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (PgBouncer.systemdConfig cfg))
        , -- feature d7b20b92: the hardened unit is opt-in, so 'setup' and
          -- 'systemdConfig' keep the bytes pinned above, and the profile's
          -- lines come after WorkingDirectory= in render_hardening's order.
          -- These are the bytes hand-run under systemd (see the module notes).
          testCase "the hardened unit file's bytes (feature d7b20b92)" $
            assertEqual
                ""
                "[Unit]\nDescription=PgBouncer (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=postgres\nGroup=postgres\nUMask=0022\nExecStart=/usr/sbin/pgbouncer /etc/pgbouncer/pgbouncer.ini\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/etc/pgbouncer\nProtectSystem=strict\nProtectHome=yes\nPrivateTmp=yes\nNoNewPrivileges=yes\nCapabilityBoundingSet=\nRestrictAddressFamilies=AF_UNIX AF_INET AF_INET6\nProtectHostname=yes\nPrivateIPC=yes\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (PgBouncer.hardenedSystemdConfig cfg))
        , testCase "the profile: no capabilities, nothing writable outside a private /tmp, the host's network" $ do
            assertEqual "capabilities" (Just []) (Systemd.harden_capability_bounding_set PgBouncer.hardening)
            assertEqual "read-write paths" [] (Systemd.harden_read_write_paths PgBouncer.hardening)
            assertEqual "network namespace" Nothing (Systemd.harden_network_namespace_path PgBouncer.hardening)
            assertBool "private network" (not (Systemd.harden_private_network PgBouncer.hardening))
        , testCase "the hardened setup carries the same service notes as setup" $
            assertEqual
                ""
                (authoredServiceNotes (PgBouncer.setup silent ignoreTrack ignoreTrack cfg))
                (authoredServiceNotes (PgBouncer.setupHardened silent ignoreTrack ignoreTrack cfg))
        , testProperty "systemdConfigWith noHardening is systemdConfig, byte for byte, for any config dir" $
            forAll genConfigDir $ \dir ->
                let c = cfg{PgBouncer.bouncer_config_dir = dir}
                 in Systemd.render_config (PgBouncer.systemdConfigWith Systemd.noHardening c) === Systemd.render_config (PgBouncer.systemdConfig c)
        , testProperty "the unhardened unit is the pinned one with only the config dir substituted (setup renders what it did before d7b20b92)" $
            forAll genConfigDir $ \dir ->
                Systemd.render_config (PgBouncer.systemdConfig cfg{PgBouncer.bouncer_config_dir = dir}) === legacyUnit dir
        , testProperty "the hardened unit is the unhardened one with the profile's lines after WorkingDirectory=, for any config dir" $
            forAll genConfigDir $ \dir ->
                let c = cfg{PgBouncer.bouncer_config_dir = dir}
                    (before, after) = break ("WorkingDirectory=" `Text.isPrefixOf`) (Text.lines (Systemd.render_config (PgBouncer.systemdConfig c)))
                 in Text.lines (Systemd.render_config (PgBouncer.hardenedSystemdConfig c))
                        === before <> take 1 after <> Systemd.render_hardening PgBouncer.hardening <> drop 1 after
        , -- feature 0b614d85: Tier A and Tier B together (phase 4 of
          -- specs/service-sandboxing.md). These are the bytes run under systemd
          -- in Test.PgBouncerSandboxSpec and by hand (see the module notes).
          testCase "the sandboxed unit file's bytes: Tier A without ProtectHostname=, ExecStart= under bwrap (feature 0b614d85)" $
            assertEqual
                ""
                "[Unit]\nDescription=PgBouncer (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=postgres\nGroup=postgres\nUMask=0022\nExecStart=/usr/bin/bwrap --ro-bind / / --dev /dev --proc /proc --bind /tmp /tmp --unshare-pid --unshare-uts --die-with-parent --new-session -- /usr/sbin/pgbouncer /etc/pgbouncer/pgbouncer.ini\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/etc/pgbouncer\nProtectSystem=strict\nProtectHome=yes\nPrivateTmp=yes\nNoNewPrivileges=yes\nCapabilityBoundingSet=\nRestrictAddressFamilies=AF_UNIX AF_INET AF_INET6\nPrivateIPC=yes\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (PgBouncer.sandboxedSystemdConfig cfg))
        , testCase "the sandbox profile: the default bwrap config plus /tmp given back read-write, its own PID and UTS namespaces, the host's network" $ do
            assertEqual "binds" [BindMount "/tmp" "/tmp" ReadWrite] (Bwrap.bwrap_binds PgBouncer.sandbox)
            assertBool "pid" (Bwrap.bwrap_unshare_pid PgBouncer.sandbox)
            assertEqual "uts" (OwnUts Nothing) (Bwrap.bwrap_uts PgBouncer.sandbox)
            assertBool "net" (not (Bwrap.bwrap_unshare_net PgBouncer.sandbox))
            assertEqual
                "everything else is the default"
                Bwrap.defaultBwrapConfig
                PgBouncer.sandbox{Bwrap.bwrap_binds = [], Bwrap.bwrap_unshare_pid = False, Bwrap.bwrap_uts = SharedUts}
        , -- ProtectHostname= covers part of /proc, and the kernel then refuses
          -- bwrap's fresh /proc (found under systemd 257; the module notes).
          testCase "the Tier A under bwrap is the hardening profile without ProtectHostname=, and nothing else differs" $ do
            assertBool "ProtectHostname" (not (Systemd.harden_protect_hostname PgBouncer.sandboxedHardening))
            assertEqual "" PgBouncer.hardening{Systemd.harden_protect_hostname = False} PgBouncer.sandboxedHardening
            assertEqual
                "its lines are the profile's minus one"
                (filter (/= "ProtectHostname=yes") (Systemd.render_hardening PgBouncer.hardening))
                (Systemd.render_hardening PgBouncer.sandboxedHardening)
        , testCase "the sandboxed setup carries the same service notes as setup" $
            assertEqual
                ""
                (authoredServiceNotes (PgBouncer.setup silent ignoreTrack ignoreTrack cfg))
                (authoredServiceNotes (PgBouncer.setupSandboxed silent ignoreTrack ignoreTrack ignoreTrack cfg))
        , testCase "the sandboxed setup's graph is setup's plus bwrap's install, and setup's and setupHardened's have no bwrap" $ do
            let plain = graphRefs (PgBouncer.setup silent (installs "systemctl") (installs "pgbouncer") cfg)
                hardened = graphRefs (PgBouncer.setupHardened silent (installs "systemctl") (installs "pgbouncer") cfg)
                sandboxed = graphRefs (PgBouncer.setupSandboxed silent (installs "systemctl") (installs "bwrap") (installs "pgbouncer") cfg)
            assertBool "setup installs pgbouncer" (Set.member (installRef "pgbouncer") plain)
            assertEqual "setupHardened: same nodes as setup" plain hardened
            assertEqual "setupSandboxed: setup's nodes and bwrap's install" (Set.insert (installRef "bwrap") plain) sandboxed
        , testProperty "the sandboxed unit is the hardened one minus ProtectHostname=, with ExecStart= run by bwrap, for any config dir" $
            forAll genConfigDir $ \dir ->
                let c = cfg{PgBouncer.bouncer_config_dir = dir}
                    hardened = Text.lines (Systemd.render_config (PgBouncer.hardenedSystemdConfig c))
                    swap l
                        | "ExecStart=" `Text.isPrefixOf` l = "ExecStart=/usr/bin/bwrap " <> Text.unwords (Bwrap.bwrapArgs PgBouncer.sandbox) <> " -- " <> Text.drop (Text.length "ExecStart=") l
                        | otherwise = l
                 in Text.lines (Systemd.render_config (PgBouncer.sandboxedSystemdConfig c))
                        === map swap (filter (/= "ProtectHostname=yes") hardened)
        , testProperty "after bwrap's --, the sandboxed ExecStart= is the plain unit's, word for word, for any config dir" $
            forAll genConfigDir $ \dir ->
                let c = cfg{PgBouncer.bouncer_config_dir = dir}
                    start = Systemd.service_execStart . Systemd.config_service
                    sandboxed = start (PgBouncer.sandboxedSystemdConfig c)
                    plain = start (PgBouncer.systemdConfig c)
                    (opts, rest) = break (== "--") (Systemd.start_args sandboxed)
                 in counterexample (show (Systemd.start_path sandboxed, Systemd.start_args sandboxed)) $
                        Systemd.start_path sandboxed === Bwrap.bwrapExecutable
                            .&&. opts === Bwrap.bwrapArgs PgBouncer.sandbox
                            .&&. rest === ("--" : Text.pack (Systemd.start_path plain) : Systemd.start_args plain)
        , testProperty "the sandboxed unit changes nothing for setup and setupHardened: their units are what they were, for any config dir" $
            forAll genConfigDir $ \dir ->
                let c = cfg{PgBouncer.bouncer_config_dir = dir}
                 in Systemd.render_config (PgBouncer.systemdConfigWrapped Systemd.noHardening id c) === legacyUnit dir
                        .&&. Systemd.render_config (PgBouncer.systemdConfigWrapped PgBouncer.hardening id c) === Systemd.render_config (PgBouncer.hardenedSystemdConfig c)
        , testCase "a database line says where its upstream is" $
            assertBool ini ("app = host=10.0.0.1 port=5432 dbname=app" `isInfixOf` ini)
        , testCase "the admin console is opened to the users named, and nobody else" $ do
            assertBool ini ("admin_users = router" `isInfixOf` ini)
            assertBool minimalIni (not ("admin_users" `isInfixOf` minimalIni))
        , -- an include pgbouncer cannot read is a service that will not start
          testCase "the routing file is included when there is one" $ do
            assertBool ini ("%include /etc/pgbouncer/routing.ini" `isInfixOf` ini)
            assertBool minimalIni (not ("%include" `isInfixOf` minimalIni))
        , -- the whole point of the seam: this node restarts on a change to
          -- what it watches, and the routing file must never be that.
          testCase "and it is not one of the files a change to which restarts the service" $
            assertEqual
                ""
                ["/etc/pgbouncer/pgbouncer.ini", "/etc/pgbouncer/userlist.txt"]
                [PgBouncer.configPath cfg, PgBouncer.userlistPath cfg]
        , -- feature 6742b2c8: opt-in; absent, the ini is the pinned legacyIni
          testCase "server_login_retry: absent, no line; set, one line after default_pool_size and nothing else changed" $ do
            assertBool ini (not ("server_login_retry" `isInfixOf` ini))
            assertEqual
                ""
                (Text.replace "default_pool_size = 20\n" "default_pool_size = 20\nserver_login_retry = 2\n" (PgBouncer.renderIni cfg))
                (PgBouncer.renderIni cfg{PgBouncer.bouncer_server_login_retry = Just 2})
        , scramTests
        , passwordFileTests
        , authQueryTests
        ]
  where
    ini = Text.unpack (PgBouncer.renderIni cfg)
    minimalIni = Text.unpack (PgBouncer.renderIni cfg{PgBouncer.bouncer_admin_users = [], PgBouncer.bouncer_routing_file = Nothing})

{- | Feature 8e96116f: an md5 userlist cannot answer a @scram-sha-256@
upstream (Postgres 14+'s default), so 'PgBouncer.ScramAuth' writes a
cleartext one, opt-in. 'PgBouncer.Md5Auth' renders the ini it always did.
Its userlist node and unit watch line do not (feature 68e61aeb): every auth
file is @0600@ @postgres:postgres@ and keyed-watched, pinned below.
The live half is "Test.PgBouncerScramSpec".
-}
scramTests :: TestTree
scramTests =
    testGroup
        "bouncer_auth (feature 8e96116f)"
        [ testCase "Md5Auth renders the ini it always did, byte for byte" $
            assertEqual "" legacyIni (PgBouncer.renderIni cfg)
        , testCase "ScramAuth's ini is Md5Auth's with auth_type = scram-sha-256, and nothing else changed" $
            assertEqual
                ""
                (Text.replace "auth_type = md5\n" "auth_type = scram-sha-256\n" legacyIni)
                (PgBouncer.renderIni scram)
        , testCase "the cleartext userlist quotes each field and doubles a double quote" $ do
            out <- PgBouncer.renderCleartextUserlist [PgBouncer.AuthUser "router" "hunter2", PgBouncer.AuthUser "a\"b" "p \"w\" d"]
            assertEqual "" "\"router\" \"hunter2\"\n\"a\"\"b\" \"p \"\"w\"\" d\"\n" out
        , testCase "a password the format cannot hold is refused, and the refusal names the user, not the password" $ do
            r <- try (PgBouncer.renderCleartextUserlist [PgBouncer.AuthUser "router" "line1\nsecret-tail"])
            case r of
                Right _ -> assertFailure "a newline in a password was written"
                Left (e :: IOException) -> do
                    assertBool (show e) ("router" `isInfixOf` show e)
                    assertBool (show e) (not ("secret-tail" `isInfixOf` show e))
        , -- feature 68e61aeb: Md5Auth's was the plain file node (notes
          -- ["depends on the enclosing directory"]); this is the one changed
          -- representative of an Md5Auth graph, with the watch key below.
          testCase "the userlist node is 0600 postgres:postgres under Md5Auth and ScramAuth alike (feature 68e61aeb)" $ do
            assertEqual "md5" (Just protectedNotes) (notesAt userlistRef (setupGraph cfg))
            assertEqual "scram" (Just protectedNotes) (notesAt userlistRef (setupGraph scram))
        , testCase "the userlist stands on the shared config directory either way" $
            mapM_
                ( \c ->
                    assertBool (show (PgBouncer.bouncer_auth c)) $
                        Set.member (mkRef "shared-directory" ("/etc/pgbouncer" :: FilePath)) (graphRefs (setupGraph c))
                )
                [cfg, scram]
        , testCase "Md5Auth and ScramAuth both key the unit's watch line: the key node is in both graphs (feature 68e61aeb)" $ do
            let keyed = Set.filter (\r -> r == watchKeyRef) . graphRefs . setupGraph
            assertEqual "md5" 1 (Set.size (keyed cfg))
            assertEqual "scram" 1 (Set.size (keyed scram))
        , testCase "Md5Auth's graph has ScramAuth's refs (it gained the watch key, feature 68e61aeb)" $
            assertEqual "" (graphRefs (setupGraph scram)) (graphRefs (setupGraph cfg))
        , testCase "Md5Auth's unit file, written for real (no systemd): the keyed line over the ini and the userlist, no plain digest, no md5 entry (feature 68e61aeb)" $
            withTempDir $ \dir -> do
                let c = cfg{PgBouncer.bouncer_config_dir = dir}
                    unitCfg = (PgBouncer.systemdConfig c){Systemd.config_unit_dir = dir}
                    g = PgBouncer.setupUnit [] unitCfg silent (installs "systemctl") (installs "pgbouncer") c
                    ns = Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g))
                    watched = [PgBouncer.configPath c, PgBouncer.userlistPath c]
                    entry = "\"router\" \"md5e81343b564604b20626ce86f44b0c8f5\"\n"
                -- the two files as the config nodes would leave them (the
                -- userlist's owner needs root, so it is written here)
                ByteString.writeFile (PgBouncer.configPath c) "[databases]\n"
                ByteString.writeFile (PgBouncer.userlistPath c) entry
                let upAt r = maybe (assertFailure ("no node " <> show r <> " in " <> show (Map.keys ns))) (up . extension) (Map.lookup r ns)
                upAt (mkRef "systemd-unit-watch-key" (Systemd.watchKeyFile dir))
                upAt (mkRef "file-contents" (dir </> "pgbouncer.service"))
                written <- Text.decodeUtf8 <$> ByteString.readFile (dir </> "pgbouncer.service")
                key <- Systemd.readWatchKeyAt (Systemd.watchKeyFile dir)
                frames <- Systemd.watchedFrames watched
                assertEqual "the unit, keyed" (Systemd.render_config unitCfg <> Systemd.keyedWatchLine key frames) written
                plain <- Systemd.withWatchedFingerprint watched ""
                assertBool "the plain digest is in the unit" (not (Text.strip plain `Text.isInfixOf` written))
                assertBool "the md5 entry is in the unit" (not ("md5e81343b564604b20626ce86f44b0c8f5" `Text.isInfixOf` written))
        , testCase "no password appears in any help or note of the ScramAuth graph" $ do
            let texts = concat [help e : notes e | a <- Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps (setupGraph scram)))), let e = extension a]
            assertBool (show texts) (not (any ("hunter2" `Text.isInfixOf`) texts))
        ]
  where
    scram = cfg{PgBouncer.bouncer_auth = PgBouncer.ScramAuth}
    setupGraph = PgBouncer.setup silent (installs "systemctl") (installs "pgbouncer")
    userlistRef = mkRef "file-contents" ("/etc/pgbouncer/userlist.txt" :: FilePath)
    notesAt :: Ref -> Op -> Maybe [Text]
    notesAt r g = (\a -> notes (extension a)) <$> Map.lookup r (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))

-- | The userlist node's notes under every 'PgBouncer.BouncerAuth' (feature 68e61aeb).
protectedNotes :: [Text]
protectedNotes = ["depends on the enclosing directory", "replaced whole, created with its owner and mode", "owner postgres", "group postgres", "mode 0o600"]

-- | The unit directory's watch key: in a graph exactly when the watch line is keyed.
watchKeyRef :: Ref
watchKeyRef = mkRef "systemd-unit-watch-key" ("/etc/systemd/system/.salmon-watch.key" :: FilePath)

hasWatchKey :: Op -> Bool
hasWatchKey = Set.member watchKeyRef . graphRefs

{- | Feature 80b35765 (the owner's option b): 'PgBouncer.AuthUser' holds its
password from graph build on, so it is deprecated and kept rendering as it
did; 'PgBouncer.AuthUserPasswordFile' names a file read at @up@\/@check@
time. The live half is the last step of "Test.PgBouncerScramSpec".
-}
passwordFileTests :: TestTree
passwordFileTests =
    testGroup
        "AuthUserPasswordFile (feature 80b35765)"
        [ testCase "AuthUser's md5 userlist is the one it always was, byte for byte" $
            requireExecutable "openssl" $ do
                out <- PgBouncer.renderUserlist [PgBouncer.AuthUser "router" "hunter2"]
                assertEqual "" "\"router\" \"md5e81343b564604b20626ce86f44b0c8f5\"\n" out
        , testCase "a password file renders the md5 and the cleartext userlists that the same password inline does" $
            requireExecutable "openssl" $
                withTempDir $ \dir -> do
                    let path = dir </> "router.pw"
                    ByteString.writeFile path "p \"w\" d"
                    let inline = [PgBouncer.AuthUser "router" "p \"w\" d", PgBouncer.AuthUser "other" "hunter2"]
                        fromFile = [PgBouncer.AuthUserPasswordFile "router" path, PgBouncer.AuthUser "other" "hunter2"]
                    md5Inline <- PgBouncer.renderUserlist inline
                    md5File <- PgBouncer.renderUserlist fromFile
                    assertEqual "md5" md5Inline md5File
                    clearInline <- PgBouncer.renderCleartextUserlist inline
                    clearFile <- PgBouncer.renderCleartextUserlist fromFile
                    assertEqual "cleartext" clearInline clearFile
        , testCase "the file is read when the userlist is rendered, not before: a rotated file renders the new password" $
            withTempDir $ \dir -> do
                let path = dir </> "router.pw"
                    render = PgBouncer.renderCleartextUserlist [PgBouncer.AuthUserPasswordFile "router" path]
                ByteString.writeFile path "first"
                a <- render
                ByteString.writeFile path "second"
                b <- render
                assertEqual "" ("\"router\" \"first\"\n", "\"router\" \"second\"\n") (a, b)
        , testCase "building and folding the graph reads no password file: every help, note and ref, for a file that does not exist" $
            mapM_
                ( \c -> do
                    texts <- evaluate (graphTexts (setupGraph c))
                    assertBool (show (PgBouncer.bouncer_auth c)) (sum (map Text.length texts) > 0)
                )
                [fileMd5, fileScram]
        , testCase "no help, note or ref changes with the file's content, and none holds it" $
            withTempDir $ \dir -> do
                let path = dir </> "router.pw"
                    withPath c = c{PgBouncer.bouncer_users = [PgBouncer.AuthUserPasswordFile "router" path]}
                mapM_
                    ( \c -> do
                        before <- evaluate (graphTexts (setupGraph (withPath c)))
                        ByteString.writeFile path "s3cret-marker"
                        after <- evaluate (graphTexts (setupGraph (withPath c)))
                        assertEqual "" before after
                        assertBool (show after) (not (any ("s3cret-marker" `Text.isInfixOf`) after))
                    )
                    [fileMd5, fileScram]
        , testCase "Md5Auth with a password file renders the graph an inline AuthUser does: 0600 postgres:postgres, keyed watch line (feature 68e61aeb)" $ do
            assertEqual "userlist notes" (Just protectedNotes) (notesAt userlistRef (setupGraph fileMd5))
            assertBool "keyed" (hasWatchKey (setupGraph fileMd5))
            assertEqual "every ref, help and note" (graphTexts (setupGraph cfg)) (graphTexts (setupGraph fileMd5))
        , testCase "Md5Auth: the userlist is byte-for-byte the inline AuthUser's with the same password" $
            requireExecutable "openssl" $
                withTempDir $ \dir -> do
                    let path = dir </> "router.pw"
                    ByteString.writeFile path "hunter2"
                    out <- PgBouncer.renderUserlist [PgBouncer.AuthUserPasswordFile "router" path]
                    assertEqual "" "\"router\" \"md5e81343b564604b20626ce86f44b0c8f5\"\n" out
        , testCase "ScramAuth with a password file writes its userlist 0600 postgres:postgres and keys the watch line" $ do
            assertEqual "userlist notes" (Just protectedNotes) (notesAt userlistRef (setupGraph fileScram))
            assertBool "keyed" (hasWatchKey (setupGraph fileScram))
            assertEqual
                "the graph is the inline ScramAuth graph"
                (graphTexts (setupGraph cfg{PgBouncer.bouncer_auth = PgBouncer.ScramAuth}))
                (graphTexts (setupGraph fileScram))
        , testCase "every auth and password source protects the userlist and keys the watch line (feature 68e61aeb)" $ do
            let mixed = cfg{PgBouncer.bouncer_users = [PgBouncer.AuthUser "a" "b", PgBouncer.AuthUserPasswordFile "c" "/d"]}
                protected c = do
                    assertEqual (show (PgBouncer.bouncer_auth c)) (Just protectedNotes) (notesAt userlistRef (setupGraph c))
                    assertBool (show (PgBouncer.bouncer_auth c)) (hasWatchKey (setupGraph c))
            mapM_ protected [cfg, mixed, cfg{PgBouncer.bouncer_auth = PgBouncer.ScramAuth}, mixed{PgBouncer.bouncer_auth = PgBouncer.ScramAuth}]
        , testCase "a password file the format cannot hold is refused: the refusal names the user and the path, not the content" $
            withTempDir $ \dir -> do
                let path = dir </> "router.pw"
                ByteString.writeFile path "line1\nsecret-tail"
                expectRefusal path "secret-tail" (PgBouncer.renderCleartextUserlist [PgBouncer.AuthUserPasswordFile "router" path])
        , testCase "a trailing newline is part of the password (read verbatim), so the cleartext userlist refuses it" $
            withTempDir $ \dir -> do
                let path = dir </> "router.pw"
                ByteString.writeFile path "secret-body\n"
                expectRefusal path "secret-body" (PgBouncer.renderCleartextUserlist [PgBouncer.AuthUserPasswordFile "router" path])
        , testCase "a file that is not UTF-8 is refused without its bytes, under either auth" $
            withTempDir $ \dir -> do
                let path = dir </> "router.pw"
                ByteString.writeFile path "secret-head\xff\xfe"
                expectRefusal path "secret-head" (PgBouncer.renderCleartextUserlist [PgBouncer.AuthUserPasswordFile "router" path])
                expectRefusal path "secret-head" (PgBouncer.renderUserlist [PgBouncer.AuthUserPasswordFile "router" path])
        , testCase "a missing file fails at render time, naming the path" $ do
            r <- try (PgBouncer.renderCleartextUserlist [PgBouncer.AuthUserPasswordFile "router" missing])
            case r of
                Right _ -> assertFailure "a missing password file rendered"
                Left (e :: IOException) -> assertBool (show e) (missing `isInfixOf` show e)
        ]
  where
    missing = "/nonexistent/salmon-test/router.pw"
    fileMd5 = cfg{PgBouncer.bouncer_users = [PgBouncer.AuthUserPasswordFile "router" missing]}
    fileScram = fileMd5{PgBouncer.bouncer_auth = PgBouncer.ScramAuth}
    setupGraph = PgBouncer.setup silent (installs "systemctl") (installs "pgbouncer")
    userlistRef = mkRef "file-contents" ("/etc/pgbouncer/userlist.txt" :: FilePath)
    notesAt :: Ref -> Op -> Maybe [Text]
    notesAt r g = (\a -> notes (extension a)) <$> Map.lookup r (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))
    -- every node's ref, help and notes, fully forced by 'show'
    graphTexts :: Op -> [Text]
    graphTexts g =
        let ns = Map.toList (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))
            ts = concat [Text.pack (show r) : help (extension a) : notes (extension a) | (r, a) <- ns]
         in length (show ts) `seq` ts
    expectRefusal :: FilePath -> String -> IO Text -> IO ()
    expectRefusal path secret act = do
        r <- try act
        case r of
            Right _ -> assertFailure "an unwritable password file was rendered"
            Left (e :: IOException) -> do
                assertBool (show e) ("router" `isInfixOf` show e)
                assertBool (show e) (path `isInfixOf` show e)
                assertBool (show e) (not (secret `isInfixOf` show e))

{- | Feature f39c7280: 'PgBouncer.AuthQueryAuth', pgbouncer's @auth_query@
with a lookup role whose password is in a pre-provisioned file. Opt-in: the
pins above say 'PgBouncer.Md5Auth' and 'PgBouncer.ScramAuth' render as they
did. The live half is the second case of "Test.PgBouncerScramSpec".
-}
authQueryTests :: TestTree
authQueryTests =
    testGroup
        "AuthQueryAuth (feature f39c7280)"
        [ testCase "the ini is ScramAuth's with auth_user and auth_query after auth_file, and nothing else changed" $
            assertEqual
                ""
                ( Text.replace
                    "auth_file = /etc/pgbouncer/userlist.txt\n"
                    "auth_file = /etc/pgbouncer/userlist.txt\nauth_user = pgbouncer_lookup\nauth_query = SELECT usename, passwd FROM pgbouncer.salmon_user_lookup($1)\n"
                    (Text.replace "auth_type = md5\n" "auth_type = scram-sha-256\n" legacyIni)
                )
                (PgBouncer.renderIni (aqCfg aq))
        , testCase "auth_dbname is rendered only when set, after auth_query" $ do
            let ini = PgBouncer.renderIni (aqCfg aq{PgBouncer.auth_query_dbname = Just "app"})
            assertBool (Text.unpack ini) ("auth_query = SELECT usename, passwd FROM pgbouncer.salmon_user_lookup($1)\nauth_dbname = app\n" `Text.isInfixOf` ini)
            assertBool "no auth_dbname by default" (not ("auth_dbname" `Text.isInfixOf` PgBouncer.renderIni (aqCfg aq)))
        , testCase "the auth file holds the lookup role, its password read from the file at render time, after any bouncer_users" $
            withTempDir $ \dir -> do
                let path = dir </> "lookup.pw"
                    a = PgBouncer.authQuery "pgbouncer_lookup" path
                    c = (aqCfg a){PgBouncer.bouncer_users = [PgBouncer.AuthUser "admin" "adminpw"]}
                ByteString.writeFile path "first \"pw\""
                one <- PgBouncer.renderAuthQueryUserlist c a c.bouncer_users
                assertEqual "" "\"admin\" \"adminpw\"\n\"pgbouncer_lookup\" \"first \"\"pw\"\"\"\n" one
                ByteString.writeFile path "second"
                none <- PgBouncer.renderAuthQueryUserlist (aqCfg a) a []
                assertEqual "rotated, and no other user" "\"pgbouncer_lookup\" \"second\"\n" none
        , testCase "the graph is ScramAuth's: the same refs, the userlist 0600 postgres:postgres, the watch line keyed" $ do
            assertEqual "refs" (graphRefs (setupGraph scram)) (graphRefs (setupGraph (aqCfg aq)))
            assertBool "keyed" (hasWatchKey (setupGraph (aqCfg aq)))
            assertEqual "userlist notes" (Just protectedNotes) (notesAt userlistRef (setupGraph (aqCfg aq)))
        , testCase "building the graph reads no password file, and no help, note or ref changes with its content" $
            withTempDir $ \dir -> do
                let path = dir </> "lookup.pw"
                    g = setupGraph (aqCfg (PgBouncer.authQuery "pgbouncer_lookup" path))
                before <- evaluate (graphTexts g)
                ByteString.writeFile path "s3cret-marker"
                after <- evaluate (graphTexts (setupGraph (aqCfg (PgBouncer.authQuery "pgbouncer_lookup" path))))
                assertEqual "" before after
                assertBool (show after) (not (any ("s3cret-marker" `Text.isInfixOf`) after))
        , testCase "a bad config is refused before any file is read, naming what is wrong" $ do
            let refused c a expected = do
                    r <- try (PgBouncer.renderAuthQueryUserlist c a c.bouncer_users)
                    case r of
                        Right _ -> assertFailure ("rendered: " <> expected)
                        Left (e :: IOException) -> do
                            assertBool (show e) (expected `isInfixOf` show e)
                            assertBool ("no file was read: " <> show e) (not ("does not exist" `isInfixOf` show e))
            refused (aqCfg aq{PgBouncer.auth_query_schema = "Bad schema"}) aq{PgBouncer.auth_query_schema = "Bad schema"} "schema Bad schema"
            refused (aqCfg aq){PgBouncer.bouncer_users = [PgBouncer.AuthUserPasswordFile "pgbouncer_lookup" missing]} aq "also in bouncer_users"
            refused (aqCfg aq{PgBouncer.auth_query_dbname = Just "nope"}) aq{PgBouncer.auth_query_dbname = Just "nope"} "auth_dbname nope"
        , testCase "plainIdentifier" $ do
            assertBool "lower" (all PgBouncer.plainIdentifier ["pgbouncer", "_x1", "salmon_user_lookup"])
            assertBool "refused" (not (any PgBouncer.plainIdentifier ["", "1x", "Upper", "a b", "a;b", "a\"b", "a.b", Text.replicate 64 "a"]))
        , testCase "the lookup function: SECURITY DEFINER, pinned search_path, marker, PUBLIC revoked, EXECUTE to the lookup role, SCRAM non-superusers only" $ do
            let sql = AuthQuery.lookupFunctionSql aq
            mapM_
                (\t -> assertBool (Text.unpack t) (t `Text.isInfixOf` sql))
                [ "SECURITY DEFINER SET search_path = pg_catalog, pg_temp"
                , "REVOKE ALL ON FUNCTION \"pgbouncer\".\"salmon_user_lookup\"(text) FROM PUBLIC;"
                , "GRANT EXECUTE ON FUNCTION \"pgbouncer\".\"salmon_user_lookup\"(text) TO \"pgbouncer_lookup\";"
                , "COMMENT ON FUNCTION \"pgbouncer\".\"salmon_user_lookup\"(text) IS 'salmon-pgbouncer-auth-query: pgbouncer lookups by pgbouncer_lookup';"
                , "refusing to use schema pgbouncer"
                , "refusing to replace function pgbouncer.salmon_user_lookup"
                , AuthQuery.lookupBody
                ]
            mapM_ (\t -> assertBool (Text.unpack t) (t `Text.isInfixOf` AuthQuery.lookupBody)) ["NOT a.rolsuper", "a.rolcanlogin", "LIKE 'SCRAM-SHA-256$%'", "rolvaliduntil"]
            assertBool "the drop refuses an unmarked function" ("refusing to drop function" `Text.isInfixOf` AuthQuery.dropLookupFunctionSql aq)
        , testCase "the lookup function's check" $ do
            let ok = "salmon-pgbouncer-auth-query: pgbouncer lookups by pgbouncer_lookup|true|true|true|false|true\n"
                verdict = AuthQuery.interpretLookupFunction "app" aq
            assertEqual "ok" Success (verdict ok)
            assertEqual "absent" (Failure "function pgbouncer.salmon_user_lookup does not exist in app") (verdict "")
            assertEqual "unmarked" (Failure "function pgbouncer.salmon_user_lookup exists in app but salmon did not make it") (verdict "hand-made|true|true|true|false|true")
            assertEqual "another role" (Failure "function pgbouncer.salmon_user_lookup in app is for another lookup role") (verdict "salmon-pgbouncer-auth-query: pgbouncer lookups by someone|true|true|true|false|true")
            assertEqual "PUBLIC" (Failure "function pgbouncer.salmon_user_lookup in app is executable by PUBLIC") (verdict "salmon-pgbouncer-auth-query: pgbouncer lookups by pgbouncer_lookup|true|true|true|true|true")
            assertEqual "body" (Failure "function pgbouncer.salmon_user_lookup in app has another body") (verdict "salmon-pgbouncer-auth-query: pgbouncer lookups by pgbouncer_lookup|false|true|true|false|true")
            assertEqual "garbled" Unknown (verdict "x|y")
        , testCase "the lookup function node: its ref, help and notes, after the database and the role; nothing from the password file" $ do
            let n = AuthQuery.lookupFunction silent ignoreTrack 5432 (installs "db") (installs "role") "app" aq
                ns = Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps n))
                fnRef = mkRef "pgbouncer-auth-query-function" ((5432 :: Int, "app" :: Text, "pgbouncer" :: Text, "salmon_user_lookup" :: Text), Postgres.postgresAdminRunAs)
            case Map.lookup fnRef ns of
                Nothing -> assertFailure (show (Map.keys ns))
                Just a -> do
                    assertEqual "help" "pgbouncer auth_query function pgbouncer.salmon_user_lookup in app" (help (extension a))
                    assertEqual "notes" ["port 5432", "executable by pgbouncer_lookup alone", "gives SCRAM verifiers of non-superuser login roles only"] (notes (extension a))
            assertBool "the database and the role are predecessors" (Set.fromList [installRef "db", installRef "role"] `Set.isSubsetOf` Map.keysSet ns)
        ]
  where
    missing = "/nonexistent/salmon-test/lookup.pw"
    aq = PgBouncer.authQuery "pgbouncer_lookup" missing
    aqCfg a = cfg{PgBouncer.bouncer_users = [], PgBouncer.bouncer_auth = PgBouncer.AuthQueryAuth a}
    scram = cfg{PgBouncer.bouncer_auth = PgBouncer.ScramAuth}
    setupGraph = PgBouncer.setup silent (installs "systemctl") (installs "pgbouncer")
    userlistRef = mkRef "file-contents" ("/etc/pgbouncer/userlist.txt" :: FilePath)
    notesAt :: Ref -> Op -> Maybe [Text]
    notesAt r g = (\a -> notes (extension a)) <$> Map.lookup r (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))
    graphTexts :: Op -> [Text]
    graphTexts g =
        let ns = Map.toList (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))
            ts = concat [Text.pack (show r) : help (extension a) : notes (extension a) | (r, a) <- ns]
         in length (show ts) `seq` ts

-- | 'PgBouncer.renderIni' of 'cfg' before feature 8e96116f.
legacyIni :: Text
legacyIni =
    Text.unlines
        [ "[databases]"
        , "app = host=10.0.0.1 port=5432 dbname=app"
        , ""
        , "[pgbouncer]"
        , "listen_addr = 0.0.0.0"
        , "listen_port = 6432"
        , "auth_type = md5"
        , "auth_file = /etc/pgbouncer/userlist.txt"
        , "pool_mode = transaction"
        , "max_client_conn = 100"
        , "default_pool_size = 20"
        , "admin_users = router"
        , ""
        , "%include /etc/pgbouncer/routing.ini"
        ]

-- | A binary's install as a node with a ref of its own, so a graph shows which ones it carries.
installs :: Text -> Track' a
installs name = Track (\_ -> op "install" nodeps (\a -> a{ref = installRef name}))

installRef :: Text -> Ref
installRef = mkRef "install"

-- | Every 'Ref' of a graph, once each.
graphRefs :: Op -> Set.Set Ref
graphRefs g = Map.keysSet (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (evalDeps g)))

-- | Absolute directories of plain path segments, which 'Systemd.quoteArg' leaves unquoted.
genConfigDir :: Gen FilePath
genConfigDir = ('/' :) . intercalate "/" <$> listOf1 (listOf1 (elements "abcxyz019_-."))

-- | The unit 'PgBouncer.systemdConfig' rendered before feature d7b20b92, for a config dir.
legacyUnit :: FilePath -> Text
legacyUnit dir =
    Text.concat
        [ "[Unit]\nDescription=PgBouncer (from Salmon)\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=postgres\nGroup=postgres\nUMask=0022\nExecStart=/usr/sbin/pgbouncer "
        , Text.pack dir
        , "/pgbouncer.ini\nRestart=on-failure\nKillMode=process\nWorkingDirectory="
        , Text.pack dir
        , "\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
        ]

cfg :: PgBouncer.BouncerConfig
cfg =
    PgBouncer.BouncerConfig
        { PgBouncer.bouncer_config_dir = "/etc/pgbouncer"
        , PgBouncer.bouncer_listen_addr = "0.0.0.0"
        , PgBouncer.bouncer_listen_port = 6432
        , PgBouncer.bouncer_databases = [PgBouncer.BouncerDatabase "app" (PgBouncer.UpstreamDb "10.0.0.1" 5432 "app")]
        , PgBouncer.bouncer_users = [PgBouncer.AuthUser "router" "hunter2"]
        , PgBouncer.bouncer_pool_mode = PgBouncer.TransactionPooling
        , PgBouncer.bouncer_max_client_conn = 100
        , PgBouncer.bouncer_default_pool_size = 20
        , PgBouncer.bouncer_server_login_retry = Nothing
        , PgBouncer.bouncer_admin_users = ["router"]
        , PgBouncer.bouncer_routing_file = Just "/etc/pgbouncer/routing.ini"
        , PgBouncer.bouncer_auth = PgBouncer.Md5Auth
        , PgBouncer.bouncer_stats_users = []
        , PgBouncer.bouncer_ignore_startup_parameters = []
        }
