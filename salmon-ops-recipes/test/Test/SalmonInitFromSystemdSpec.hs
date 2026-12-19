{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "Salmon.Builtin.Nodes.SalmonInit.FromSystemd": a 'Systemd.Config' as a
'SalmonInit.Service'. Layer 0 only: the conversion is pure. What each field
maps to is pinned on a realistic declaration; every refusal is pinned on its
own; QuickCheck says that a declaration without a refused field always
converts into a spawn request PID 1 accepts, with the argv systemd would
pass, and that a substituted argument is always refused.
-}
module Test.SalmonInitFromSystemdSpec (tests) where

import Data.List.NonEmpty (toList)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Posix.Signals (sigTERM)
import Test.QuickCheck (Gen, Property, chooseInt, counterexample, elements, forAll, forAllShow, listOf, listOf1, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import Salmon.Builtin.Nodes.SalmonInit (Service (..), defaultService, serviceNotes, serviceRef)
import Salmon.Builtin.Nodes.SalmonInit.FromSystemd
import Salmon.Builtin.Nodes.SalmonInit.Protocol (Op (..), Request (..), Spawn (..), checkRequest)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Builtin.Nodes.User (Group (..), User (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Supervision (seconds)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.SalmonInit.FromSystemd"
        [ testGroup
            "Layer 0"
            [ testCase "a system unit: every field mapped, every difference reported" mapped
            , testCase "the node built from it is the one a hand-written spawn gives" sameNode
            , testCase "slot names from unit names" slots
            , testCase "each refusal, on its own" eachRefusal
            , testCase "each sandboxing directive is refused by name" eachSandbox
            , testCase "every refusal is listed, not only the first" allRefusals
            , testCase "descriptions name the argument's position, not its content" publicText
            , testProperty "a declaration with no refused field converts into a request PID 1 accepts" convertsClean
            , testProperty "an argument systemd would substitute is refused at its position" substitutedRefused
            , testProperty "UMask= is read as octal" umaskOctal
            ]
        ]

-------------------------------------------------------------------------------

service :: Systemd.Service
service =
    Systemd.Service
        { Systemd.service_type = Systemd.Simple
        , Systemd.service_user = "postgrest"
        , Systemd.service_group = "web"
        , Systemd.service_umask = "007"
        , Systemd.service_execStart = Systemd.Start "/opt/rundir/postgrest/bin/postgrest" ["/etc/postgrest/main.conf", "two words", "a\"quote\\"]
        , Systemd.service_restart = Systemd.OnFailure
        , Systemd.service_killmode = Systemd.Process
        , Systemd.service_working_dir = "/opt/rundir/postgrest"
        , Systemd.service_hardening = Systemd.noHardening
        }

config :: Systemd.Config
config =
    Systemd.Config
        { Systemd.config_scope = Systemd.System
        , Systemd.config_unit_dir = "/etc/systemd/system"
        , Systemd.config_target = "salmon-postgrest-main.service"
        , Systemd.config_unit = Systemd.Unit "Postgrest from Salmon (main)" "network-online.target"
        , Systemd.config_service = service
        , Systemd.config_install = Systemd.Install "multi-user.target"
        }

withService :: (Systemd.Service -> Systemd.Service) -> Systemd.Config
withService f = config{Systemd.config_service = f service}

refusalsOf :: Systemd.Config -> [Refusal]
refusalsOf c = either toList (const []) (fromConfig c)

converted :: Systemd.Config -> IO Converted
converted c = case fromConfig c of
    Right x -> pure x
    Left rs -> assertFailure ("refused: " <> show (toList rs)) >> error "unreachable"

mapped :: IO ()
mapped = do
    c <- converted config
    let s = c.converted_service
    assertEqual
        "spawn"
        Spawn
            { spawn_slot = "salmon-postgrest-main"
            , spawn_argv = ["/opt/rundir/postgrest/bin/postgrest", "/etc/postgrest/main.conf", "two words", "a\"quote\\"]
            , spawn_env = Nothing
            , spawn_cwd = Just "/opt/rundir/postgrest"
            , spawn_user = Just (User "postgrest")
            , spawn_group = Just (Group "web")
            , spawn_umask = Just 0o007
            }
        s.service_spawn
    assertEqual "stop signal" sigTERM s.service_stop.stop_signal
    assertEqual "stop grace (systemd's DefaultTimeoutStopSec)" (seconds 90) s.service_stop.stop_grace
    assertBool "no env key" (maybe True (const False) s.service_envKey)
    assertEqual
        "differences"
        [ NoUnitFile
        , DescriptionUnused
        , AfterUnused "network-online.target"
        , RestartBySupervision
        , StopSignalsGroup
        , EnvironmentNotReproduced
        , OutputToLogFile
        , WantedByUnused "multi-user.target"
        ]
        c.converted_differences
    -- fromService gives the service's part, under the slot it is told
    case fromService "other" service of
        Left rs -> assertFailure (show (toList rs))
        Right c' -> do
            assertEqual "fromService's slot" "other" c'.converted_service.service_spawn.spawn_slot
            assertEqual "fromService's argv" s.service_spawn.spawn_argv c'.converted_service.service_spawn.spawn_argv
            assertEqual "fromService's differences" (differences service) c'.converted_differences
    assertEqual
        "PID 1 accepts the request"
        (Right ())
        (checkRequest (Request 1 (OpSpawn s.service_spawn)))

sameNode :: IO ()
sameNode = do
    c <- converted config
    let byHand = defaultService (c.converted_service.service_spawn)
    assertEqual "ref" (mkRef "salmon-init" ("salmon-postgrest-main" :: Text)) (serviceRef c.converted_service)
    assertEqual "ref, as by hand" (serviceRef byHand) (serviceRef c.converted_service)
    assertEqual "shorthand left unset" Nothing c.converted_service.service_shorthand
    assertEqual
        "notes: by hand, then the differences"
        (serviceNotes byHand <> differenceNotes c.converted_differences)
        (serviceNotes c.converted_service)
    assertEqual "extra notes are the differences" (differenceNotes c.converted_differences) c.converted_service.service_notes
    assertEqual
        "notes, pinned"
        [ "argv: /opt/rundir/postgrest/bin/postgrest /etc/postgrest/main.conf \"two words\" \"a\\\"quote\\\""
        , "cwd: /opt/rundir/postgrest"
        , "user: postgrest"
        , "group: web"
        , "umask: 0o7"
        , "differs from systemd: no unit file is written"
        , "differs from systemd: Description= is not used: help names the slot"
        , "differs from systemd: After=network-online.target is not used: order is the graph's edges"
        , "differs from systemd: Restart=on-failure: PID 1 never restarts; the node's supervision policy does (its default, on-failure, restarts on a non-zero exit or a signal, not on exit 0), with PID 1's backoff instead of RestartSec= and the start limit"
        , "differs from systemd: KillMode=process: a stop signals the slot's process group, not only the main process"
        , "differs from systemd: the service environment is PID 1's: systemd's PATH, HOME, USER, LOGNAME, SHELL, LANG, INVOCATION_ID and JOURNAL_STREAM are not set"
        , "differs from systemd: stdout and stderr go to /run/salmon-init/log/<slot>, not the journal"
        , "differs from systemd: WantedBy=multi-user.target is not used: the node is started because it is declared"
        ]
        (serviceNotes c.converted_service)
    again <- converted config
    assertEqual "the same declaration, the same notes" (serviceNotes c.converted_service) (serviceNotes again.converted_service)
    case fromService "other" service of
        Left rs -> assertFailure (show (toList rs))
        Right c' -> assertEqual "fromService's notes: its differences" (differenceNotes (differences service)) c'.converted_service.service_notes
    -- no argument's content in the difference lines
    assertBool "no argument in the extra notes" (not (any ("two words" `Text.isInfixOf`) c.converted_service.service_notes))

slots :: IO ()
slots = do
    assertEqual "" (Right "web") (slotOfUnit "web.service")
    assertEqual "" (Right "web") (slotOfUnit "web")
    assertEqual "" (Right "a_b-9") (slotOfUnit "a_b-9.service")
    mapM_
        (\u -> assertEqual (Text.unpack u) (Left (NotASlot u)) (slotOfUnit u))
        [ "Web.service"
        , "getty@tty1.service"
        , "a.b.service"
        , "web.socket"
        , ".service"
        , "console.service"
        , "supervisor.service"
        , Text.replicate 33 "a" <> ".service"
        ]
    assertEqual "32 is the limit" (Right (Text.replicate 32 "a")) (slotOfUnit (Text.replicate 32 "a" <> ".service"))

eachRefusal :: IO ()
eachRefusal = do
    let one name want c = assertEqual name want (refusalsOf c)
        exec p as = withService (\s -> s{Systemd.service_execStart = Systemd.Start p as})
    one "user scope" [UserScope] config{Systemd.config_scope = Systemd.User}
    one "unit name" [NotASlot "Web.service"] config{Systemd.config_target = "Web.service"}
    one "relative path" [BadExecPath "postgrest"] (exec "postgrest" [])
    one "ignore-failure prefix" [BadExecPath "-/bin/true"] (exec "-/bin/true" [])
    one "privileged prefix" [BadExecPath "+/bin/true"] (exec "+/bin/true" [])
    one "space in path" [BadExecPath "/opt/my app/bin"] (exec "/opt/my app/bin" [])
    one "specifier in path" [BadExecPath "/opt/%i/bin"] (exec "/opt/%i/bin" [])
    one "variable in path" [BadExecPath "/opt/$X/bin"] (exec "/opt/$X/bin" [])
    one "variable" [BadExecArg 2] (exec "/bin/sh" ["-c", "echo $HOME"])
    one "braced variable" [BadExecArg 1] (exec "/bin/x" ["${A}"])
    one "specifier" [BadExecArg 1] (exec "/bin/x" ["--name=%n"])
    one "empty argument" [BadExecArg 1] (exec "/bin/x" ["", "b"])
    one "separator" [BadExecArg 2] (exec "/bin/x" ["a", ";", "b"])
    one "line break" [BadExecArg 1] (exec "/bin/x" ["a\nb"])
    one "NUL" [BadExecArg 1] (exec "/bin/x" ["a\0b"])
    one "a quoted ; is fine" [] (exec "/bin/x" ["a;b", "; b"])
    one "empty user" [EmptyAccount "User"] (withService (\s -> s{Systemd.service_user = ""}))
    one "empty group" [EmptyAccount "Group"] (withService (\s -> s{Systemd.service_group = ""}))
    one "numeric user" [NumericAccount "User"] (withService (\s -> s{Systemd.service_user = "1000"}))
    one "numeric group" [NumericAccount "Group"] (withService (\s -> s{Systemd.service_group = "100"}))
    mapM_
        (\m -> one ("umask " <> show m) [BadUMask m] (withService (\s -> s{Systemd.service_umask = m})))
        ["", "8", "0o22", "u=rwx", "1000", "07777", "00022", " 022"]
    mapM_
        (\d -> one ("cwd " <> show d) [BadWorkingDirectory d] (withService (\s -> s{Systemd.service_working_dir = d})))
        ["", "srv", "~", "~/srv", "-/srv", "/srv/%i", "/srv\n"]

sandboxes :: [(Text, Systemd.Hardening)]
sandboxes =
    [ ("ProtectSystem=", h{Systemd.harden_protect_system = Just Systemd.ProtectStrict})
    , ("ProtectHome=", h{Systemd.harden_protect_home = True})
    , ("PrivateTmp=", h{Systemd.harden_private_tmp = True})
    , ("NoNewPrivileges=", h{Systemd.harden_no_new_privileges = True})
    , ("ReadWritePaths=", h{Systemd.harden_read_write_paths = ["/var/lib/x"]})
    , ("BindReadOnlyPaths=", h{Systemd.harden_bind_read_only_paths = [Systemd.BindPath "/etc/x" Nothing]})
    , ("CapabilityBoundingSet=", h{Systemd.harden_capability_bounding_set = Just []})
    , ("RestrictAddressFamilies=", h{Systemd.harden_restrict_address_families = ["AF_UNIX"]})
    , ("ProtectHostname=", h{Systemd.harden_protect_hostname = True})
    , ("PrivateIPC=", h{Systemd.harden_private_ipc = True})
    , ("PrivateNetwork=", h{Systemd.harden_private_network = True})
    , ("NetworkNamespacePath=", h{Systemd.harden_network_namespace_path = Just "/run/netns/x"})
    ]
  where
    h = Systemd.noHardening

eachSandbox :: IO ()
eachSandbox = do
    mapM_
        ( \(name, hard) ->
            assertEqual (Text.unpack name) [Sandboxed name] (refusalsOf (withService (\s -> s{Systemd.service_hardening = hard})))
        )
        sandboxes
    -- every one of them at once: one refusal each, in the order above
    let allOn =
            Systemd.Hardening
                (Just Systemd.ProtectReadOnly)
                True
                True
                True
                ["/a"]
                (Just ["CAP_NET_BIND_SERVICE"])
                ["AF_INET"]
                True
                True
                True
                (Just "/run/netns/n")
                [Systemd.BindPath "/b" (Just "/c")]
    assertEqual
        "all"
        (fmap (Sandboxed . fst) sandboxes)
        (refusalsOf (withService (\s -> s{Systemd.service_hardening = allOn})))

allRefusals :: IO ()
allRefusals =
    assertEqual
        ""
        [ UserScope
        , NotASlot "getty@tty1.service"
        , BadExecPath "agetty"
        , BadExecArg 1
        , NumericAccount "User"
        , BadUMask "9"
        , BadWorkingDirectory "~"
        , Sandboxed "PrivateTmp="
        ]
        ( refusalsOf
            config
                { Systemd.config_scope = Systemd.User
                , Systemd.config_target = "getty@tty1.service"
                , Systemd.config_service =
                    service
                        { Systemd.service_execStart = Systemd.Start "agetty" ["%I"]
                        , Systemd.service_user = "0"
                        , Systemd.service_umask = "9"
                        , Systemd.service_working_dir = "~"
                        , Systemd.service_hardening = Systemd.noHardening{Systemd.harden_private_tmp = True}
                        }
                }
        )

publicText :: IO ()
publicText = do
    let secretArg = "--token=$S3CR3T"
    case fromConfig (withService (\s -> s{Systemd.service_execStart = Systemd.Start "/bin/x" ["a", secretArg]})) of
        Right _ -> assertFailure "converted"
        Left rs -> do
            assertEqual "" [BadExecArg 2] (toList rs)
            let txt = Text.unwords (fmap describeRefusal (toList rs))
            assertBool (Text.unpack txt) (not ("S3CR3T" `Text.isInfixOf` txt))
            assertBool (Text.unpack txt) ("argument 2" `Text.isInfixOf` txt)
    -- every description is one line
    let everyRefusal =
            [UserScope, NotASlot "x", BadExecPath "x", BadExecArg 1, EmptyAccount "User", NumericAccount "Group", BadUMask "x", BadWorkingDirectory "x", Sandboxed "PrivateTmp="]
        everyDifference = [NoUnitFile, DescriptionUnused, AfterUnused "t", WantedByUnused "t", RestartBySupervision, StopSignalsGroup, EnvironmentNotReproduced, OutputToLogFile]
    mapM_ (\t -> assertBool (Text.unpack t) (not (Text.null t) && not (Text.any (== '\n') t))) (fmap describeRefusal everyRefusal <> fmap describeDifference everyDifference)

-------------------------------------------------------------------------------
-- Properties

nameChar :: Gen Char
nameChar = elements (['a' .. 'z'] <> ['0' .. '9'] <> "_-")

genSlot :: Gen Text
genSlot = do
    n <- chooseInt (1, 32)
    t <- Text.pack <$> sequence (replicate n nameChar)
    pure (if t `elem` ["console", "supervisor"] then "svc" else t)

genAccount :: Gen Text
genAccount = do
    first <- elements ['a' .. 'z']
    rest <- listOf nameChar
    pure (Text.pack (first : take 20 rest))

-- | Characters an argument may hold and still reach the process as written.
argChar :: Gen Char
argChar = elements ("abcXYZ019 \t\"'`\\;:=/.-_@!+~*?[]{}()<>|&#" <> "é")

genArg :: Gen Text
genArg = do
    t <- Text.pack <$> listOf1 argChar
    pure (if t == ";" then "x;" else t)

genPathWord :: Gen String
genPathWord = listOf1 (elements (['a' .. 'z'] <> ['0' .. '9'] <> "._-+@"))

genPath :: Gen String
genPath = do
    ws <- listOf1 genPathWord
    pure (concatMap ('/' :) (take 4 ws))

genUMask :: Gen (Text, Int)
genUMask = do
    m <- chooseInt (0, 0o777)
    width <- chooseInt (0, 1)
    let digits = showOctal m
        padded = replicate (max 0 (3 + width - length digits)) '0' <> digits
    pure (Text.pack padded, m)
  where
    showOctal :: Int -> String
    showOctal 0 = "0"
    showOctal n = go n ""
      where
        go 0 acc = acc
        go k acc = go (k `div` 8) (toEnum (fromEnum '0' + k `mod` 8) : acc)

genService :: Gen (Systemd.Service, Int)
genService = do
    p <- genPath
    as <- take 8 <$> listOf genArg
    u <- genAccount
    g <- genAccount
    (m, mi) <- genUMask
    d <- genPath
    pure
        ( service
            { Systemd.service_execStart = Systemd.Start p as
            , Systemd.service_user = u
            , Systemd.service_group = g
            , Systemd.service_umask = m
            , Systemd.service_working_dir = d
            }
        , mi
        )

showService :: (Systemd.Service, Int) -> String
showService (s, m) =
    show
        ( s.service_execStart.start_path
        , s.service_execStart.start_args
        , s.service_user
        , s.service_group
        , s.service_umask
        , m
        , s.service_working_dir
        )

convertsClean :: Property
convertsClean =
    forAll genSlot $ \slot ->
        forAllShow genService showService $ \(s, m) ->
            let cfg = config{Systemd.config_target = slot <> ".service", Systemd.config_service = s}
             in case fromConfig cfg of
                    Left rs -> counterexample (show (toList rs)) False
                    Right c ->
                        let sp = c.converted_service.service_spawn
                         in counterexample (show sp) $
                                (checkRequest (Request 0 (OpSpawn sp)) === Right ())
                                    .&&. ( ( sp.spawn_argv
                                         , sp.spawn_slot
                                         , sp.spawn_umask
                                         , sp.spawn_cwd
                                         , fmap (.userName) sp.spawn_user
                                         , fmap (.groupName) sp.spawn_group
                                         )
                                            === ( Text.pack s.service_execStart.start_path : s.service_execStart.start_args
                                                , slot
                                                , Just m
                                                , Just (Text.pack s.service_working_dir)
                                                , Just s.service_user
                                                , Just s.service_group
                                                )
                                       )

substitutedRefused :: Property
substitutedRefused =
    forAll (take 6 <$> listOf genArg) $ \before ->
        forAll genArg $ \a ->
            forAll (chooseInt (0, Text.length a)) $ \i ->
                forAll (elements ["$", "%", "${X}", "%n", "$$", "%%"]) $ \sub ->
                    let bad = Text.take i a <> sub <> Text.drop i a
                        args = before <> [bad]
                        cfg = withService (\s -> s{Systemd.service_execStart = Systemd.Start "/bin/x" args})
                     in refusalsOf cfg === [BadExecArg (length args)]

umaskOctal :: Property
umaskOctal =
    forAll genUMask $ \(t, m) ->
        fmap (.converted_service.service_spawn.spawn_umask) (either (Left . toList) Right (fromConfig (withService (\s -> s{Systemd.service_umask = t}))))
            === Right (Just m)
