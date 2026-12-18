{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for 'Systemd.Hardening' (feature @2c7439ad@, Tier A of
@specs/service-sandboxing.md@; its @harden_network_namespace_path@ is
feature @5a2323f5@, §3 of @specs/netns-traffic-pinning.md@; its
@harden_bind_read_only_paths@ is feature @cb486976@, for the pinned egress's
resolv.conf).

The load-bearing property is the first one: a 'Systemd.Service' declared
with 'Systemd.noHardening' renders exactly what 'Systemd.render_service'
rendered before the field existed. 'legacyRenderService' is a verbatim copy
of that renderer (master at c922262), so the comparison is with the old
code, not with the new code's idea of itself. Every existing declaration
passes 'Systemd.noHardening'; the recipe specs (@PgBouncerSpec@,
@HaproxySpec@, @EtcdSpec@, @PatroniSpec@, @NginxEdgeSpec@, @SystemdSpec@)
pin their unit files' bytes as well.

Nothing here asks a systemd whether it applies the directives; see the
module notes for what was run by hand.
-}
module Test.SystemdHardeningSpec (tests) where

import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck (Gen, counterexample, elements, forAll, forAllShow, listOf, oneof, sublistOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Builtin.Nodes.Systemd as Systemd

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Systemd hardening (feature 2c7439ad)"
        [ testProperty "noHardening: render_service renders what it rendered before Hardening existed, either scope" $
            forAllShow genScopedService showScoped $ \(scope, svc) ->
                Systemd.render_service scope svc === legacyRenderService scope svc
        , testProperty "noHardening: render_config renders what it rendered before, either scope" $
            forAllShow genScopedService showScoped $ \(scope, svc) ->
                let cfg = Systemd.Config scope "/etc/systemd/system" "x.service" (Systemd.Unit "x" "network-online.target") svc (Systemd.Install "multi-user.target")
                 in Systemd.render_config cfg === legacyRenderConfig cfg
        , testProperty "a hardened service is the old [Service] section with the hardening lines appended" $
            forAllShow ((,) <$> genScopedService <*> genHardening) (\(sc, h) -> showScoped sc <> "\n" <> show h) $ \((scope, svc), h) ->
                Systemd.render_service scope svc{Systemd.service_hardening = h}
                    === Text.unlines (Text.lines (legacyRenderService scope svc) <> Systemd.render_hardening h)
        , testProperty "render_hardening is empty exactly for noHardening" $
            forAll genHardening $ \h ->
                null (Systemd.render_hardening h) === (h == Systemd.noHardening)
        , testProperty "one line per non-default field (one per read-write path), each a known directive" $
            forAll genHardening $ \h ->
                let ls = Systemd.render_hardening h
                 in counterexample (show ls) $
                        (length ls === expectedLines h)
                            .&&. (filter (`notElem` directiveNames) (map directiveOf ls) === [])
        , testProperty "the rendered directives read back as the Hardening they came from" $
            forAll genHardening $ \h ->
                let ls = Systemd.render_hardening h
                 in counterexample (show ls) $ readBack ls === h
        , testProperty "the hardening lines are the same in either scope" $
            forAllShow ((,) <$> genScopedService <*> genHardening) (\(sc, h) -> showScoped sc <> "\n" <> show h) $ \((_, svc), h) ->
                let hardened = svc{Systemd.service_hardening = h}
                    sectionTail scope = drop (length (Text.lines (legacyRenderService scope svc))) (Text.lines (Systemd.render_service scope hardened))
                 in sectionTail Systemd.System === sectionTail Systemd.User
        , testCase "noHardening, pinned: the unit SystemdSpec pins, byte for byte" $
            assertEqual
                ""
                "[Unit]\nDescription=a service\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=nobody\nGroup=nogroup\nUMask=0022\nExecStart=/bin/true\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (pinnedConfig Systemd.noHardening))
        , testCase "every directive, pinned: order, spelling and quoting" $
            assertEqual
                ""
                [ "ProtectSystem=strict"
                , "ProtectHome=yes"
                , "PrivateTmp=yes"
                , "NoNewPrivileges=yes"
                , "ReadWritePaths=/run/pgbouncer"
                , "ReadWritePaths=\"/var/lib/with space\""
                , "BindReadOnlyPaths=/etc/netns/ns-internaltool-a-0/resolv.conf:/etc/resolv.conf"
                , "BindReadOnlyPaths=/srv/ro"
                , "CapabilityBoundingSet=CAP_NET_BIND_SERVICE CAP_SETUID"
                , "RestrictAddressFamilies=AF_UNIX AF_INET AF_INET6"
                , "ProtectHostname=yes"
                , "PrivateIPC=yes"
                , "PrivateNetwork=yes"
                , "NetworkNamespacePath=/run/netns/ns-internaltool-a-0"
                ]
                (Systemd.render_hardening everything)
        , testCase "the three ProtectSystem levels" $
            assertEqual
                ""
                [["ProtectSystem=yes"], ["ProtectSystem=full"], ["ProtectSystem=strict"]]
                [Systemd.render_hardening Systemd.noHardening{Systemd.harden_protect_system = Just l} | l <- [Systemd.ProtectReadOnly, Systemd.ProtectFull, Systemd.ProtectStrict]]
        , testProperty "NetworkNamespacePath: Nothing writes no line, Just one line, whatever else is set" $
            forAll genHardening $ \h ->
                let count = length . filter ((== "NetworkNamespacePath") . directiveOf) . Systemd.render_hardening
                 in (count h{Systemd.harden_network_namespace_path = Nothing} === 0)
                        .&&. (count h{Systemd.harden_network_namespace_path = Just "/run/netns/x"} === 1)
        , testProperty "NetworkNamespacePath: setting it only appends its line, last, to what the rest renders" $
            forAll genHardening $ \h ->
                let without = h{Systemd.harden_network_namespace_path = Nothing}
                 in Systemd.render_hardening h{Systemd.harden_network_namespace_path = Just "/run/netns/ns-a"}
                        === Systemd.render_hardening without <> ["NetworkNamespacePath=/run/netns/ns-a"]
        , testCase "NetworkNamespacePath: '%' is doubled, whitespace and quotes are left as written (systemd keeps quotes)" $
            assertEqual
                ""
                [["NetworkNamespacePath=/run/netns/100%%n"], ["NetworkNamespacePath=/run/netns/with space"], ["NetworkNamespacePath=/run/netns/\"q\""]]
                [Systemd.render_hardening Systemd.noHardening{Systemd.harden_network_namespace_path = Just p} | p <- ["/run/netns/100%n", "/run/netns/with space", "/run/netns/\"q\""]]
        , testCase "a unit joining a network namespace only, pinned: one line at the end of [Service]" $
            assertEqual
                ""
                "[Unit]\nDescription=a service\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=nobody\nGroup=nogroup\nUMask=0022\nExecStart=/bin/true\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\nNetworkNamespacePath=/run/netns/ns-internaltool-a-0\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (pinnedConfig Systemd.noHardening{Systemd.harden_network_namespace_path = Just "/run/netns/ns-internaltool-a-0"}))
        , testProperty "BindReadOnlyPaths: one line per entry, nothing when empty, whatever else is set" $
            forAll genHardening $ \h ->
                let count = length . filter ((== "BindReadOnlyPaths") . directiveOf) . Systemd.render_hardening
                 in (count h{Systemd.harden_bind_read_only_paths = []} === 0)
                        .&&. (count h === length h.harden_bind_read_only_paths)
        , testCase "BindReadOnlyPaths: '%' doubled, ':' escaped, whitespace, quotes and backslashes quoted per part" $
            assertEqual
                ""
                [ "BindReadOnlyPaths=/a"
                , "BindReadOnlyPaths=/a:/b"
                , "BindReadOnlyPaths=/100%%n:/x"
                , "BindReadOnlyPaths=\"/with space\":/b"
                , "BindReadOnlyPaths=/a:/c\\:d"
                , "BindReadOnlyPaths=\"/e f\\:g\":/h"
                , "BindReadOnlyPaths=\"/q\"'\"'\"\\\\'\""
                ]
                ( Systemd.render_hardening
                    Systemd.noHardening
                        { Systemd.harden_bind_read_only_paths =
                            [ Systemd.BindPath "/a" Nothing
                            , Systemd.BindPath "/a" (Just "/b")
                            , Systemd.BindPath "/100%n" (Just "/x")
                            , Systemd.BindPath "/with space" (Just "/b")
                            , Systemd.BindPath "/a" (Just "/c:d")
                            , Systemd.BindPath "/e f:g" (Just "/h")
                            , Systemd.BindPath "/q\"\\'" Nothing
                            ]
                        }
                )
        , testCase "a unit joining a network namespace with its resolv.conf, pinned" $
            assertEqual
                ""
                "[Unit]\nDescription=a service\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=nobody\nGroup=nogroup\nUMask=0022\nExecStart=/bin/true\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\nBindReadOnlyPaths=/etc/netns/ns-a/resolv.conf:/etc/resolv.conf\nNetworkNamespacePath=/run/netns/ns-a\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                ( Systemd.render_config
                    ( pinnedConfig
                        Systemd.noHardening
                            { Systemd.harden_network_namespace_path = Just "/run/netns/ns-a"
                            , Systemd.harden_bind_read_only_paths = [Systemd.BindPath "/etc/netns/ns-a/resolv.conf" (Just "/etc/resolv.conf")]
                            }
                    )
                )
        , testCase "an empty capability set is written as the empty assignment, which drops every capability" $
            assertEqual "" ["CapabilityBoundingSet="] (Systemd.render_hardening Systemd.noHardening{Systemd.harden_capability_bounding_set = Just []})
        , testCase "a hardened unit, pinned: the directives sit at the end of [Service]" $
            assertEqual
                ""
                "[Unit]\nDescription=a service\nAfter=network-online.target\n\n\n[Service]\nType=simple\nUser=nobody\nGroup=nogroup\nUMask=0022\nExecStart=/bin/true\nRestart=on-failure\nKillMode=process\nWorkingDirectory=/\nProtectSystem=strict\nProtectHome=yes\nPrivateTmp=yes\nNoNewPrivileges=yes\nReadWritePaths=/run/x\nCapabilityBoundingSet=\nRestrictAddressFamilies=AF_UNIX\n\n\n[Install]\nWantedBy=multi-user.target\n\n"
                (Systemd.render_config (pinnedConfig profile))
        ]
  where
    everything =
        Systemd.Hardening
            { Systemd.harden_protect_system = Just Systemd.ProtectStrict
            , Systemd.harden_protect_home = True
            , Systemd.harden_private_tmp = True
            , Systemd.harden_no_new_privileges = True
            , Systemd.harden_read_write_paths = ["/run/pgbouncer", "/var/lib/with space"]
            , Systemd.harden_capability_bounding_set = Just ["CAP_NET_BIND_SERVICE", "CAP_SETUID"]
            , Systemd.harden_restrict_address_families = ["AF_UNIX", "AF_INET", "AF_INET6"]
            , Systemd.harden_protect_hostname = True
            , Systemd.harden_private_ipc = True
            , Systemd.harden_private_network = True
            , Systemd.harden_network_namespace_path = Just "/run/netns/ns-internaltool-a-0"
            , Systemd.harden_bind_read_only_paths =
                [ Systemd.BindPath "/etc/netns/ns-internaltool-a-0/resolv.conf" (Just "/etc/resolv.conf")
                , Systemd.BindPath "/srv/ro" Nothing
                ]
            }
    profile =
        Systemd.noHardening
            { Systemd.harden_protect_system = Just Systemd.ProtectStrict
            , Systemd.harden_protect_home = True
            , Systemd.harden_private_tmp = True
            , Systemd.harden_no_new_privileges = True
            , Systemd.harden_read_write_paths = ["/run/x"]
            , Systemd.harden_capability_bounding_set = Just []
            , Systemd.harden_restrict_address_families = ["AF_UNIX"]
            }

pinnedConfig :: Systemd.Hardening -> Systemd.Config
pinnedConfig h =
    Systemd.Config Systemd.System "/etc/systemd/system" "pinned.service" unit svc install
  where
    unit = Systemd.Unit "a service" "network-online.target"
    svc = Systemd.Service Systemd.Simple "nobody" "nogroup" "0022" (Systemd.Start "/bin/true" []) Systemd.OnFailure Systemd.Process "/" h
    install = Systemd.Install "multi-user.target"

-------------------------------------------------------------------------------
-- The renderer as it was before Hardening (master c922262), copied verbatim
-- but for reading the fields through the new record.

legacyRenderConfig :: Systemd.Config -> Text
legacyRenderConfig c =
    Text.unlines
        [ Systemd.render_unit c.config_unit
        , ""
        , legacyRenderService c.config_scope c.config_service
        , ""
        , Systemd.render_install c.config_install
        ]

legacyRenderService :: Systemd.Scope -> Systemd.Service -> Text
legacyRenderService scope s =
    Text.unlines $
        mconcat
            [ ["[Service]", "Type=" <> render_type s.service_type]
            , case scope of
                Systemd.System -> ["User=" <> s.service_user, "Group=" <> s.service_group]
                Systemd.User -> []
            ,
                [ "UMask=" <> s.service_umask
                , "ExecStart=" <> render_start s.service_execStart
                , "Restart=" <> render_restart s.service_restart
                , "KillMode=" <> render_killmode s.service_killmode
                , "WorkingDirectory=" <> Text.pack s.service_working_dir
                ]
            ]
  where
    render_type :: Systemd.ServiceType -> Text
    render_type Systemd.Simple = "simple"

    render_start :: Systemd.Start -> Text
    render_start st = Text.unwords (Text.pack st.start_path : map Systemd.quoteArg st.start_args)

    render_restart :: Systemd.RestartDirective -> Text
    render_restart Systemd.OnFailure = "on-failure"

    render_killmode :: Systemd.KillMode -> Text
    render_killmode Systemd.Process = "process"

-------------------------------------------------------------------------------
-- Generators

genText :: Gen Text
genText = Text.pack <$> listOf (elements "abz09-_/. \"'$%\\")

-- | 'Systemd.Service' has no 'Show'; its unit section, as rendered before, stands in.
showScoped :: (Systemd.Scope, Systemd.Service) -> String
showScoped (scope, svc) = show scope <> "\n" <> Text.unpack (legacyRenderService scope svc)

genScopedService :: Gen (Systemd.Scope, Systemd.Service)
genScopedService = do
    scope <- elements [Systemd.System, Systemd.User]
    user <- genText
    group <- genText
    umask <- elements ["0022", "007", "0077", ""]
    path <- Text.unpack <$> genText
    args <- listOf genText
    wd <- Text.unpack <$> genText
    pure (scope, Systemd.Service Systemd.Simple user group umask (Systemd.Start path args) Systemd.OnFailure Systemd.Process wd Systemd.noHardening)

-- | Paths and names as systemd would take them: no newline, no '=' issue
-- (the value is everything after the first '='), whitespace and quotes in
-- paths allowed (they are quoted).
genHardening :: Gen Systemd.Hardening
genHardening =
    Systemd.Hardening
        <$> oneof [pure Nothing, Just <$> elements [minBound .. maxBound]]
        <*> bool
        <*> bool
        <*> bool
        <*> listOf genPath
        <*> oneof [pure Nothing, Just <$> sublistOf ["CAP_NET_BIND_SERVICE", "CAP_SETUID", "CAP_SETGID", "CAP_CHOWN"]]
        <*> sublistOf ["AF_UNIX", "AF_INET", "AF_INET6", "AF_NETLINK"]
        <*> bool
        <*> bool
        <*> bool
        <*> oneof [pure Nothing, Just <$> genNsPath]
        <*> listOf (Systemd.BindPath <$> genBindPath <*> oneof [pure Nothing, Just <$> genBindPath])
  where
    bool = elements [False, True]
    -- No newline (nothing guards one, in any field); '%' and spaces are in.
    genNsPath = ('/' :) <$> listOf (elements "abz09-_/. %\"'\\")
    genPath = ('/' :) <$> listOf (elements "abz09-_/. \"'\\")
    genBindPath = ('/' :) <$> listOf (elements "abz09-_/. %:\"'\\$`")

-------------------------------------------------------------------------------
-- Reading the directives back

directiveNames :: [Text]
directiveNames =
    [ "ProtectSystem"
    , "ProtectHome"
    , "PrivateTmp"
    , "NoNewPrivileges"
    , "ReadWritePaths"
    , "BindReadOnlyPaths"
    , "CapabilityBoundingSet"
    , "RestrictAddressFamilies"
    , "ProtectHostname"
    , "PrivateIPC"
    , "PrivateNetwork"
    , "NetworkNamespacePath"
    ]

directiveOf :: Text -> Text
directiveOf = fst . Text.breakOn "="

valueOf :: Text -> Text
valueOf = Text.drop 1 . snd . Text.breakOn "="

expectedLines :: Systemd.Hardening -> Int
expectedLines h =
    length
        ( filter
            id
            [ isJust h.harden_protect_system
            , h.harden_protect_home
            , h.harden_private_tmp
            , h.harden_no_new_privileges
            , isJust h.harden_capability_bounding_set
            , not (null h.harden_restrict_address_families)
            , h.harden_protect_hostname
            , h.harden_private_ipc
            , h.harden_private_network
            , isJust h.harden_network_namespace_path
            ]
        )
        + length h.harden_read_write_paths
        + length h.harden_bind_read_only_paths

-- | What systemd would make of the lines, for the directives rendered here.
readBack :: [Text] -> Systemd.Hardening
readBack ls =
    Systemd.Hardening
        { Systemd.harden_protect_system = case values "ProtectSystem" of
            [] -> Nothing
            vs -> Just (level (last vs))
        , Systemd.harden_protect_home = yes "ProtectHome"
        , Systemd.harden_private_tmp = yes "PrivateTmp"
        , Systemd.harden_no_new_privileges = yes "NoNewPrivileges"
        , Systemd.harden_read_write_paths = map (Text.unpack . unquote) (values "ReadWritePaths")
        , Systemd.harden_capability_bounding_set = case values "CapabilityBoundingSet" of
            [] -> Nothing
            vs -> Just (Text.words (last vs))
        , Systemd.harden_restrict_address_families = concatMap Text.words (values "RestrictAddressFamilies")
        , Systemd.harden_protect_hostname = yes "ProtectHostname"
        , Systemd.harden_private_ipc = yes "PrivateIPC"
        , Systemd.harden_private_network = yes "PrivateNetwork"
        , Systemd.harden_network_namespace_path = case values "NetworkNamespacePath" of
            [] -> Nothing
            vs -> Just (Text.unpack (unpercent (last vs)))
        , Systemd.harden_bind_read_only_paths = map bindBack (values "BindReadOnlyPaths")
        }
  where
    values name = [valueOf l | l <- ls, directiveOf l == name]
    yes name = "yes" `elem` values name
    level "yes" = Systemd.ProtectReadOnly
    level "full" = Systemd.ProtectFull
    level "strict" = Systemd.ProtectStrict
    level other = error ("not a ProtectSystem level: " <> Text.unpack other)

{- | Reads @SOURCE[:DEST]@ the way systemd splits it: a part ends at a @:@
not escaped as @\\:@; a double-quoted run is taken literally but for @\\@
escapes, a single-quoted run literally.
-}
bindBack :: Text -> Systemd.BindPath
bindBack v = case splitWord (Text.unpack v) of
    (src, ':' : rest) -> Systemd.BindPath (unp src) (Just (unp (fst (splitWord rest))))
    (src, _) -> Systemd.BindPath (unp src) Nothing
  where
    unp = Text.unpack . unpercent . Text.pack
    splitWord :: String -> (String, String)
    splitWord ('"' : rest) = inQuotes rest
    splitWord ('\'' : rest) = inSingle rest
    splitWord (':' : rest) = ("", ':' : rest)
    splitWord ('\\' : ':' : rest) = let (w, r) = splitWord rest in (':' : w, r)
    splitWord (c : rest) = let (w, r) = splitWord rest in (c : w, r)
    splitWord [] = ("", "")
    inQuotes ('\\' : c : rest) = let (w, r) = inQuotes rest in (c : w, r)
    inQuotes ('"' : rest) = splitWord rest
    inQuotes (c : rest) = let (w, r) = inQuotes rest in (c : w, r)
    inQuotes [] = ("", "")
    inSingle ('\'' : rest) = splitWord rest
    inSingle (c : rest) = let (w, r) = inSingle rest in (c : w, r)
    inSingle [] = ("", "")

-- | Undoes the @%@ doubling (systemd's specifier escape): @%%@ is @%@.
unpercent :: Text -> Text
unpercent = Text.replace "%%" "%"

-- | Undoes 'Systemd.quoteArg'.
unquote :: Text -> Text
unquote t
    | Just inner <- Text.stripPrefix "\"" t >>= Text.stripSuffix "\"" = Text.pack (go (Text.unpack inner))
    | otherwise = t
  where
    go ('\\' : c : rest) = c : go rest
    go (c : rest) = c : go rest
    go [] = []
