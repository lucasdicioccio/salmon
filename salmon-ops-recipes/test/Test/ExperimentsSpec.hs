{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.Experiments", the laptop's half.

Layer 0: names (two laptops never share one, by construction), addresses,
the file a laptop is given, what is public, and what a container may reach.

Layer 2, with the user's systemd and rootless podman, under a prefix of its
own: the gateway and a tunnel whose server does not exist, then several
experiments. What each can reach is asked from inside it. The number is
@SALMON_TEST_EXPERIMENTS@ (3); skipped loudly without podman or an image.
-}
module Test.ExperimentsSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, finally)
import Control.Monad (forM_, unless, void)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LC8
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString.Base16 as Base16
import Data.Either (isLeft)
import Data.Functor.Identity (runIdentity)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import System.Directory (doesFileExist, getHomeDirectory, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (fileMode, getFileStatus)
import System.Posix.Process (getProcessID)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, testCaseSteps)
import Test.Tasty.QuickCheck (Gen, choose, conjoin, counterexample, elements, forAll, listOf, listOf1, property, resize, suchThat, testProperty, vectorOf, (===), (==>))

import Salmon.Builtin.Extension
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Op.Ref (Ref)
import Salmon.Reporter (silent)
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet

import SreBox.Experiments
import SreBox.Experiments.Names
import SreBox.TunnelJoin (JoinDoc (..))
import Test.Harness (requireExecutable, runDownCapturing, runUpCapturing, withTempDir)

domain :: Text
domain = "proj.lab.example.org"

laptopIn :: FilePath -> Text -> Laptop
laptopIn dir prefix =
    Laptop
        { laptop_name = "anna"
        , laptop_domain = domain
        , laptop_join = JoinDoc "192.0.2.1:51820" (Text.replicate 43 "A" <> "=") "10.99.0.2" "10.99.0.0/24" 25 [(8080, 8080)]
        , laptop_gateway_image = gatewayImage
        , laptop_kit_image = kitImage
        , laptop_state_dir = dir </> "state"
        , laptop_quadlet_dir = dir </> "quadlets"
        , laptop_systemd_dir = dir </> "units"
        , laptop_prefix = prefix
        , laptop_networks = "10.231.0.0/16"
        }

gatewayImage, kitImage, whoami, alpine :: Text
gatewayImage = "docker.io/library/nginx:alpine"
kitImage = "localhost/salmon-tunnel-kit:1"
whoami = "docker.io/traefik/whoami@sha256:c4717a8d1f0134a7444e24f881160e033991f23027c6c5a9a3f8fd22e70d1d44"
alpine = "docker.io/library/alpine:3"

laptop :: Laptop
laptop = laptopIn "/home/anna" "exp"

demo :: Experiment
demo = Experiment "demo" SignedIn (FromImage (image whoami 80)) 0

tests :: TestTree
tests =
    testGroup
        "SreBox.Experiments"
        [ testProperty "a full name says its laptop, access and experiment" $
            forAll laptopName $ \l -> forAll experimentName $ \n -> forAll (elements [SignedIn, Public]) $ \a ->
                readHost domain (hostName domain l a n) === Just (l, a, n)
        , testProperty "two laptops never have a name in common, and what one's names end in is never the other's" $
            forAll laptopName $ \a -> forAll laptopName $ \b ->
                a /= b ==> forAll experimentName $ \n -> forAll (elements [SignedIn, Public]) $ \x -> forAll (elements [SignedIn, Public]) $ \y ->
                    let h = hostName domain a x n
                     in counterexample (show h) (not (suffix domain b y `Text.isSuffixOf` h))
        , testProperty "a name with the sign-in never ends as one without, on any laptop" $
            forAll laptopName $ \a -> forAll laptopName $ \b -> forAll experimentName $ \n ->
                not (suffix domain b Public `Text.isSuffixOf` hostName domain a SignedIn n)
        , testCase "names that are refused" $ do
            forM_ ["", "a-b", "Anna", "public", Text.replicate 21 "a", "an.na", "ann\233"] $ \n -> assertBool (show n) (not (null (laptopNameProblems n)))
            forM_ ["", "-a", "a-", "A", "a.b", "a b", "xn--a", "a_b", "a;b", "a\n", Text.replicate 60 "a"] $ \n -> assertBool (show n) (not (null (experimentNameProblems "anna" n)))
        , testProperty "a label with any accepted name fits in DNS's 63 characters" $
            forAll laptopName $ \l -> forAll (Text.pack <$> resize 80 (listOf1 (elements "ab-"))) $ \n ->
                null (experimentNameProblems l n) ==> Text.length (Text.takeWhile (/= '.') (hostName domain l Public n)) <= 63
        , testProperty "a slot is nobody else's, and stays with its name" $
            forAll (nub <$> listOf (choose (0, 12))) $ \taken ->
                let known = [Experiment ("e" <> tshow i) SignedIn (LocalPort 1) s | (i, s) <- zip [0 :: Int ..] taken]
                 in conjoin (counterexample "free" (freeSlot "new" known `notElem` taken) : [freeSlot e.exp_name known === e.exp_slot | e <- known])
        , testProperty "two experiments have no address in common, and all are in the laptop's networks" $
            forAll (choose (0, slots laptop - 1)) $ \a -> forAll (choose (0, slots laptop - 1)) $ \b ->
                let all' s = let x = addresses laptop s in [x.net_inside, x.net_gateway, x.net_experiment, x.net_outside, x.net_experiment_outside, x.net_nobody]
                 in counterexample (show (all' a, all' b)) $
                        conjoin [length (nub (all' a)) === 6, property (a == b || null [x | x <- all' a, x `elem` all' b]), property (all ("10.231." `Text.isPrefixOf`) (all' a))]
        , testCase "a laptop's file: what the server says, the rest filled in; an unknown key is refused" $ do
            let given = "{\"name\":\"anna\",\"domain\":\"proj.lab.example.org\",\"join\":{\"version\":1,\"endpoint\":\"192.0.2.1:51820\",\"edge_public_key\":\"" <> LC8.replicate 43 'A' <> "=\",\"address\":\"10.99.0.2\",\"subnet\":\"10.99.0.0/24\",\"keepalive_seconds\":25,\"ports\":[8080]}"
            l <- either assertFailure pure (laptopFromFile "/home/anna" (given <> "}"))
            assertEqual "" [] (laptopProblems l)
            assertEqual "" "/home/anna/.local/state/salmon-publish" l.laptop_state_dir
            assertEqual "round trip" (Just l) (Aeson.decode (Aeson.encode l))
            assertBool "" (isLeft (laptopFromFile "/home/anna" (given <> ",\"nmae\":\"x\"}")))
            assertBool "" (isLeft (laptopFromFile "/home/anna" "{}"))
        , testCase "refusals" $ do
            assertEqual "" ([], []) (laptopProblems laptop, experimentProblems laptop demo)
            forM_ [laptop{laptop_name = "a-b"}, laptop{laptop_domain = "x;y"}, laptop{laptop_state_dir = "state"}, laptop{laptop_networks = "10.0.0.0/30"}, laptop{laptop_networks = "10.0.0.1/16"}, laptop{laptop_prefix = "e_p"}] $ \l ->
                assertBool (show l) (not (null (laptopProblems l)))
            let i = image whoami 80
            forM_ [demo{exp_slot = 4096}, demo{exp_source = LocalPort 0}, with i{image_port = 65536}, with i{image_memory = "lots"}, with i{image_memory = "0g"}, with i{image_ref = "--privileged"}, with i{image_env_file = Just "secrets.env"}, with i{image_args = ["a\nNetwork=host"]}] $ \e ->
                assertBool (show e) (not (null (experimentProblems laptop e)))
            assertEqual "one node, nothing applied" ["experiments-refused"] (shorthands (experimentOp silent laptop demo{exp_name = "A"}))
        , testCase "an experiment's record survives the round trip" $
            forM_ [demo, demo{exp_access = Public}, demo{exp_source = LocalPort 3000}, with (image whoami 80){image_internet = True, image_env_file = Just "/s"}] $ \e ->
                assertEqual "" (Just e) (Aeson.decode (Aeson.encode e))
        , testCase "a container is on its own internal network, hardened, without the laptop's hosts file; nothing is published" $ do
            let rendered = Quadlet.renderContainer (experimentContainer laptop demo (image whoami 80))
            forM_ ["Network=exp-demo:ip=10.231.0.3,mac=02:5a:0a:e7:00:03", "DropCapability=ALL", "ReadOnly=true", "NoNewPrivileges=true", "PodmanArgs=--memory=1g --hosts-file=none"] $ \t ->
                assertBool (Text.unpack t) (t `elem` Text.lines rendered)
            forM_ ["PublishPort", "_out", "Volume"] $ \t -> assertBool (Text.unpack t) (not (t `Text.isInfixOf` rendered))
            assertBool "" ("--internal" `elem` internalNetworkArgs laptop demo)
        , testCase "the internet is a second network, on which every private range leads nowhere" $ do
            let i = (image whoami 80){image_internet = True}
            assertBool "" ("--network=exp-demo_out:ip=10.231.0.11" `Text.isInfixOf` Quadlet.renderContainer (experimentContainer laptop (with i) i))
            forM_ ["10.0.0.0/8", "172.16.0.0/12", "192.168.0.0/16", "169.254.0.0/16", "100.64.0.0/10"] $ \range ->
                assertBool (Text.unpack range) (("--route=" <> range <> ",10.231.0.13") `elem` outwardNetworkArgs laptop (with i))
            assertBool "the gateway stays off it" (not ("_out" `Text.isInfixOf` renderAttachment laptop (with i)))
        , testCase "the gateway listens on its own loopback alone, publishes nothing, and has no capability" $ do
            let listens = [l | l <- Text.lines (renderGateway laptop <> renderRoute laptop demo), "listen " `Text.isInfixOf` l]
            assertEqual "" 3 (length listens)
            assertBool (show listens) (all (" 127.0.0.1:8080" `Text.isInfixOf`) listens)
            let rendered = Quadlet.renderContainer (gatewayContainer laptop)
            assertBool "" (not ("PublishPort" `Text.isInfixOf` rendered) && "DropCapability=ALL" `Text.isInfixOf` rendered)
        , testCase "a secret is only ever its file's path, and the tunnel's key nowhere" $ withTempDir $ \tmp -> do
            let l = laptopIn tmp "exp"
                env = tmp </> "secret.env"
                i = (image whoami 80){image_env_file = Just env}
            writeFile env "TOKEN=correct-horse\n"
            void (runUpCapturing (tunnelKey l))
            key <- Text.strip <$> Text.readFile (keyPath l)
            assertEqual "32 bytes" 44 (Text.length key)
            mode <- (`mod` 0o1000) . fileMode <$> getFileStatus (keyPath l)
            assertEqual "" 0o600 mode
            void (runUpCapturing (tunnelKey l))
            assertEqual "kept" key . Text.strip =<< Text.readFile (keyPath l)
            void (runDownCapturing (tunnelKey l))
            assertBool "kept by down" =<< doesFileExist (keyPath l)
            let texts = Text.unlines (concat [n.shorthand : n.extension.help : n.extension.notes | o <- [laptopOp silent l, experimentOp silent l (with i)], n <- Map.elems (nodes o)])
            assertBool "" (Text.pack env `Text.isInfixOf` texts || not ("TOKEN" `Text.isInfixOf` texts))
            forM_ ["correct-horse", key] $ \t -> assertBool "a secret is told" (not (t `Text.isInfixOf` texts))
        , testCase "images, local ports and the laptop itself render as they did before there were sessions (pinned)" $ do
            let wide = (image alpine 8000){image_hardened = False, image_internet = True, image_args = ["sh"], image_env_file = Just "/home/anna/secret.env"}
                drawn o = Text.unlines (concat [[n.shorthand, tshow n.extension.ref, n.extension.help] <> n.extension.notes | n <- Map.elems (nodes o)])
                texts =
                    [ drawn (laptopOp silent laptop)
                    , drawn (experimentOp silent laptop demo)
                    , drawn (experimentOp silent laptop demo{exp_name = "wide", exp_slot = 3, exp_source = FromImage wide})
                    , drawn (experimentOp silent laptop demo{exp_name = "notes", exp_access = Public, exp_slot = 1, exp_source = LocalPort 3000})
                    , Text.concat [renderGateway laptop, renderRoute laptop demo, renderAttachment laptop demo, Quadlet.renderContainer (experimentContainer laptop (with wide) wide)]
                    ]
            assertEqual "taken before FromSession" ["e6efc96e7e33d36b", "bf6b73c1a5c2b95f", "3f5c1b873c1da658", "d79d6a01ade821f5", "0659919076f8c0bc"] (map (Text.take 16 . Text.decodeUtf8 . Base16.encode . SHA256.hash . Text.encodeUtf8) texts)
        , testCaseSteps "Layer 2: published, apart from each other and from this machine, stopped, removed" laptopRun
        ]
  where
    with i = demo{exp_source = FromImage i}

laptopName, experimentName :: Gen Text
laptopName = (Text.pack <$> (choose (1, 20) >>= \n -> vectorOf n (elements "ab1c"))) `suchThat` (null . laptopNameProblems)
-- names made to be mistaken for others: with a laptop's or "public" in them
experimentName = (Text.intercalate "-" <$> resize 4 (listOf1 (elements ["a", "ab", "public", "1", "demo", "c", ""]))) `suchThat` (null . experimentNameProblems (Text.replicate 20 "a"))

nodes :: Op -> Map.Map Ref (Act Extension)
nodes = Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . runIdentity . expand

shorthands :: Op -> [Text]
shorthands = map (.shorthand) . Map.elems . nodes

-------------------------------------------------------------------------------

laptopRun :: (String -> IO ()) -> IO ()
laptopRun step = requireExecutable "podman" $ do
    missing <- filterM' (fmap (/= ExitSuccess) . imageThere) [gatewayImage, kitImage, whoami, alpine]
    if not (null missing)
        then hPutStrLn stderr ("SKIPPED: the experiments' Layer 2 test needs the images " <> show missing)
        else do
            home <- getHomeDirectory
            pid <- getProcessID
            count <- maybe 3 read <$> lookupEnv "SALMON_TEST_EXPERIMENTS"
            withTempDir $ \tmp -> do
                let l =
                        (laptopIn tmp ("expt" <> Text.pack (show pid)))
                            { laptop_quadlet_dir = home </> ".config/containers/systemd"
                            , laptop_systemd_dir = home </> ".config/systemd/user"
                            , laptop_networks = "10.232.0.0/16"
                            }
                    many' = [Experiment ("e" <> tshow n) SignedIn (FromImage (image whoami 8000){image_args = ["--port", "8000", "--name", "e" <> tshow n]}) n | n <- [0 .. count - 1]]
                    asleep name i = Experiment name SignedIn (FromImage i{image_args = ["sh", "-c", "trap 'exit 0' TERM; nc -lk -p 8000 & wait"]})
                    shut = asleep "shut" (image alpine 8000) count
                    wide = asleep "wide" (image alpine 8000){image_internet = True} (count + 1)
                    lost = Experiment "lost" SignedIn (FromImage (image "localhost/salmon-no-such-image:0" 80)) (count + 2)
                    every = many' <> [shut, wide]
                    down e = runDownCapturing (experimentOp silent l e)
                bracket (pure ()) (const (mapM_ down (every <> [lost]) `finally` runDownCapturing (laptopOp silent l))) $ \_ -> do
                    step "before the laptop is set up, publishing says what to do"
                    early <- runUpCapturing (experimentOp silent l shut)
                    assertBool (show (failures early)) (any ("laptop up" `Text.isInfixOf`) (failures early))
                    step "the gateway and the tunnel"
                    succeeds =<< runUpCapturing (laptopOp silent l)
                    before <- started l
                    step (show (length every) <> " experiments")
                    forM_ every $ \e -> succeeds =<< runUpCapturing (experimentOp silent l e)
                    assertEqual "nobody restarted the gateway" before =<< started l
                    threadDelay 500000
                    forM_ many' $ \e -> do
                        answer <- ask l (url l e)
                        assertBool (show answer) (("200" `Text.isSuffixOf` answer) && ("Name: " <> e.exp_name) `elem` Text.lines answer)
                    assertEqual "the list" (map (.exp_name) (sortOn' every)) . map (.exp_name) =<< published l
                    index <- ask l ("https://" <> laptopHost domain "anna" <> "/index.json")
                    forM_ every $ \e -> assertBool (show e) (("\"" <> Text.drop 8 (url l e) <> "\"") `Text.isInfixOf` index)
                    nobody <- ask l ("https://" <> hostName domain "anna" SignedIn "nobody")
                    assertBool (show nobody) ("404" `Text.isSuffixOf` nobody)
                    step "a second pass changes nothing"
                    again <- runUpCapturing (experimentOp silent l wide)
                    assertEqual "" [] [n | UpDown.Done act <- again, let n = act.shorthand, n `elem` ["podman-quadlet", "experiment-attachment", "experiment-route", "experiment-network"]]
                    step "from inside: not another, not the gateway, not this machine; the internet if asked for"
                    forM_ [shut, wide] $ \e -> do
                        let own = (addresses l e.exp_slot).net_gateway
                            other = (addresses l 0)
                        reached <- mapM (reaches l e) [(own, 8080), (other.net_experiment, 8000), (other.net_gateway, 8080), ("169.254.1.2", 22)]
                        assertEqual (show e.exp_name) [False, False, False, False] reached
                    assertEqual "no way out" False =<< reaches l shut ("1.1.1.1", 443)
                    assertEqual "the probe sees what does answer" True =<< reaches l shut ((addresses l shut.exp_slot).net_experiment, 8000)
                    step "stopped: a clear page, soon; started again: back at once"
                    first <- case many' of
                        e : _ -> pure e
                        [] -> assertFailure "SALMON_TEST_EXPERIMENTS is 0"
                    systemctl ["stop", unitName l first.exp_name]
                    gone <- ask l (url l first)
                    assertBool (show gone) ("Not running" `Text.isInfixOf` gone && "503" `Text.isSuffixOf` gone)
                    systemctl ["start", unitName l first.exp_name]
                    threadDelay 500000
                    back <- ask l (url l first)
                    assertBool (show back) ("200" `Text.isSuffixOf` back)
                    step "the gateway restarted: everybody is still there"
                    systemctl ["restart", gatewayName l]
                    threadDelay 500000
                    forM_ many' $ \e -> ask l (url l e) >>= \a -> assertBool (show a) ("200" `Text.isSuffixOf` a)
                    step "one whose image cannot be had fails, and can be removed"
                    failed <- runUpCapturing (experimentOp silent l lost)
                    assertBool "" (not (null (failures failed)))
                    succeeds =<< down lost
                    step "removed: the others stay, and nothing of it is left"
                    succeeds =<< down first
                    absent <- ask l (url l first)
                    assertBool (show absent) ("404" `Text.isSuffixOf` absent)
                    forM_ (drop 1 many') $ \e -> ask l (url l e) >>= \a -> assertBool (show a) ("200" `Text.isSuffixOf` a)
                    forM_ (drop 1 every) $ \e -> succeeds =<< down e
                    succeeds =<< runDownCapturing (laptopOp silent l)
                    (_, networks, _) <- readProcessWithExitCode "podman" ["network", "ls", "--format={{.Name}}"] ""
                    assertBool networks (not (l.laptop_prefix `Text.isInfixOf` Text.pack networks))
                    (_, units, _) <- readProcessWithExitCode "systemctl" ["--user", "list-units", "--all", "--no-legend", Text.unpack l.laptop_prefix <> "*"] ""
                    assertEqual "" "" units
                    left <- listDirectory l.laptop_quadlet_dir
                    assertEqual "" [] [f | f <- left, l.laptop_prefix `Text.isPrefixOf` Text.pack f]
                    assertBool "the key stays" =<< doesFileExist (keyPath l)
  where
    imageThere i = (\(c, _, _) -> c) <$> readProcessWithExitCode "podman" ["image", "exists", Text.unpack i] ""
    filterM' p xs = map fst . filter snd . zip xs <$> mapM p xs
    sortOn' = map snd . Map.toAscList . Map.fromList . map (\e -> (e.exp_name, e))
    systemctl args = readProcessWithExitCode "systemctl" ("--user" : map Text.unpack args) "" >>= \(c, _, err) -> assertEqual err ExitSuccess c
    started l = (\(_, out, _) -> out) <$> readProcessWithExitCode "podman" ["inspect", "--format={{.State.StartedAt}}", Text.unpack (gatewayName l)] ""

    -- as the kit asks: from the gateway's own loopback
    ask :: Laptop -> Text -> IO Text
    ask l address = do
        let (h, path) = Text.breakOn "/" (Text.drop 8 address)
        (_, out, err) <- readProcessWithExitCode "podman" ["exec", Text.unpack (gatewayName l), "curl", "-s", "-m", "8", "-w", "\\n%{http_code}", "-H", "Host: " <> Text.unpack h, "http://127.0.0.1:8080" <> Text.unpack (if Text.null path then "/" else path)] ""
        unless (null err) (hPutStrLn stderr err)
        pure (Text.pack out)

    reaches :: Laptop -> Experiment -> (Text, Int) -> IO Bool
    reaches l e (address, port) = do
        (code, _, _) <- readProcessWithExitCode "podman" ["exec", Text.unpack (unitName l e.exp_name), "nc", "-z", "-w2", Text.unpack address, show port] ""
        pure (code == ExitSuccess)

    succeeds reports = assertEqual "" [] (failures reports)

failures :: [UpDown.Report Extension] -> [Text]
failures reports = [act.extension.help <> ": " <> tshow e | UpDown.Failed act e <- reports]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
