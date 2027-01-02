{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 0 of "SreBox.FleetMachine": who a machine is, what a document may
say, the files it turns into, its graph, and the two scripts beside the disk.
The machines themselves are "Test.FleetMachineVmSpec".
-}
module Test.FleetMachineSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Network.HTTP.Client (RequestBody (..), defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestBody, responseBody, responseStatus)
import Network.HTTP.Types (statusCode)
import Options.Applicative (defaultPrefs, execParserPure, info)
import qualified Options.Applicative as Opt
import Options.Generic (parseRecord)
import System.Directory (createDirectoryIfMissing, doesFileExist, findExecutable, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import Test.QuickCheck (Gen, Property, chooseInt, counterexample, elements, forAll, ioProperty, listOf, listOf1, oneof, resize, shuffle, withMaxSuccess, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import Salmon.Builtin.Extension (Extension (..), evalDeps)
import Salmon.Builtin.Netlink (parseIPv4)
import Salmon.Builtin.Nodes.NetInterface (networkProblems)
import Salmon.Builtin.Nodes.SalmonInit (newClient)
import Salmon.Builtin.Nodes.SalmonInit.FromSystemd (fromConfig)
import Salmon.Builtin.RoleSupervisor (Role (..), serveCommand)
import Salmon.Op.Actions (Act (..))
import Salmon.Op.Configure (gen)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import SreBox.DebianMachine (acceleration)
import SreBox.FleetMachine
import Test.Harness (freeTcpPort, kvmUsable, withTempDir, writeExecutable)

tests :: TestTree
tests =
    testGroup
        "a fleet of machines under salmon-init (Layer 0)"
        [ testGroup
            "who a machine is"
            [ testProperty "its label and its card say it, whatever else is there" propWho
            , testCase "what is no machine of the fleet" nobody
            , testProperty "it follows its own label, and its flags are ones of run serve" propFollows
            ]
        , testGroup
            "what a document may say"
            [ testProperty "words that are taken cannot change the shape of nginx's configuration" propShape
            , testProperty "a document is one service, in words" propDocument
            , testCase "what is refused" refusedWords
            ]
        , testGroup
            "the machine"
            [ testProperty "each backend is asked, once" propBackends
            , testCase "its graph: a version restarts the web server alone, and no service stands on the network" graph
            , testCase "both services can be run by salmon-init" (assertBool "" (isRight (fromConfig webUnit) && isRight (fromConfig frontUnit)))
            ]
        , testGroup
            "the disk and the scripts"
            [ testCase "the disk has the public key alone" publicAlone
            , testCase "a program that is not static is refused, and a private key's file" imageRefused
            , testProperty "start.sh: the label, a hardware address of its own, a disk made once" propStart
            , testCase "start.sh refuses what is no machine" startRefused
            , testCase "registry.py: the documents, and the newest status of each machine" registry
            ]
        ]

-------------------------------------------------------------------------------

labels :: Gen Text
labels = Text.pack <$> ((:) <$> elements "abz0" <*> resize 12 (listOf (elements "ab-z09")))

address :: Gen Text
address = (\b c d -> Text.intercalate "." ("10" : map tshow [b, c, d])) <$> chooseInt (0, 255) <*> chooseInt (0, 255) <*> chooseInt (1, 254)

hardware :: Text -> Text
hardware = maybe "" hardwareOf . parseIPv4

propWho :: Property
propWho = forAll ((,,,) <$> labels <*> address <*> shuffle ["root=/dev/vda", "rw", "init=/usr/sbin/salmon-init", "salmon_init.backoff=off"] <*> resize 3 (listOf (elements ["52:54:00:00:02:0f", "00:00:00:00:00:00", "", "52:54:0a:4d:00", "52:54:0b:4d:00:0c"]))) $ \(l, a, others, cards) ->
    forAll (shuffle ("salmon_fleet.label=" <> l : others)) $ \line -> forAll (shuffle (hardware a <> "\n" : cards)) $ \cards' ->
        let who = Who l a (hardware a)
         in whoAmI (Text.unwords line <> "\n") cards' === Right who
                .&&. parsed (whoWords who) === Just (SeedBase (whoName who) a)
                .&&. (l <> "-") `Text.isPrefixOf` whoName who
                .&&. counterexample "its networks" (foldMap networkProblems (networks a) === [])

nobody :: Assertion
nobody = do
    let card = hardware "10.77.0.21"
        ok = "rw salmon_fleet.label=web"
    assertBool "this one is" (isRight (whoAmI ok [card]))
    forM_
        [ ("no label", "rw", [card])
        , ("two labels", ok <> " salmon_fleet.label=front", [card])
        , ("an empty one", "salmon_fleet.label=", [card])
        , ("one that is a path", "salmon_fleet.label=../web", [card])
        , ("one that is an option", "salmon_fleet.label=--x", [card])
        , ("no card", ok, ["52:54:00:00:02:0f"])
        , ("two cards", ok, [card, hardware "10.77.0.22"])
        ]
        $ \(what, line, cards) -> assertBool what (isLeft (whoAmI line cards))

propFollows :: Property
propFollows = forAll ((,,) <$> labels <*> address <*> chooseInt (1, 100)) $ \(l, a, every) ->
    let who = Who l a (hardware a)
        args = serveArguments (Fleet 8090 every) who
        after o = [y | (x, y) <- zip args (drop 1 args), x == o]
     in either (\e -> counterexample e False) (const (counterexample "" True)) (serveCommand role{roleServeArgs = args})
            .&&. after "--label" === [Text.unpack l]
            .&&. after "--status-sink-host" === [Text.unpack (whoName who)]
            .&&. counterexample "signed, kept, and may switch" (all (`elem` args) ["--follow-key", "--follow-cache", "--follow-switch", "--follow-refuse-older"])

-------------------------------------------------------------------------------

parsed :: [Text] -> Maybe Seed
parsed ws = case execParserPure defaultPrefs (info parseRecord mempty) (map Text.unpack ws) of
    Opt.Success s -> Just s
    _ -> Nothing

-- | Anything a person, or somebody else, may write there.
texts :: Gen Text
texts = Text.pack <$> oneof [resize 12 (listOf1 (elements "aZ09._-")), resize 8 (listOf (elements "a1.;{}\"'$\\\n #é-")), elements ["10.77.0.21", "10.77.0.021", "10.77.0.21:80", "1;}", "$pid"]]

propShape :: Property
propShape = forAll texts $ \t ->
    let shape = Text.filter (`elem` (";{}\"'$\\\n#" :: String))
     in counterexample "a version" (case parsed ["web", "--version=" <> t] of
            Just (SeedWeb v) -> v === t .&&. shape (webConfig v) === shape (webConfig "1") .&&. isNothing (versionProblem v)
            _ -> isJust (versionProblem t) === True)
            .&&. counterexample "a backend" (case parsed ["front", "--backend=" <> t] of
                Just (SeedFront [b]) -> b === t .&&. shape (frontConfig [b]) === shape (frontConfig ["10.0.0.1"]) .&&. isJust (parseIPv4 b)
                _ -> isJust (backendProblem t) === True)

propDocument :: Property
propDocument = forAll (resize 3 (listOf entry)) $ \es ->
    null (documentProblems (Follow.Document "x" es Nothing)) === (length es <= 1 && all good es)
  where
    entry = elements [Follow.SeedWords ["web", "--version", "1"], Follow.SeedWords ["front", "--backend", "10.77.0.21"], Follow.SeedWords ["base"], Follow.SeedWords ["image"], Follow.SeedWords [], Follow.SeedDirective (Aeson.toJSON (WebSpec "1"))]
    good e = case e of
        Follow.SeedWords (w : _) -> w `elem` ["web", "front"]
        _ -> False

refusedWords :: Assertion
refusedWords = do
    assertEqual "a version" (Just (SeedWeb "1.2")) (parsed ["web", "--version", "1.2"])
    forM_ [["web"], ["web", "--version", ""], ["web", "--version", "a b"], ["web", "--version", Text.replicate 41 "a"], ["front"], ["front", "--backend", "web.example"], ["front", "--backend", "10.77.0.300"], ["salt", "--version", "1"]] $ \ws ->
        assertEqual (show ws) Nothing (parsed ws)

-------------------------------------------------------------------------------

propBackends :: Property
propBackends = forAll (listOf1 address) $ \bs -> ioProperty $ do
    spec <- gen configure (SeedFront bs)
    pure $ case spec of
        FrontSpec got ->
            sort [Text.takeWhile (/= ':') w | l <- Text.lines (frontConfig got), ["server", w, _, _] <- [Text.words l]]
                === Set.toList (Set.fromList bs)
        _ -> counterexample "no front" False

dagOf :: Spec -> IO (Dag.Dag Extension)
dagOf s = do
    client <- newClient (fail "no PID 1 here")
    pure (Dag.foldDag Dag.sameRepresentative (evalDeps (run (program silent client) s)))

graph :: Assertion
graph = do
    let nodes s = (\dag -> [(e.shorthand, e.extension.notes) | e <- Map.elems (Dag.dagNodes dag)]) <$> dagOf s
        refs s = Map.keysSet . Dag.dagNodes <$> dagOf s
    one <- nodes (WebSpec "1")
    two <- nodes (WebSpec "2")
    assertEqual "its nodes" ["file-contents", "svc-web"] (sort (map fst one))
    assertEqual "what a version changes" ["file-contents", "svc-web"] (sort [s | ((s, a), (_, b)) <- zip one two, a /= b])
    refsWeb <- (,) <$> refs (WebSpec "1") <*> refs (WebSpec "2")
    assertEqual "in place, so that nothing of the old one is taken down" (fst refsWeb) (snd refsWeb)
    base <- refs (BaseSpec "web-21" "10.77.0.21")
    assertBool "the services and the network have nothing in common" (Set.null (Set.intersection base (fst refsWeb)))
    front <- nodes (FrontSpec ["10.77.0.21"])
    assertBool "a front" ("svc-front" `elem` map fst front)

-------------------------------------------------------------------------------

imageSeed :: FilePath -> ImageSeed
imageSeed dir = ImageSeed dir "/proc/self/exe" Nothing (dir </> "key.pub") 8090 5 4

publicAlone :: Assertion
publicAlone = withTempDir $ \dir -> do
    Signature.writeKeyPair (dir </> "key") =<< Signature.generateKeyPair
    public <- Text.decodeUtf8 . LByteString.toStrict <$> LByteString.readFile (dir </> "key.pub")
    Right key <- Signature.readPublicKeyFile (dir </> "key.pub")
    let files = imageFiles (Image dir "/i" "/p" (Signature.publicKeyText key) (Fleet 8090 5) 4)
    assertEqual "its files" ["/etc/salmon-fleet-machine.json", "/etc/salmon-fleet-machine.pub"] (sort (map fst files))
    forM_ files $ \(f, t) -> assertBool f (not ("\"d\"" `Text.isInfixOf` t))
    assertEqual "the key" (Aeson.decodeStrict (Text.encodeUtf8 public) :: Maybe Aeson.Value) (lookup "/etc/salmon-fleet-machine.pub" files >>= Aeson.decodeStrict . Text.encodeUtf8)
    assertEqual "the fleet" (Just (Fleet 8090 5)) (lookup "/etc/salmon-fleet-machine.json" files >>= Aeson.decodeStrict . Text.encodeUtf8)

imageRefused :: Assertion
imageRefused = withTempDir $ \dir -> do
    Signature.writeKeyPair (dir </> "key") =<< Signature.generateKeyPair
    let refused what why s = do
            r <- try (gen configure (SeedImage s))
            either (\(e :: SomeException) -> assertBool (what <> ": " <> show e) (why `isInfixOf` show e)) (const (assertFailure (what <> " was taken"))) r
    refused "a program that is not static" "is not a static program" (imageSeed dir)
    refused "a private key" "private" (imageSeed dir){seed_key = dir </> "key"}
    refused "asked all the time" "--every" (imageSeed dir){seed_every = 0}

-- | With a qemu that says what it was told.
scripted :: FilePath -> IO ()
scripted dir = do
    writeExecutable (dir </> "qemu-system-x86_64") "#!/bin/sh\nprintf '%s\\n' \"$@\"\n"
    writeExecutable (dir </> "qemu-img") "#!/bin/sh\nfor f; do :; done\necho \"$@\" > \"$f\"\n"
    writeExecutable (dir </> "start.sh") (Text.unpack startScript)

start :: FilePath -> [String] -> IO (ExitCode, [String], String)
start dir args = do
    path <- maybe "" (":" <>) <$> lookupEnv "PATH"
    (code, out, err) <- readCreateProcessWithExitCode (proc (dir </> "start.sh") args){env = Just [("PATH", dir <> path)]} ""
    pure (code, lines out, err)

propStart :: Property
propStart = withMaxSuccess 40 $ forAll ((,,,) <$> labels <*> chooseInt (2, 254) <*> elements ["", "18080"] <*> resize 3 (listOf (elements ["-monitor", "a'b", "$HOME", "`id`", "*"]))) $ \(l, n, port, extra) -> ioProperty $ withTempDir $ \dir -> do
    scripted dir
    let name = Text.unpack l <> "-" <> show n
        disk = dir </> "machines" </> (name <> ".qcow2")
        args = [Text.unpack l, show n, port] <> extra
    (code, said, err) <- start dir args
    made <- readFile disk
    _ <- length made `seq` writeFile disk "what the machine wrote"
    (_, again, _) <- start dir args
    kept <- readFile disk
    left <- listDirectory (dir </> "machines")
    kvm <- kvmUsable
    let Right who = whoAmI (Text.pack (unwords [a | a <- said, "salmon_fleet.label=" `isInfixOf` a])) [Text.takeWhileEnd (/= '=') (Text.pack a) | a <- said, "virtio-net-pci" `isPrefixOf` a]
    pure $
        counterexample (err <> unlines said) $
            code === ExitSuccess
                .&&. (who.who_label, who.who_address, Text.unpack (whoName who)) === (l, "10.77.0." <> tshow n, name)
                .&&. counterexample "the processor" (all ((`elem` said) . Text.unpack) (acceleration kvm))
                .&&. drop (length said - length extra) said === extra
                .&&. ("user,id=host" <> (if null port then "" else ",hostfwd=tcp:127.0.0.1:18080-:8080")) `elem` said
                .&&. counterexample made ("-b ../disk.img -F raw" `isInfixOf` made)
                .&&. (kept, left, again) === ("what the machine wrote", [name <> ".qcow2"], said)

startRefused :: Assertion
startRefused = withTempDir $ \dir -> do
    scripted dir
    forM_ [[], ["web"], ["web", "1"], ["web", "255"], ["web", "x"], ["web", "021"], ["web", "-2"], ["web", "1000"], ["../web", "21"], ["-web", "21"], ["Web", "21"], ["web", "21", "x"], ["web", "21", "80,x"]] $ \args -> do
        (code, said, _) <- start dir args
        assertEqual (show args) (ExitFailure 64, []) (code, said)
        doesFileExist (dir </> "machines" </> "web-21.qcow2") >>= assertEqual "no disk" False

registry :: Assertion
registry =
    findExecutable "python3" >>= \python -> case python of
        Nothing -> hPutStrLn stderr "SKIPPED: no python3 to run registry.py with"
        Just p -> withTempDir $ \dir -> do
            port <- freeTcpPort
            writeExecutable (dir </> "registry.py") (Text.unpack (registryScript (Fleet (read (Text.unpack port)) 5)))
            createDirectoryIfMissing True (dir </> "registry")
            writeFile (dir </> "registry" </> "web.json") "a document"
            manager <- newManager defaultManagerSettings
            let at path = parseRequest ("http://127.0.0.1:" <> Text.unpack port <> path)
                get path = at path >>= \r -> (\a -> (statusCode (responseStatus a), responseBody a)) <$> httpLbs r manager
                post body = at "/status" >>= \r -> statusCode . responseStatus <$> httpLbs r{method = "POST", requestBody = RequestBodyLBS body} manager
                retry n act = try act >>= either (\(e :: SomeException) -> if n <= (0 :: Int) then assertFailure (show e) else threadDelay 100000 >> retry (n - 1) act) pure
            withCreateProcess (proc p [dir </> "registry.py"]){close_fds = True} $ \_ _ _ ph -> do
                retry 100 (get "/web.json") >>= assertEqual "a document" (200, "a document")
                fst <$> get "/none.json" >>= assertEqual "none" 404
                fst <$> get "/../registry.py" >>= assertEqual "nothing beside them" 404
                post "{\"host\":\"web-21\",\"n\":1}" >>= assertEqual "taken" 204
                post "{\"host\":\"web-21\",\"n\":2}" >>= assertEqual "taken" 204
                post "{\"host\":\"../../front\"}" >>= assertEqual "taken" 204
                terminateProcess ph
                _ <- waitForProcess ph
                listDirectory (dir </> "statuses") >>= assertEqual "one each, and only here" ["front.json", "web-21.json"] . sort
                readFile (dir </> "statuses" </> "web-21.json") >>= assertEqual "the newest" "{\"host\":\"web-21\",\"n\":2}"

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
