{-# LANGUAGE ScopedTypeVariables #-}

{- | Layer 0 of "SreBox.DatabaseMachine": what a seed may say, the files and
the graph of the machine, how its disk is guarded, and how qemu is started.
The machine itself is "Test.DatabaseMachineVmSpec".
-}
module Test.DatabaseMachineSpec (tests) where

import Control.Exception (SomeException, try)
import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Options.Applicative (defaultPrefs, execParserPure, info)
import qualified Options.Applicative as Opt
import Options.Generic (parseRecord)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.QuickCheck (Gen, Property, arbitrary, chooseInt, counterexample, elements, forAll, ioProperty, listOf, oneof, resize, shuffle, sublistOf, vectorOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), evalDeps, realNoop)
import Salmon.Builtin.Nodes.SalmonInit (newClient)
import Salmon.Builtin.Nodes.SalmonInit.FromSystemd (fromConfig)
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.Configure (gen)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import SreBox.DatabaseMachine
import Test.Harness (kvmUsable, withTempDir, writeExecutable)

tests :: TestTree
tests =
    testGroup
        "a machine with a database under salmon-init (Layer 0)"
        [ testGroup
            "what is declared"
            [ testProperty "a machine's words are read back as that machine" propWords
            , testProperty "a public key of each type is taken; cut anywhere, or under another type, it is not" propKey
            , testProperty "a refused key is not said" propKeyUnsaid
            , testCase "a private key, options, two lines: refused" keyRefused
            , testCase "a private key's file is refused, and nothing of it said" privateFile
            , testProperty "a database name that is taken needs no quotes, and is not Postgres's" propName
            , testCase "what a machine cannot be" machineRefused
            , testCase "a program that is not static is refused" staticOnly
            ]
        , testGroup
            "the machine"
            [ testProperty "the version that has the data is run, whatever else is installed" propVersion
            , testProperty "only its own networks reach the database, by TLS and with a password" propHba
            , testCase "passwords are kept as pg_hba.conf asks for them" passwordKind
            , testCase "sshd takes keys and nothing else" sshdKeys
            , testProperty "both services can be run by salmon-init, whatever the version" propUnits
            , testCase "its graph: what stands on what" graph
            , testCase "its notes change with the files a service reads" notesChange
            , testCase "an empty file that is made once is made again; one with something in it stays" emptyFiles
            ]
        , testGroup
            "the disk"
            [ testCase "one that is there is never written again" diskKept
            , testCase "its boot document has the seed's words and nothing else" bootWords
            , testProperty "start.sh gives qemu the arguments of the tests" propStart
            ]
        ]

-------------------------------------------------------------------------------

kinds :: [Text]
kinds = ["ssh-ed25519", "ssh-rsa", "ecdsa-sha2-nistp256", "ecdsa-sha2-nistp384", "ecdsa-sha2-nistp521", "sk-ssh-ed25519@openssh.com", "sk-ecdsa-sha2-nistp256@openssh.com"]

field :: ByteString.ByteString -> ByteString.ByteString
field b = ByteString.pack [fromIntegral (ByteString.length b `div` d `mod` 256) | d <- [16777216, 65536, 256, 1]] <> b

data Key = Key Text ByteString.ByteString Text
    deriving (Show)

line :: Key -> Text
line (Key kind bytes comment) = Text.strip (Text.unwords [kind, Text.decodeUtf8 (Base64.encode bytes), comment])

keyOf :: Gen Key
keyOf = do
    kind <- elements kinds
    body <- (:) <$> bytesOf <*> resize 3 (listOf bytesOf)
    Key kind (field (Text.encodeUtf8 kind) <> foldMap field body) <$> elements ["", "me@here", "a comment of words"]
  where
    bytesOf = chooseInt (1, 80) >>= fmap ByteString.pack . flip vectorOf arbitrary

propKey :: Property
propKey = forAll ((,,) <$> keyOf <*> arbitrary <*> elements kinds) $ \(key@(Key kind bytes comment), at, other) ->
    let cut = ByteString.take (abs at `mod` ByteString.length bytes) bytes
        whole = ByteString.length (field (Text.encodeUtf8 kind))
     in counterexample "whole" (authorizedKeyProblem (line key) === Nothing)
            -- cut between two of its fields, it is a shorter key
            .&&. counterexample "cut" (any (== ByteString.length cut) (ends bytes) && ByteString.length cut > whole || authorizedKeyProblem (line (Key kind cut comment)) /= Nothing)
            .&&. counterexample "another type" (other == kind || authorizedKeyProblem (line (Key other bytes comment)) /= Nothing)
  where
    ends b = go 0 b
    go n b
        | ByteString.null b = [n]
        | otherwise = let l = 4 + ByteString.foldl' (\a x -> a * 256 + fromIntegral x) 0 (ByteString.take 4 b) in n : go (n + l) (ByteString.drop l b)

propKeyUnsaid :: Property
propKeyUnsaid = forAll ((,) <$> keyOf <*> elements ["-----BEGIN OPENSSH PRIVATE KEY-----", "command=\"x\" ", "\n"]) $ \(key@(Key _ bytes _), before) ->
    let said = machineProblems (ours{machine_authorized_keys = [before <> line key]})
        blob = Text.decodeUtf8 (Base64.encode bytes)
     in counterexample (show said) (length said === 1 .&&. not (any (blob `Text.isInfixOf`) said))

goodKey :: Text
goodKey = line (Key "ssh-ed25519" (field "ssh-ed25519" <> field (ByteString.replicate 32 7)) "me@here")

ours :: Machine
ours = defaultMachine{machine_authorized_keys = [goodKey]}

keyRefused :: Assertion
keyRefused = do
    assertEqual "the good one" Nothing (authorizedKeyProblem goodKey)
    forM_ ["", "ssh-ed25519", "-----BEGIN OPENSSH PRIVATE KEY-----", "no-pty " <> goodKey, goodKey <> "\n" <> goodKey, Text.replace "ssh-ed25519" "ssh-dss" goodKey, "ssh-ed25519 !!!!"] $ \k ->
        assertBool (Text.unpack k) (authorizedKeyProblem k /= Nothing)

privateFile :: Assertion
privateFile = withTempDir $ \dir -> do
    let secret = "b3BlbnNzaC1rZXktdjEAAAAA"
    writeFile (dir </> "id") ("-----BEGIN OPENSSH PRIVATE KEY-----\n" <> secret <> "\n-----END OPENSSH PRIVATE KEY-----\n")
    r <- try (gen configure (SeedImage (ImageSeed dir "/init" (Just "/prog") [dir </> "id"] 8 defaultMachine)))
    case r of
        Right _ -> assertFailure "it was taken"
        Left (e :: SomeException) -> do
            assertBool (show e) ("this is a private key" `isInfixOf` show e)
            assertBool "said" (not (secret `isInfixOf` show e))

propName :: Property
propName = forAll (Text.pack <$> oneof [resize 8 (listOf (elements "ab_z09A- \"';é")), elements ["postgres", "all", "pg_x", "app", "replication", "template1"]]) $ \n ->
    (databaseNameProblem n == Nothing)
        === ( n `notElem` ["postgres", "all", "pg_x", "replication", "template1"]
                && not ("pg_" `Text.isPrefixOf` n)
                && maybe False ((`elem` ['a' .. 'z']) . fst) (Text.uncons n)
                && Text.all (`elem` (['a' .. 'z'] <> ['0' .. '9'] <> "_")) n
            )

machineRefused :: Assertion
machineRefused = do
    assertEqual "this one can be" [] (machineProblems ours)
    forM_
        [ ("nobody", ours{machine_authorized_keys = []})
        , ("address", ours{machine_address = "10.0.2.15", machine_gateway = Nothing})
        , ("gateway", ours{machine_gateway = Just "x"})
        , ("name server", ours{machine_nameservers = ["dns.example"]})
        , ("name", ours{machine_hostname = "a b"})
        , ("name", ours{machine_hostname = "-a"})
        , ("database", ours{machine_database = "all"})
        , ("network", ours{machine_postgres_from = ["0.0.0.0"]})
        , ("network", ours{machine_postgres_from = ["all"]})
        ]
        $ \(what, m) -> assertEqual (what <> ": " <> show (machineProblems m)) 1 (length (machineProblems m))

staticOnly :: Assertion
staticOnly = withTempDir $ \dir -> do
    writeFile (dir </> "key.pub") (Text.unpack goodKey)
    r <- try (gen configure (SeedImage (ImageSeed dir "/proc/self/exe" Nothing [dir </> "key.pub"] 8 defaultMachine)))
    either (\(e :: SomeException) -> assertBool (show e) ("is not a static program" `isInfixOf` show e)) (const (assertFailure "it was taken")) r

machineOf :: Gen Machine
machineOf = do
    nets <- resize 3 (listOf cidr)
    Machine
        <$> elements ["db", "a-1", "database-machine"]
        <*> cidr
        <*> elements [Nothing, Just "10.1.2.3"]
        <*> sublistOf ["10.0.2.3", "1.1.1.1", "9.9.9.9"]
        <*> (map line <$> resize 3 (listOf keyOf))
        <*> elements ["app", "orders_2"]
        <*> pure nets
  where
    cidr = (\a b -> "10." <> Text.pack (show a) <> ".0.0/" <> Text.pack (show b)) <$> chooseInt (0, 255) <*> chooseInt (0, 32)

propWords :: Property
propWords = forAll machineOf $ \m ->
    case execParserPure defaultPrefs (info parseRecord mempty) (map Text.unpack (machineWords m)) of
        Opt.Success s -> s === SeedMachine m
        _ -> counterexample "not read" False

-------------------------------------------------------------------------------

propVersion :: Property
propVersion = forAll ((,) <$> sublistOf ["9", "15", "16", "17", "100", "common"] <*> sublistOf ["15", "17"]) $ \(installed, mine) ->
    forAll (shuffle installed) $ \again ->
        let got = chooseVersion installed mine
            numbers = [v | v <- installed, v /= "common"]
         in (chooseVersion again mine === got)
                .&&. ((got == Nothing) === null numbers)
                .&&. (maybe True (`elem` numbers) got)
                .&&. (if any (`elem` mine) numbers then maybe False (`elem` mine) got === True else got === (if "100" `elem` numbers then Just "100" else got))

propHba :: Property
propHba = forAll machineOf $ \m ->
    let ls = drop 1 (Text.lines (hbaFile m))
        db = m.machine_database
     in ls === "local all all peer" : [Text.unwords ["hostssl", db, db, c, "scram-sha-256"] | c <- m.machine_postgres_from]

sshdKeys :: Assertion
sshdKeys = do
    let said = Text.lines sshdConfig
    forM_ ["AuthenticationMethods publickey", "PasswordAuthentication no", "KbdInteractiveAuthentication no", "PermitRootLogin prohibit-password", "AllowUsers root", "HostKey " <> Text.pack hostKeyPath] $ \l ->
        assertBool (Text.unpack l) (l `elem` said)

propUnits :: Property
propUnits = forAll (Text.pack . show <$> chooseInt (9, 99)) $ \v ->
    isRight (fromConfig sshdUnit) && isRight (fromConfig (postgresUnit v)) && ("include '/etc/postgresql/" <> v <> "/machine/postgresql.conf'") `elem` Text.lines (postgresConfig v)

-- | A verifier of another kind would refuse the right password.
passwordKind :: Assertion
passwordKind = do
    assertBool "pg_hba.conf asks for scram" (all ("scram-sha-256" `Text.isSuffixOf`) (drop 2 (Text.lines (hbaFile ours))))
    assertBool "and the passwords are kept so" ("password_encryption = scram-sha-256" `elem` Text.lines (postgresConfig "17"))
    assertBool "with TLS" ("ssl = on" `elem` Text.lines (postgresConfig "17"))

dagOf :: Machine -> IO (Dag.Dag Extension)
dagOf m = do
    client <- newClient (fail "no PID 1 here")
    pure (Dag.foldDag Dag.sameRepresentative (evalDeps (run (program silent client) (MachineSpec m "17"))))

graph :: Assertion
graph = do
    dag <- dagOf ours
    let names = Map.map (.shorthand) (Dag.dagNodes dag)
        onto = Map.map (foldr (:) []) (Dag.dagDependencies dag)
        below r = let ds = foldMap id (Map.lookup r onto) in Set.unions (Set.fromList ds : map below ds)
        under name = Set.fromList [n | (r, x) <- Map.toList names, x == name, d <- Set.toList (below r), Just n <- [Map.lookup d names]]
        stands a b = assertBool (Text.unpack (a <> " on " <> b <> ", but: " <> Text.unwords (Set.toList (under a)))) (b `Set.member` under a)
    assertEqual "no conflict" 0 (length (Dag.dagConflicts dag))
    forM_ ["ssh-key", "not-an-empty-file", "kept-on-disk", "file-contents"] (stands "svc-sshd")
    forM_ ["pg-create-cluster", "secret:gen", "certificate-self-sign", "certificate-key", "not-an-empty-file", "kept-on-disk"] (stands "svc-postgres")
    forM_ ["svc-postgres", "wait-until", "secret:gen"] (stands "pg-user")
    forM_ ["pg-user", "pg-database", "wait-until"] (stands "pg-member")
    -- a lost address must not take the services down
    forM_ ["svc-sshd", "svc-postgres"] $ \s -> assertBool "not on the network" (not (any (`Set.member` under s) ["network", "net-link", "net-address"]))
    -- and one who cannot log in cannot see why the database is down
    assertBool "sshd without Postgres" (not ("pg-create-cluster" `Set.member` under "svc-sshd"))

notesChange :: Assertion
notesChange = do
    let notesOf m = (\dag -> sort [(e.shorthand, e.extension.notes) | e <- Map.elems (Dag.dagNodes dag), e.shorthand `elem` ["svc-postgres", "svc-sshd"]]) <$> dagOf m
    before <- notesOf ours
    after <- notesOf ours{machine_postgres_from = ["10.9.0.0/16"]}
    assertEqual "two services" 2 (length before)
    assertEqual "the database alone" ["svc-postgres"] [s | ((s, a), (_, b)) <- zip before after, a /= b]

emptyFiles :: Assertion
emptyFiles = withTempDir $ \dir -> do
    let path = dir </> "key"
        node = (notEmpty path).node
    ext <- act' node
    ext.check >>= assertEqual "none" "Success" . kindOf
    writeFile path ""
    ext.check >>= assertEqual "empty" "Failure" . kindOf
    ext.up
    doesFileExist path >>= assertEqual "gone" False
    writeFile path "x"
    ext.check >>= assertEqual "something" "Success" . kindOf
    ext.up
    readFile path >>= assertEqual "kept" "x"

kindOf :: CheckResult -> String
kindOf = concat . take 1 . words . show

act' :: Actions Extension -> IO Extension
act' a = case a of
    Actions x -> pure x.extension
    Actionless -> assertFailure "no node"

-------------------------------------------------------------------------------

image :: FilePath -> Image
image dir = Image dir (dir </> "init") (dir </> "prog") 8 ours

diskKept :: Assertion
diskKept = withTempDir $ \dir -> do
    writeFile (dir </> "init") "i"
    writeFile (dir </> "prog") "p"
    ext <- act' (disk (image dir) realNoop).node
    ext.check >>= assertEqual "no disk" "Failure" . kindOf
    writeFile (dir </> "disk.img") "a machine's data"
    ext.check >>= assertEqual "one of nobody's" "Failure" . kindOf
    imageInputs (image dir) >>= writeFile (dir </> "disk.img.made-from") . Text.unpack . Text.unlines
    ext.check >>= assertEqual "made from the same" "Success" . kindOf
    writeFile (dir </> "prog") "another"
    ext.check >>= assertEqual "made from another" "Failure" . kindOf
    r <- try ext.up
    assertBool "refused" (isLeft (r :: Either SomeException ()))
    assertBool "says what to do" (either (isInfixOf "move it away" . show) (const False) r)
    ext.down
    readFile (dir </> "disk.img") >>= assertEqual "untouched" "a machine's data"

bootWords :: Assertion
bootWords = assertEqual "the document" (Just (Aeson.object ["salmon" Aeson..= (1 :: Int), "id" Aeson..= ("database-machine" :: Text), "seeds" Aeson..= [Aeson.object ["seed" Aeson..= machineWords ours]]])) (Aeson.decodeStrict (Text.encodeUtf8 (bootDocument ours)))

-- | With a qemu that says what it was told.
propStart :: Property
propStart = forAll ((,) <$> chooseInt (1, 65535) <*> resize 3 (listOf (elements ["quiet", "a'b", "$HOME", "x=\"1 2\"", "`id`", "*"]))) $ \(port, extra) -> ioProperty $ withTempDir $ \dir -> do
    let start = defaultStart{start_ssh_port = port, start_kernel_args = extra}
    writeExecutable (dir </> "qemu-system-x86_64") "#!/bin/sh\nprintf '%s\\n' \"$@\"\n"
    writeExecutable (dir </> "start.sh") (Text.unpack (startScript start))
    kvm <- kvmUsable
    path <- maybe "" (":" <>) <$> lookupEnv "PATH"
    (code, out, err) <- readCreateProcessWithExitCode (proc (dir </> "start.sh") []){env = Just [("PATH", dir <> path)]} ""
    pure (counterexample err (code === ExitSuccess .&&. map Text.pack (lines out) === acceleration kvm <> startArgs start))
