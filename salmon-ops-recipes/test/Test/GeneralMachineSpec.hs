{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The general machine ("SreBox.SmallMachine.Keeper" and what it stands on)
without a machine: declarations, which version runs, the store and its power
cuts, sealing, and the keeper over a stand-in for PID 1 and its runner. The
boots are "Test.GeneralMachineVmSpec".
-}
module Test.GeneralMachineSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (AsyncCancelled (..), withAsync)
import Control.Exception (SomeException, finally, throwIO, try)
import Control.Monad (forM_, forever, when)
import Data.Aeson (Value (..), toJSON)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.Function ((&))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import GHC.Clock (getMonotonicTime)
import qualified Network.HTTP.Client as HTTP
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, removePathForcibly)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import qualified System.Posix.Files as Posix
import Test.QuickCheck (Gen, Property, chooseInt, conjoin, counterexample, elements, forAll, ioProperty, listOf, listOf1, oneof, property, sublistOf, vectorOf, withMaxSuccess, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import Salmon.Actions.Serve.StatusSink (MachineStatus (..))
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Actions (Act (..))
import SreBox.MinimalImage
import SreBox.SmallMachine (Spec (..), guardArguments, serveArguments)
import SreBox.SmallMachine.Keeper hiding (machineStatus)
import qualified SreBox.SmallMachine.Keeper as Keeper
import SreBox.SmallMachine.Programs
import SreBox.SmallMachine.Publish
import SreBox.SmallMachine.Sealed
import SreBox.SmallMachine.Store
import Test.GeneralMachine
import Test.Harness (runUp, withTempDir)

tests :: TestTree
tests =
    testGroup
        "general machine: declarations, versions, store, keeper (Layer 0)"
        [ testGroup
            "the declaration"
            [ testProperty "a program survives JSON, and is a directive of this role" propProgramJson
            , testProperty "programs that fit are taken; one that does not has the document refused" propDeclaration
            , testCase "what is refused, each for its reason" refusals
            , testProperty "every change of a program is another version" propIdentity
            ]
        , testGroup
            "which version runs"
            [ testProperty "a version that fails leaves the good one, whatever happens" propGoodStays
            , testProperty "what is declared runs, unless it was refused and there is another" propDeclaredRuns
            , testProperty "the files of what runs are never swept" propInUse
            ]
        , testGroup
            "the store"
            [ testProperty "a slot is read as it was written; changed or cut, not at all" propSlot
            , testProperty "a free place is inside, and overlaps nothing" propFreePlace
            , testProperty "a power cut at any write leaves one of the two states whole" propPowerCut
            , testCase "a disk that is no store is not taken, a file that is there not overwritten" notAStore
            , testCase "a store that is too small says so and keeps what it had" storeFull
            ]
        , testGroup
            "sealing"
            [ testCase "written, then read-only, then looked at, then opened for running" sealOrder
            , testCase "what is not as declared is never opened, and nothing of it stays" sealRefuses
            , testCase "the mounts are read" mountsRead
            ]
        , testGroup
            "the keeper"
            [ testCase "two programs; one is updated, the other is not touched" keepsTheOther
            , testCase "one that is never healthy, or ends, goes back to the one before" goesBack
            , testCase "with none to go back to it is tried again, and another version ends that" againWithout
            , testCase "a wrong digest, a file too long, a file that is missing: what runs goes on" badFiles
            , testCase "bad signature, older, too large: refused whole, and the status says why" refusedDocuments
            , testCase "the registry away: from what was kept, checked again" registryAway
            , testCase "a store that was tampered with is not believed" tamperedStore
            , testCase "a program that is removed is stopped and forgotten" removed
            , testCase "being told to stop while it keeps something is no failure to keep it" stopsWhileKeeping
            , testCase "a runner from before this process: the same version goes on, another is stopped" takenOver
            ]
        , testCase "publishing: files by digest, then a declaration a machine takes" publishes
        , testCase "the guide's program is one, and it starts the machine with these arguments" guide
        , testCase "a machine disk says whom to follow, by address and by key" following
        , testCase "the general image has no program, no boot document, and a kernel of its own" generalImageFiles
        ]

-------------------------------------------------------------------------------
-- Declarations

at0 :: UTCTime
at0 = posixSecondsToUTCTime 1790000000

roomy :: Limits
roomy = Limits (1024 * 1024) (1024 * 1024 * 1024)

genProgram :: Int -> Gen Program
genProgram n = do
    names <- nub <$> listOf (vectorOf 3 (elements "abc"))
    others <- mapM (\x -> file ("/job/data/" <> x)) names
    main' <- file "/job/run"
    let name = "p" <> Text.pack (show n)
    version <- Text.pack <$> listOf1 (elements "0123456789.")
    Program (Text.take 20 version) (main'{pfile_executable = True} : others) (aProgram name n ["/job/run", "x"]) <$> elements [[], ["token"], ["a", "b"]] <*> chooseInt (100, 600000)
  where
    file p = ProgramFile p <$> (Text.pack <$> vectorOf 64 (elements "0123456789abcdef")) <*> chooseInt (0, 5000) <*> elements [True, False]

document :: [Program] -> Follow.Document
document ps = Follow.Document "x" [Follow.SeedDirective (toJSON p) | p <- ps] (Just at0)

propProgramJson :: Property
propProgramJson = forAll (genProgram 1) $ \p ->
    conjoin
        [ programProblems p === []
        , Aeson.eitherDecode (Aeson.encode p) === Right p
        , Aeson.eitherDecode (Aeson.encode p) === Right (DeclaredSpec p)
        , Aeson.encode (DeclaredSpec p) === Aeson.encode p
        ]

propDeclaration :: Property
propDeclaration = forAll (chooseInt (0, 5) >>= \n -> mapM genProgram [1 .. n]) $ \ps ->
    let size = sum (map programSize ps)
        memory = 32 * 1024 * 1024 * length ps + 2 * size
     in conjoin
            [ declaration (Limits size memory) (document ps) === Right ps
            , property (size == 0 || isLeft (declaration (Limits (size - 1) memory) (document ps)))
            , property (memory == 0 || isLeft (declaration (Limits size (memory - 1)) (document ps)))
            , property (isLeft (declaration roomy (document ps){Follow.docPublished = Nothing}))
            , property (isLeft (declaration roomy (document ps){Follow.docSeeds = Follow.SeedWords ["network"] : (document ps).docSeeds}))
            , property (null ps || isLeft (declaration roomy (document (take 1 ps <> ps))))
            ]

one' :: Program
one' = Program "1" [ProgramFile "/job/run" (Text.replicate 64 "a") 10 True] (aProgram "one" 1 ["/job/run"]) [] 1000

refusals :: Assertion
refusals = do
    assertEqual "it is one" (Right [one']) (declaration roomy (document [one']))
    let two = one'{program_run = aProgram "two" 2 ["/job/run"]}
        run f p = p{program_run = f p.program_run}
        job f = run (\s -> s{image_job = f s.image_job})
        file f p = p{program_files = map f p.program_files}
    forM_
        [ ("a name twice", "named one", [one', job (\j -> j{job_uid = 10009, job_port = Nothing, job_health = Nothing}) one'])
        , ("a user twice", "the user 10001", [one', job (\j -> j{job_uid = 10001}) two])
        , ("a port twice", "the port 8081", [one', job (\j -> j{job_port = Just 8081}) two])
        , ("a name of PID 1's", "slot", [run (\s -> s{image_name = "supervisor"}) one'])
        , ("root", "uid", [job (\j -> j{job_uid = 0}) one'])
        , ("a port the kernel hands out", "port", [job (\j -> j{job_port = Just 40000}) one'])
        , ("a file elsewhere", "below /job", [file (\f -> f{pfile_path = "/sbin/x"}) one'])
        , ("a file above", "not a plain", [file (\f -> f{pfile_path = "/job/../sbin/x"}) one'])
        , ("a file for all", "below /job", [one'{program_files = ProgramFile "/etc/localtime" (Text.replicate 64 "a") 1 False : one'.program_files}])
        , ("a digest that is a path", "64 lowercase", [file (\f -> f{pfile_sha256 = "../x"}) one'])
        , ("a program that cannot be run", "cannot be run", [file (\f -> f{pfile_executable = False}) one'])
        , ("a file twice", "two files", [one'{program_files = one'.program_files <> one'.program_files}])
        , ("a file that is a directory too", "a file and a directory", [one'{program_files = ProgramFile "/job/run/x" (Text.replicate 64 "a") 1 False : one'.program_files}])
        , ("a sink", "sink", [run (\s -> s{image_status = Status 1000 (Just (Sink "10.0.0.1" 80 "/"))}) one'])
        , ("a secret elsewhere", "not a name", [one'{program_secrets = ["../x"]}])
        , ("no patience", "healthy_within_ms", [one'{program_healthy_within_ms = 0}])
        ]
        $ \(what, why, ps) -> case declaration roomy (document ps) of
            Left whys -> assertBool (what <> ": " <> show whys) (any (why `Text.isInfixOf`) whys)
            Right _ -> assertFailure (what <> " is taken")
    let unknown = case toJSON one' of
            Object o -> Object (KeyMap.insert "priority" (Number 1) o)
            v -> v
    assertBool "an unknown field" (isLeft (declaration roomy (document []){Follow.docSeeds = [Follow.SeedDirective unknown]}))

propIdentity :: Property
propIdentity = forAll ((,) <$> genProgram 1 <*> genProgram 1) $ \(a, b) ->
    (programId a == programId b) === (a == b) .&&. Text.length (programId a) === 64

-------------------------------------------------------------------------------
-- Versions

data Step = Declared Text | Ended Outcome
    deriving (Show)

genSteps :: Gen [Step]
genSteps = listOf (oneof [Declared <$> elements ["a", "b", "c"], pure (Ended Well), pure (Ended (NotWell "why"))])

-- | The states a machine goes through: what is ready, what is remembered.
states :: [Step] -> [(Maybe Text, Kept)]
states = scanl step (Nothing, Kept Nothing Nothing)
  where
    step (ready, k) s = case s of
        Declared w -> (Just w, k)
        Ended outcome -> (ready, maybe k (\(mode, i) -> after mode (i, i) outcome k) (choose ready k))

propGoodStays :: Property
propGoodStays = forAll genSteps $ \steps ->
    let ss = states steps
     in conjoin
            [ counterexample (show (s, k, k')) $ case (s, choose ready k) of
                (Ended (NotWell _), _) -> k'.kept_good === k.kept_good
                (Ended Well, Just (_, i)) -> k'.kept_good === Just i
                _ -> k' === k
            | (s, (ready, k), (_, k')) <- zip3 steps ss (drop 1 ss)
            ]

propDeclaredRuns :: Property
propDeclaredRuns = forAll genSteps $ \steps ->
    conjoin
        [ case (ready, choose ready k) of
            (Nothing, c) -> c === fmap ((,) Settled) k.kept_good
            (Just w, Just (mode, i))
                | i == w -> (mode == Settled) === (k.kept_good == Just w)
                | otherwise -> (Just i, mode, fmap (.refusal_id) k.kept_refused) === (k.kept_good, Settled, Just w)
            (Just _, Nothing) -> counterexample "nothing runs" False
        | (ready, k) <- states steps
        ]

propInUse :: Property
propInUse = forAll genSteps $ \steps ->
    conjoin [maybe (property True) (\(_, i) -> property (i `elem` inUse ready k)) (choose ready k) | (ready, k) <- states steps]

-------------------------------------------------------------------------------
-- The store

propSlot :: Property
propSlot = forAll ((,,) <$> chooseInt (0, 1000000) <*> (ByteString.pack <$> listOf (elements [0 .. 255])) <*> chooseInt (0, 100000)) $ \(g, bytes, at) ->
    let slot = fromMaybe "" (encodeSlot g bytes)
        n = at `mod` ByteString.length slot
        changed = ByteString.take n slot <> ByteString.singleton (ByteString.index slot n + 1) <> ByteString.drop (n + 1) slot
     in conjoin
            [ decodeSlot (slot <> "what was there before") === Just (g, bytes)
            , decodeSlot changed === Nothing
            , decodeSlot (ByteString.take n slot) === Nothing
            , encodeSlot g (ByteString.replicate slotBytes 0) === Nothing
            ]

propFreePlace :: Property
propFreePlace = forAll (listOf (chooseInt (0, 20000))) $ \sizes ->
    let total = dataOffset + 49 * 4096
        place es n = maybe es (\o -> Extent (Text.pack (show (length es))) o n : es) (freePlace total es n)
        es' = foldl place [] sizes
        apart a b = a.extent_offset + a.extent_size <= b.extent_offset || b.extent_offset + b.extent_size <= a.extent_offset
     in conjoin
            [ property (and [e.extent_offset >= dataOffset && e.extent_offset + e.extent_size <= total && e.extent_offset `mod` 4096 == 0 | e <- es'])
            , property (and [apart a b | a <- es', b <- es', a.extent_sha256 /= b.extent_sha256])
            , freePlace total [] (total - dataOffset) === Just dataOffset
            , freePlace total [] (total - dataOffset + 1) === Nothing
            ]

withStore :: Int -> (FilePath -> Store -> IO a) -> IO a
withStore size act = withTempDir $ \dir -> do
    formatStore (dir </> "store.img") size
    store <- openStore (dir </> "store.img") >>= maybe (assertFailure "no store") pure
    act dir store

{- | Saves one set of files after another. Then the disk as it was before the
last save, with any prefix of the changed sectors of that save written: the
store is as before, or as after, and each file it names is whole.
-}
propPowerCut :: Property
propPowerCut = withMaxSuccess 30 . forAll ((,) <$> vectorOf 4 (sublistOf [1 .. 6 :: Int]) <*> oneof [chooseInt (0, 12), chooseInt (13, 1000)]) $ \(sets, cut) -> ioProperty . withStore (dataOffset + 60 * 4096) $ \dir store -> do
    let content n = C8.replicate (n * 3000) (C8.head (C8.pack (show n)))
        digest n = "d" <> Text.pack (show n)
        path n = dir </> show n
        -- an index of several sectors, so that it can be torn too
        memory k = Memory (Just (Text.replicate 3000 (Text.pack (show k)))) [] Map.empty
        put (k, set) = save store (memory k) (map digest set) [(digest n, n * 3000, path n) | n <- set]
        image = dir </> "store.img"
        whole i = and <$> mapM (\e -> do
            got <- newIORef []
            readExtent store e (\b -> modifyIORef' got (b :))
            bytes <- ByteString.concat . reverse <$> readIORef got
            pure (bytes == content (read (drop 1 (Text.unpack e.extent_sha256))))) i.index_files
    forM_ [1 .. 6] $ \n -> ByteString.writeFile (path n) (content n)
    let steps = zip [1 :: Int ..] sets
    saved <- mapM put (init steps)
    before <- ByteString.readFile image
    lastSaved <- put (last steps)
    after' <- ByteString.readFile image
    let blocks b = [ByteString.take 512 (ByteString.drop o b) | o <- [0, 512 .. ByteString.length b - 1]]
        differing = [n | (n, x, y) <- zip3 [0 :: Int ..] (blocks before) (blocks after'), x /= y]
        -- files first, then the index, as 'save' waits for the disk in between
        inOrder = filter (>= dataOffset `div` 512) differing <> filter (< dataOffset `div` 512) differing
        -- often while the index is written, which is last
        reached = take (if cut < 13 then length inOrder - cut else cut `mod` (length inOrder + 1)) inOrder
        torn = ByteString.concat [if n `elem` reached then y else x | (n, x, y) <- zip3 [0 ..] (blocks before) (blocks after')]
    ByteString.writeFile image torn
    index <- readIndex store
    good <- maybe (pure False) whole index
    let k = Text.take 1 <$> (index >>= (.memory_current) . (.index_memory))
    pure $
        counterexample (show (saved, lastSaved, k, length reached, length inOrder)) $
            conjoin [property (all (== Right ()) (lastSaved : saved)), property (k `elem` [Just "3", Just "4"]), property good, property (length reached /= length inOrder || k == Just "4")]

notAStore :: Assertion
notAStore = withTempDir $ \dir -> do
    let other = dir </> "other.img"
    ByteString.writeFile other (ByteString.replicate (4 * 1024 * 1024) 0)
    openStore other >>= assertBool "zeros" . maybe True (const False)
    r <- try (formatStore other (8 * 1024 * 1024))
    assertBool "left alone" (either (\(_ :: SomeException) -> True) (const False) r)
    ByteString.readFile other >>= assertEqual "as it was" (ByteString.replicate (4 * 1024 * 1024) 0)

storeFull :: Assertion
storeFull = withStore (dataOffset + 8192) $ \dir store -> do
    ByteString.writeFile (dir </> "small") (ByteString.replicate 4096 1)
    ByteString.writeFile (dir </> "large") (ByteString.replicate 9000 1)
    save store noMemory [] [("small", 4096, dir </> "small")] >>= assertEqual "fits" (Right ())
    r <- save store (Memory (Just "x") [] Map.empty) ["small"] [("large", 9000, dir </> "large")]
    assertBool "does not" (isLeft r)
    readIndex store >>= assertEqual "what it had" (Just ["small"]) . fmap (map (.extent_sha256) . (.index_files))

-------------------------------------------------------------------------------
-- Sealing

-- | Directories in place of mounts; what was done to them, newest first.
pretended :: IO (Mounts, IORef [String])
pretended = do
    done <- newIORef []
    hows <- newIORef Map.empty
    let step what at how = do
            atomicModifyIORef' done (\d -> (what : d, ()))
            atomicModifyIORef' hows (\m -> (maybe (Map.delete at) (Map.insert at) how m, ()))
    pure
        ( Mounts
            { mountOpen = \at _ _ -> step "open" at (Just Open)
            , mountReadOnly = \at -> step "read-only" at (Just (ReadOnly False))
            , mountRunnable = \at -> step "runnable" at (Just (ReadOnly True))
            , mountGone = \at -> step "gone" at Nothing
            , mountHow = \at -> Map.findWithDefault NotMounted at <$> readIORef hows
            }
        , done
        )

hello :: Wanted
hello = Wanted "sub/hello" "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824" 5 True

sealOrder :: Assertion
sealOrder = withTempDir $ \dir -> do
    (m, done) <- pretended
    let at = dir </> "x"
        write w path = do
            assertEqual "what" hello w
            modifyIORef' done ("write" :)
            ByteString.writeFile path "hello"
    sealed m at [hello] write
    readIORef done >>= assertEqual "the order" ["open", "write", "read-only", "runnable"] . reverse
    mode <- Posix.fileMode <$> Posix.getFileStatus (at </> "sub/hello")
    assertEqual "nobody writes it" 0o555 (mode `mod` 0o1000)
    sealed m at [hello] (\_ _ -> assertFailure "written again")
    -- one that was changed after all is made anew
    Posix.setFileMode (at </> "sub/hello") 0o644
    ByteString.writeFile (at </> "sub/hello") "hullo"
    sealed m at [hello] (\_ p -> ByteString.writeFile p "hello")
    sealProblem at [hello] >>= assertEqual "well again" Nothing

sealRefuses :: Assertion
sealRefuses = forM_ cases $ \(what, why, write, late) -> withTempDir $ \dir -> do
    (m0, done) <- pretended
    let at = dir </> "x"
        -- somebody writes in the last moment before it is read-only
        m = m0{mountReadOnly = \p -> late at >> m0.mountReadOnly p}
    r <- try (sealed m at [hello] (\_ p -> write p))
    case r of
        Left (e :: SomeException) -> assertBool (what <> ": " <> show e) (why `Text.isInfixOf` Text.pack (show e))
        Right () -> assertFailure (what <> " is taken")
    readIORef done >>= assertBool (what <> " could be run") . notElem "runnable"
    doesDirectoryExist at >>= assertBool (what <> " stays") . not
  where
    nothing _ = pure ()
    cases =
        [ ("other bytes", "its sha256 is", (`ByteString.writeFile` "hullo"), nothing)
        , ("too short", "4 bytes", (`ByteString.writeFile` "hell"), nothing)
        , ("no file", "", nothing, nothing)
        , ("another file beside it", "other files", (`ByteString.writeFile` "hello"), \at -> ByteString.writeFile (at </> "more") "x")
        , ("changed after it was written", "its sha256 is", (`ByteString.writeFile` "hello"), \at -> Posix.setFileMode (at </> "sub/hello") 0o644 >> ByteString.writeFile (at </> "sub/hello") "hullo")
        , ("a link in its place", "is not a file", \p -> Posix.createSymbolicLink "/bin/true" p, nothing)
        ]

mountsRead :: Assertion
mountsRead = do
    let line' own all' = "41 40 0:21 / /p/a " <> own <> " - tmpfs tmpfs " <> all' <> "\n"
    forM_
        [ (NotMounted, "")
        , (Open, line' "rw,nosuid,nodev,noexec" "rw,size=4k")
        , (Open, line' "ro,nosuid,nodev" "rw,size=4k")
        , (Open, line' "rw,nosuid,nodev" "ro,size=4k")
        , (ReadOnly False, line' "ro,nosuid,nodev,noexec" "ro,size=4k")
        , (ReadOnly True, line' "ro,nosuid,nodev" "ro,size=4k")
        , (ReadOnly True, line' "rw" "rw" <> line' "ro" "ro,size=4k")
        ]
        $ \(how, text) -> assertEqual (Text.unpack text) how (mountedHow "/p/a" text)
    assertEqual "another place" NotMounted (mountedHow "/p" (line' "ro" "ro"))

-------------------------------------------------------------------------------
-- The keeper

data Lab = Lab
    { lab_dir :: FilePath
    , lab_files :: Files
    , lab_env :: Env
    , lab_log :: IORef [Text]
    -- ^ what the stand-in for the runner did, newest first
    , lab_take :: Follow.Document -> IO (Either Text ByteString.ByteString)
    , lab_key :: Signature.PrivateKey
    , lab_look :: Text -> IO (Either Text Follow.Document)
    , lab_places :: Places
    , lab_mounts :: Mounts
    , lab_store :: Maybe Store
    }

label :: Follow.Label
label = either (error . Text.unpack) id (Follow.mkLabel "web")

{- | A program's version says how it does: @good@, @ends@ or @never@ healthy.
What holds it writes its status as the runner does.
-}
standInRunner :: FilePath -> IORef [Text] -> Runner
standInRunner statuses done =
    Runner
        { runner_run = \p _ dir -> do
            note ("start " <> what p)
            there <- doesFileExist (dir </> "run")
            when (not there) (note "no file")
            let status health end = LByteString.writeFile (statuses </> Text.unpack (programName p)) (Aeson.encode (Aeson.object ["version" Aeson..= programId p, "status" Aeson..= Aeson.object ["job" Aeson..= Aeson.object ["health" Aeson..= (health :: Text), "last_end" Aeson..= (end :: Maybe Text)]]]))
            status "unknown" Nothing
            if "ends" `Text.isInfixOf` p.program_version
                then status "unknown" (Just "status 3") >> pure (ExitFailure 3)
                else do
                    when ("good" `Text.isInfixOf` p.program_version) (threadDelay 50000 >> status "good" Nothing)
                    forever (threadDelay 1000000) `finally` note ("end " <> what p)
        , runner_stop = \n -> note ("stop " <> n)
        , runner_running = const (pure False)
        , runner_forget = \n -> note ("forget " <> n)
        }
  where
    note t = atomicModifyIORef' done (\d -> (t : d, ()))
    what p = programName p <> " " <> p.program_version

withLab :: Bool -> (Lab -> IO a) -> IO a
withLab stored act = withTempDir $ \dir -> do
    let registry = dir </> "registry"
    createDirectoryIfMissing True (registry </> "programs")
    createDirectoryIfMissing True (dir </> "statuses")
    servingFiles registry $ \files -> do
        key <- Signature.generateKeyPair
        done <- newIORef []
        manager <- HTTP.newManager HTTP.defaultManagerSettings
        store <- if stored then formatStore (dir </> "store.img") (dataOffset + 1024 * 1024) >> openStore (dir </> "store.img") else pure Nothing
        (mounts, _) <- pretended
        let places = Places (dir </> "programs") (dir </> "own") (\n -> dir </> "statuses" </> Text.unpack n)
            inner = Signature.signedVerifier Signature.RefuseUnlabelled [Signature.trustsAnyLabel (Signature.publicKey key)]
            look t = pure (Signature.verifyEnvelopeFor Signature.RefuseUnlabelled [Signature.trustsAnyLabel (Signature.publicKey key)] label (LByteString.fromStrict (Text.encodeUtf8 t)) >>= either (Left . Text.pack) Right . Aeson.eitherDecode)
        env <- newEnv ("http://127.0.0.1:" <> tshow files.files_port) roomy places mounts (standInRunner (dir </> "statuses") done) manager store noMemory look
        let env' = env{env_retry_ms = 50}
            take' d = do
                signed <- either (assertFailure . Text.unpack) pure =<< Signature.signDocumentFor key (Just label) (Aeson.encode d)
                fmap LByteString.toStrict <$> verifier env' inner label (Follow.digestOf signed) signed
        act (Lab dir files env' done take' key look places mounts store)

-- | A version of a program, whose file is put into the registry.
version :: Lab -> Text -> Int -> Text -> IO Program
version lab name n v = do
    let bytes = Text.encodeUtf8 (name <> " " <> v)
    digest <- put lab bytes
    pure (Program v [ProgramFile "/job/run" digest (ByteString.length bytes) True] (aProgram name n ["/job/run"]) [] 400)

put :: Lab -> ByteString.ByteString -> IO Text
put lab bytes = do
    let from = lab.lab_dir </> "from"
    ByteString.writeFile from bytes
    p <- either (assertFailure . show) pure =<< publication (lab.lab_dir </> "elsewhere") "x" "/no/key" "x" at0 [Source "1" [SourceFile "/job/run" from True] (aProgram "x" 1 ["/job/run"]) [] 1000]
    let digest = head (map fst p.pub_files)
    ByteString.writeFile (lab.lab_dir </> "registry" </> "programs" </> Text.unpack digest) bytes
    pure digest

nodes :: Op -> [Extension]
nodes = map (.extension) . Map.elems . Dag.dagNodes . Dag.foldDag Dag.sameRepresentative . evalDeps

node :: Text -> Env -> Program -> Extension
node what env p = case [e | e <- nodes (programOp env p), what `Text.isInfixOf` e.help] of
    e : _ -> e
    [] -> error ("no node: " <> Text.unpack what)

-- | As a pass does: the files' node.
bring :: Lab -> Program -> IO (Either Text ())
bring lab p = either (\(e :: SomeException) -> Left (tshow e)) Right <$> try (node "has the files" lab.lab_env p).up

-- | As the loop does with a managed node.
keeping :: Lab -> Program -> IO a -> IO a
keeping lab p act = case (node "keeps the program" lab.lab_env p).managed of
    Just run' -> withAsync (run' (const (pure ()))) (const act)
    Nothing -> assertFailure "it is not managed"

status' :: Lab -> IO Value
status' lab = Keeper.machineStatus lab.lab_env & \m -> m.machineStatus

at' :: [Text] -> Value -> Value
at' [] v = v
at' (k : ks) (Object o) = at' ks (fromMaybe Null (KeyMap.lookup (Key.fromText k) o))
at' (k : ks) (Array a) = case [v | v <- toList a, at' ["name"] v == String k] of
    v : _ -> at' ks v
    [] -> Null
at' _ _ = Null

-- | Until the program's status is so.
becomes :: Lab -> [Text] -> (Value -> Bool) -> IO ()
becomes lab path ok = getMonotonicTime >>= go
  where
    go begun = do
        v <- status' lab
        now <- getMonotonicTime
        if ok (at' path v)
            then pure ()
            else if now - begun > 10 then done >>= \d -> assertFailure ("not so: " <> show path <> ": " <> show v <> show d) else threadDelay 10000 >> go begun
    done = reverse <$> readIORef lab.lab_log

runs :: Lab -> Text -> Text -> IO ()
runs lab name v = do
    becomes lab ["programs", name, "running", "version"] (== String v)
    becomes lab ["programs", name, "job", "health"] (== String "good")

took :: Lab -> [Program] -> Double -> Assertion
took lab ps later = lab.lab_take (document ps){Follow.docPublished = Just (addUTCTime (realToFrac later) at0)} >>= either (assertFailure . Text.unpack) (const (pure ()))

keepsTheOther :: Assertion
keepsTheOther = withLab False $ \lab -> do
    a1 <- version lab "a" 1 "good1"
    a2 <- version lab "a" 1 "good2"
    b <- version lab "b" 2 "good"
    took lab [a1, b] 0
    keeping lab a1 . keeping lab b $ do
        mapM_ (\p -> bring lab p >>= assertEqual "fetched" (Right ())) [a1, b]
        runs lab "a" "good1"
        runs lab "b" "good"
        assertEqual "the keeper's node does not change" (keeper a1) (keeper a2)
        took lab [a2, b] 1
        bring lab a2 >>= assertEqual "fetched" (Right ())
        runs lab "a" "good2"
        (node "has the files" lab.lab_env a2).check >>= assertEqual "there" Success
        (node "has the files" lab.lab_env a1).check >>= assertBool "the old one is not" . (/= Success)
        done <- readIORef lab.lab_log
        assertEqual "b was started once and never ended" ["start b good"] (filter ("b " `Text.isInfixOf`) done)
        assertEqual "a: one after the other" ["start a good1", "end a good1", "start a good2"] (filter (" a " `Text.isInfixOf`) (reverse done))
        until' "the old version's files go" (not <$> doesDirectoryExist (dirOf lab a1))
  where
    keeper p = let e = node "keeps the program" undefinedEnv p in (e.help, e.notes, e.ref)
    undefinedEnv = error "the text needs no machine"

dirOf :: Lab -> Program -> FilePath
dirOf lab p = lab.lab_places.place_programs </> Text.unpack (programName p) </> Text.unpack (Text.take 32 (programId p))

until' :: String -> IO Bool -> IO ()
until' what ok = go (500 :: Int)
  where
    go 0 = assertFailure ("not so: " <> what)
    go n = ok >>= \yes -> if yes then pure () else threadDelay 10000 >> go (n - 1)

goesBack :: Assertion
goesBack = withLab False $ \lab -> do
    good <- version lab "a" 1 "good"
    took lab [good] 0
    keeping lab good $ do
        _ <- bring lab good
        runs lab "a" "good"
        forM_ (zip [1 ..] [("never", "not healthy within 400 ms"), ("ends", "it ended: status 3")]) $ \(n, (v, why)) -> do
            bad <- version lab "a" 1 v
            took lab [bad] n
            bring lab bad >>= assertEqual "its files are fine" (Right ())
            becomes lab ["programs", "a", "refused", "why"] (== String why)
            runs lab "a" "good"
            becomes lab ["programs", "a", "wanted", "version"] (== String v)
        threadDelay 300000
        done <- reverse <$> readIORef lab.lab_log
        assertEqual "each was tried once" ["start a good", "end a good", "start a never", "end a never", "start a good", "end a good", "start a ends", "start a good"] done

againWithout :: Assertion
againWithout = withLab False $ \lab -> do
    bad <- version lab "a" 1 "ends"
    took lab [bad] 0
    keeping lab bad $ do
        _ <- bring lab bad
        until' "it is tried again" ((>= 3) . length . filter (== "start a ends") <$> readIORef lab.lab_log)
        becomes lab ["programs", "a", "refused", "why"] (== String "it ended: status 3")
        good <- version lab "a" 1 "good"
        took lab [good] 1
        _ <- bring lab good
        runs lab "a" "good"
        becomes lab ["programs", "a", "refused"] (== Null)

badFiles :: Assertion
badFiles = withLab False $ \lab -> do
    good <- version lab "a" 1 "good"
    took lab [good] 0
    keeping lab good $ do
        _ <- bring lab good
        runs lab "a" "good"
        next <- version lab "a" 1 "good2"
        let f = head next.program_files
            blob = lab.lab_dir </> "registry" </> "programs" </> Text.unpack f.pfile_sha256
            original = Text.encodeUtf8 "a good2"
        forM_ [("other bytes", Just "a evil2", "its sha256 is"), ("longer", Just "a good2 and more", "is longer than the 7 bytes"), ("shorter", Just "a", "1 bytes, and 7"), ("missing", Nothing, "answered 404")] $ \(what, bytes, why) -> do
            maybe (removePathForcibly blob) (ByteString.writeFile blob) bytes
            took lab [next] 1
            r <- bring lab next
            assertBool (what <> ": " <> show r) (either (why `Text.isInfixOf`) (const False) r)
            becomes lab ["programs", "a", "problem"] (\v -> case v of String t -> why `Text.isInfixOf` t; _ -> False)
            runs lab "a" "good"
        readIORef lab.lab_log >>= assertEqual "nothing else was ever started" ["start a good"]
        ByteString.writeFile blob original
        bring lab next >>= assertEqual "and then it is right" (Right ())
        runs lab "a" "good2"
        becomes lab ["programs", "a", "problem"] (== Null)

refusedDocuments :: Assertion
refusedDocuments = withLab False $ \lab -> do
    p <- version lab "a" 1 "good"
    took lab [p] 10
    let refused why = becomes lab ["refused_declaration", "why"] (\v -> case v of String t -> why `Text.isInfixOf` t; _ -> False)
        inForce = becomes lab ["programs", "a", "wanted", "version"] (== String "good")
    q <- version lab "a" 1 "good2"
    -- another's key
    other <- Signature.generateKeyPair
    signed <- either (assertFailure . Text.unpack) pure =<< Signature.signDocumentFor other (Just label) (Aeson.encode (document [q]))
    let mine = Signature.signedVerifier Signature.RefuseUnlabelled [Signature.trustsAnyLabel (Signature.publicKey lab.lab_key)]
    verifier lab.lab_env mine label (Follow.digestOf signed) signed >>= assertBool "another key" . isLeft
    status' lab >>= assertBool "a reason" . (/= Null) . at' ["refused_declaration", "why"]
    inForce
    lab.lab_take (document [q]){Follow.docPublished = Just at0} >>= assertBool "older" . isLeft
    refused "older than the declaration in force"
    inForce
    lab.lab_take (document [q{program_files = map (\f -> f{pfile_size = 2000000}) q.program_files}]){Follow.docPublished = Just (addUTCTime 20 at0)} >>= assertBool "too large" . isLeft
    refused "too large"
    inForce
    took lab [q] 20
    becomes lab ["refused_declaration"] (== Null)
    becomes lab ["programs", "a", "wanted", "version"] (== String "good2")

-- | Another process on the same machine, or the machine after a restart.
restarted :: Lab -> Memory -> IO Lab
restarted lab memory = do
    (mounts, _) <- pretended
    removePathForcibly (lab.lab_dir </> "programs")
    done <- newIORef []
    let e = lab.lab_env
    env <- newEnv e.env_registry e.env_limits lab.lab_places mounts (standInRunner (lab.lab_dir </> "statuses") done) e.env_manager lab.lab_store memory lab.lab_look
    pure lab{lab_env = env{env_retry_ms = 50}, lab_log = done, lab_mounts = mounts}

fromStore :: Lab -> IO Memory
fromStore lab = maybe (assertFailure "no index") (pure . (.index_memory)) =<< maybe (pure Nothing) readIndex lab.lab_store

-- | "It is well" is said first, and kept a moment later.
keptGood :: Lab -> [Text] -> IO ()
keptGood lab names = until' "they are kept" $ do
    memory <- fromStore lab
    pure (and [isJust (Map.lookup n memory.memory_programs >>= (.kept_good)) | n <- names])

registryAway :: Assertion
registryAway = withLab True $ \lab -> do
    a <- version lab "a" 1 "good1"
    b <- version lab "b" 2 "good"
    took lab [a, b] 0
    keeping lab a . keeping lab b $ mapM_ (bring lab) [a, b] >> runs lab "a" "good1" >> runs lab "b" "good" >> keptGood lab ["a", "b"]
    -- a new version that is no good, declared by a document of its own
    bad <- version lab "a" 1 "never"
    took lab [bad, b] 1
    keeping lab bad $ do
        _ <- bring lab bad
        becomes lab ["programs", "a", "refused", "version"] (== String "never")
        -- said first, kept a moment later
        until' "it is kept" (isJust . (>>= (.kept_refused)) . Map.lookup "a" . (.memory_programs) <$> fromStore lab)
    writeIORef lab.lab_files.files_there False
    writeIORef lab.lab_files.files_asked []
    memory <- fromStore lab
    lab' <- restarted lab memory
    -- before anything is declared: what was good runs
    keeping lab' bad . keeping lab' b $ do
        runs lab' "a" "good1"
        runs lab' "b" "good"
        mapM_ (\p -> bring lab' p >>= assertEqual "from the store" (Right ())) [bad, b]
        threadDelay 300000
        readIORef lab'.lab_log >>= assertEqual "the refused one is not tried again" ["start a good1", "start b good"] . sort
    readIORef lab.lab_files.files_asked >>= assertEqual "the registry was not needed" []
    -- without the store there is nothing
    bare <- restarted lab{lab_store = Nothing} noMemory
    r <- bring bare b
    assertBool ("nothing to run: " <> show r) (isLeft r)

tamperedStore :: Assertion
tamperedStore = withLab True $ \lab -> do
    a <- version lab "a" 1 "good"
    took lab [a] 0
    keeping lab a $ do
        _ <- bring lab a
        runs lab "a" "good"
        keptGood lab ["a"]
    memory <- fromStore lab
    -- the program's bytes on the disk
    let image' = lab.lab_dir </> "store.img"
    bytes <- ByteString.readFile image'
    let (x, y) = ByteString.breakSubstring "a good" (ByteString.drop dataOffset bytes)
    assertBool "it is there" (not (ByteString.null y))
    ByteString.writeFile image' (ByteString.take dataOffset bytes <> x <> "a evil" <> ByteString.drop 6 y)
    lab' <- restarted lab memory
    writeIORef lab.lab_files.files_asked []
    bring lab' a >>= assertEqual "it is fetched instead" (Right ())
    ByteString.readFile (dirOf lab' a </> "run") >>= assertEqual "the right one" "a good"
    readIORef lab.lab_files.files_asked >>= assertEqual "asked" 1 . length
    -- a document that says another version was good, or that nobody signed
    let evil = memory{memory_programs = Map.map (\k -> k{kept_good = Just (Text.replicate 64 "e")}) memory.memory_programs}
    s <- status' =<< restarted lab evil
    assertEqual "nothing of that name is known" Null (at' ["programs", "a", "running"] s)
    -- there is none to go back to, whatever was kept says
    bad <- version lab "a" 1 "ends"
    forged <- restarted lab evil
    took forged [bad] 1
    keeping forged bad $ do
        _ <- bring forged bad
        until' "it is tried again" ((>= 3) . length . filter (== "start a ends") <$> readIORef forged.lab_log)
    s' <- status' =<< restarted lab memory{memory_current = Text.replace "\"id\":\"x\"" "\"id\":\"y\"" <$> memory.memory_current}
    assertEqual "nothing is declared" (Aeson.toJSON ([] :: [Value])) (at' ["programs"] s')

removed :: Assertion
removed = withLab True $ \lab -> do
    a <- version lab "a" 1 "good"
    b <- version lab "b" 2 "good"
    took lab [a, b] 0
    keeping lab b $ do
        keeping lab a $ mapM_ (bring lab) [a, b] >> runs lab "a" "good" >> runs lab "b" "good"
        took lab [b] 1
        (node "has the files" lab.lab_env a).down
        doesDirectoryExist (takeDirectory (dirOf lab a)) >>= assertBool "its files are gone" . not
        done <- readIORef lab.lab_log
        assertBool ("the runner forgets it: " <> show done) ("forget a" `elem` done && "end a good" `elem` done && "end b good" `notElem` done)
        memory <- fromStore lab
        assertEqual "so does the store" ["b"] (Map.keys memory.memory_programs)
        index <- maybe (pure Nothing) readIndex lab.lab_store
        assertEqual "one file" (Just 1) (length . (.index_files) <$> index)
        runs lab "b" "good"

takenOver :: Assertion
takenOver = forM_ [("good", False), ("good0", True)] $ \(there, stopped) -> withLab False $ \lab -> do
    a <- version lab "a" 1 "good"
    before <- version lab "a" 1 there
    took lab [a] 0
    LByteString.writeFile (lab.lab_dir </> "statuses" </> "a") (Aeson.encode (Aeson.object ["version" Aeson..= programId before, "status" Aeson..= Aeson.object []]))
    let lab' = lab{lab_env = lab.lab_env{env_runner = lab.lab_env.env_runner{runner_running = const (pure True)}}}
    keeping lab' a $ bring lab' a >> runs lab' "a" "good"
    done <- readIORef lab.lab_log
    assertEqual ("stopped first: " <> show done) stopped ("stop a" `elem` done)

stopsWhileKeeping :: Assertion
stopsWhileKeeping = withLab True $ \lab -> do
    a <- version lab "a" 1 "good"
    took lab [a] 0
    bring lab a >>= assertEqual "fetched" (Right ())
    let env mounts = lab.lab_env{env_mounts = mounts}
        failing e = lab.lab_mounts{mountHow = const (throwIO e)}
    r <- try (remember (env (failing AsyncCancelled)))
    assertEqual "it stops" (Left AsyncCancelled) r
    remember (env (failing (userError "the disk is gone")))
    status' lab >>= assertBool "a failure is said" . (/= Null) . at' ["not_kept"]

-------------------------------------------------------------------------------
-- Publishing, the disk, the image

publishes :: Assertion
publishes = withTempDir $ \dir -> do
    key <- Signature.generateKeyPair
    Signature.writeKeyPair (dir </> "key") key
    ByteString.writeFile (dir </> "hello") "hello"
    let source = Source "1.0" [SourceFile "/job/hello" (dir </> "hello") True] (aProgram "hello" 1 ["/job/hello"]) [] 5000
        registry = dir </> "registry"
        made ss = publication registry "web" (dir </> "key") "web@1" at0 ss
    p <- either (assertFailure . show) pure =<< made [source]
    assertEqual "the directive survives JSON" (Just p) (Aeson.decode (Aeson.encode p))
    runUp (publish p) >>= assertBool "published"
    ByteString.readFile (registry </> "programs" </> "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824") >>= assertEqual "by its digest" "hello"
    envelope <- LByteString.readFile (registry </> "web.json")
    let inside = Signature.verifyEnvelopeFor Signature.RefuseUnlabelled [Signature.trustsAnyLabel (Signature.publicKey key)] label envelope
    doc <- either (assertFailure . Text.unpack) (either assertFailure pure . Aeson.eitherDecode) inside
    assertEqual "a machine takes it" (Right ["hello"]) (map programName <$> declaration roomy doc)
    mapM_ (\e -> e.check >>= assertBool (Text.unpack e.help) . (`elem` [Success, Immaterial])) (nodes (publish p))
    let shown = foldMap (\e -> e.help <> Text.unlines e.notes) (nodes (publish p))
    private <- Text.decodeUtf8 <$> ByteString.readFile (dir </> "key")
    assertBool "no private key in it" (not ("\"d\"" `Text.isInfixOf` shown) && not (private `Text.isInfixOf` shown))
    -- the file changes between the declaration and the publication
    ByteString.writeFile (dir </> "hello") "hallo"
    q <- either (assertFailure . show) pure =<< made [source]
    ByteString.writeFile (dir </> "hello") "hullo"
    runUp (publish q) >>= assertBool "not published" . not
    LByteString.readFile (registry </> "web.json") >>= assertEqual "the declaration of before is in force" envelope
    bad <- made [source, source]
    assertBool "what no machine would take is not published" (isLeft bad)

guide :: Assertion
guide = withTempDir $ \dir -> do
    text <- Text.decodeUtf8 <$> ByteString.readFile "../resources/minimal-image.md"
    let section = snd (Text.breakOn "## A machine that runs what it is told to" text)
        blocks lang = [fst (Text.breakOn "```" b) | b <- drop 1 (Text.splitOn ("```" <> lang <> "\n") section)]
        shown = [drop 2 (Text.words (Text.replace "\\\n" " " (snd (Text.breakOn "exec qemu" b)))) | b <- blocks "sh", "exec qemu" `Text.isInfixOf` b]
    assertEqual "qemu" [startArgs (Start "one" "general/image.raw" "kernel-general/OVMF.fd" (Just "one.img") (Just "store.img") 512 [(8081, 8081)] True "stdio")] shown
    ByteString.writeFile (dir </> "standin") "a program"
    source <- case map (Aeson.eitherDecodeStrict . Text.encodeUtf8) (blocks "json") of
        [Right s] -> pure s
        other -> assertFailure (show (other :: [Either String Source]))
    publication dir "web" "/no/key" "x" at0 [source{source_files = map (\f -> f{source_from = dir </> "standin"}) source.source_files}] >>= either (assertFailure . show) (const (pure ()))

aFollowing :: Following
aFollowing = Following "http://10.0.2.2:8090/r" "web" [Object mempty] (Just "http://10.0.2.3/status") "one" 10 65536

following :: Assertion
following = do
    let m = Machine "10.0.2.15/24" Nothing [] [] (Just aFollowing)
    assertEqual "no problem" [] (machineProblems m)
    assertEqual "read as written" (Right (MachineDocument "10.0.2.15/24" Nothing [] (Just aFollowing))) (parseMachineDocument (LByteString.toStrict (Aeson.encode (renderMachineDocument m []))))
    assertEqual "whom salmon may talk to" ["10.0.2.2:8090", "10.0.2.3:80"] (guardArguments aFollowing)
    forM_
        [ aFollowing{follow_registry = "http://registry.example/"}
        , aFollowing{follow_registry = "https://10.0.2.2/"}
        , aFollowing{follow_registry = "http://10.0.2.2:0/"}
        , aFollowing{follow_registry = "http://10.0.2.2:80x/"}
        , aFollowing{follow_registry = "http://u@10.0.2.2/"}
        , aFollowing{follow_registry = "http://10.0.2.2/{label}"}
        , aFollowing{follow_sink = Just "/a/file"}
        , aFollowing{follow_keys = []}
        , aFollowing{follow_label = "../x"}
        ]
        $ \f -> assertBool (show f) (followingProblems f /= [])
    let args = serveArguments aFollowing ["/k1", "/k2"] "/cache"
    assertBool (show args) (["--follow-key", "/k1", "--follow-key", "/k2"] `isIn` args && "--follow-refuse-older" `elem` args)
  where
    isIn xs ys = any (xs `isPrefixOf`) [drop n ys | n <- [0 .. length ys]]

generalImageFiles :: Assertion
generalImageFiles = do
    let b = Build "/src" "/out"
        paths = sort (map (\g -> show g.g_placement) (generalFiles "/salmon-machine" Serving b))
    assertEqual "five files" 5 (length paths)
    forM_ ["/etc/salmon-init.json", "/etc/salmon-programs"] $ \p -> assertBool p (not (any (p `isIn`) paths))
    assertBool "a place for a program's files" ("/job" `elem` generalMounts)
    assertBool "a kernel of its own" (generalKernelDir b /= kernelDir b && kernelScriptWith generalKernelOptions /= kernelScript)
    assertBool "with Landlock" (("SECURITY_LANDLOCK", "y") `elem` generalKernelOptions && lookup "SECURITY_LANDLOCK" kernelOptions == Nothing)
    assertBool "no option twice" (length (nub (map fst generalKernelOptions)) == length generalKernelOptions)
  where
    isIn xs ys = isJust (lookup True [(xs `isPrefixOf` drop n ys, ()) | n <- [0 .. length ys]])

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

