{- | Layer 0: the directives of @salmon-minimal-image@. What it builds is
tested in salmon-ops-recipes ("Test.MinimalImageSpec", "Test.MinimalImageVmSpec").
-}
module Test.MinimalImageAppSpec (tests) where

import Control.Exception (IOException, try)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Text as Text
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import MinimalImage
import Salmon.Op.Configure (Configure (..))
import qualified Salmon.Actions.Follow.Signature as Signature
import SreBox.MinimalImage (Build (..), Declaration (..), ImageFile (..), Machine (..), PlainImage (..), problems, programsDir, standIn)
import SreBox.SmallMachine.Publish (Publication (..), Source (..), SourceFile (..))

tests :: TestTree
tests =
    testGroup
        "salmon-minimal-image"
        [ testCase "the stand-in's directive survives JSON, with absolute paths" standInDirective
        , testCase "a machine's directive names the secret's file and has no byte of it" machineDirective
        , testCase "the directive of a machine that salmon runs names the program, and survives JSON" salmonDirective
        , testCase "the directive of PID 1 and a program has the configuration's text, and absolute paths" plainDirective
        , testCase "the programs' directive survives JSON, with absolute paths" programsDirective
        , testCase "a general machine's image, store, disk and publication survive JSON; no private key is in any" generalDirectives
        , testCase "a wrong declaration, address or checkout is refused before there is a directive" refused
        ]

standInDirective :: IO ()
standInDirective = do
    spec <- gen configure (SeedImage (Just "..") "out" Nothing Nothing)
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    case spec of
        Image _ d -> do
            assertEqual "no problem" [] (problems d)
            assertBool "absolute" (all ((== "/") . take 1 . file_from) (decl_files d))
        _ -> assertFailure "not an image"

salmonDirective :: IO ()
salmonDirective = do
    spec <- gen configure (SeedImage (Just "..") "out" Nothing (Just "salmon-machine"))
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    case spec of
        ImageRunBySalmon _ _ f -> assertBool "absolute" (take 1 f == "/")
        _ -> assertFailure "not run by salmon"

plainDirective :: IO ()
plainDirective = withSystemTempDirectory "minimal" $ \dir -> do
    let conf = "[slot.supervisor]\ncommand = /sbin/hello 8080\n"
        seed ps = SeedPlain (Just "..") "out" "hello" (dir </> "conf") ps ["/etc/motd=motd"]
    writeFile (dir </> "conf") conf
    spec <- gen configure (seed ["/sbin/hello=hello"])
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    case spec of
        Plain _ x -> do
            assertEqual "the text" (Text.pack conf) x.plain_conf
            assertEqual "the files" [("/sbin/hello", True), ("/etc/motd", False)] [(f.file_path, f.file_executable) | f <- x.plain_files]
            assertBool "absolute" (all ((== "/") . take 1 . file_from) x.plain_files)
        _ -> assertFailure "not PID 1 and a program"
    mapM_
        (\ps -> (try (gen configure (seed ps)) :: IO (Either IOException Spec)) >>= either (const (pure ())) (assertFailure . show))
        [["/sbin/other=hello"], ["/sbin/hello"], ["/sbin/hello="], []]

-- | Names one node, the programs' build: no kernel, no disk.
programsDirective :: IO ()
programsDirective = do
    spec <- gen configure (SeedPrograms (Just "..") "out")
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    case spec of
        Programs b -> do
            assertBool "absolute" (all ((== "/") . take 1) [b.build_source, b.build_out])
            assertEqual "where salmon-init will be" (b.build_out </> "programs") (programsDir b)
        _ -> assertFailure "not the programs"

machineDirective :: IO ()
machineDirective = withSystemTempDirectory "minimal" $ \dir -> do
    ByteString.writeFile (dir </> "token") "do-not-show"
    spec <- gen configure (SeedMachine (dir </> "one.img") "10.0.2.15/24" (Just "10.0.2.2") ["token=" <> Text.pack (dir </> "token")] [] Nothing)
    assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
    assertEqual "what it says" (MachineDisk (dir </> "one.img") (Machine "10.0.2.15/24" (Just "10.0.2.2") [("token", dir </> "token")] [] Nothing)) spec
    assertBool "the secret" (not ("do-not-show" `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode spec)))

generalDirectives :: IO ()
generalDirectives = withSystemTempDirectory "minimal" $ \dir -> do
    key <- Signature.generateKeyPair
    Signature.writeKeyPair (dir </> "key") key
    ByteString.writeFile (dir </> "run") "a program"
    Aeson.encodeFile (dir </> "p.json") (Source "1" [SourceFile "/job/standin" (dir </> "run") True] (standIn (Build "/" "/")).decl_spec [] 1000)
    let following keys = Just (FollowSeed "http://10.0.2.2:8090" "web" keys Nothing "one" 10 64)
        disk keys = SeedMachine (dir </> "one.img") "10.0.2.15/24" (Just "10.0.2.2") [] [] (following keys)
        publishing l ps = SeedPublish (dir </> "registry") l (dir </> "key") Nothing ps
        same spec = assertEqual "JSON" (Just spec) (Aeson.decode (Aeson.encode spec))
        absolute p = assertBool p (take 1 p == "/")
    general <- gen configure (SeedGeneral (Just "..") "out" "salmon-machine")
    same general
    case general of General b f -> mapM_ absolute [b.build_out, f]; _ -> assertFailure "not a general image"
    store <- gen configure (SeedStore "store.img" 8)
    same store
    case store of StoreDisk p n -> absolute p >> assertEqual "bytes" 8388608 n; _ -> assertFailure "not a store"
    machine <- gen configure (disk [dir </> "key.pub"])
    same machine
    published <- gen configure (publishing "web" [dir </> "p.json"])
    same published
    case published of
        Publish p -> assertEqual "the file by its digest" [dir </> "run"] (map snd p.pub_files)
        _ -> assertFailure "not a publication"
    private <- ByteString.readFile (dir </> "key")
    mapM_ (\s -> assertBool "the private key" (not (private `ByteString.isInfixOf` LByteString.toStrict (Aeson.encode s)))) [machine, published]
    -- a private key on the disk, no key, the same program twice, a label that is a path
    mapM_
        ( \seed -> (try (gen configure seed) :: IO (Either IOException Spec)) >>= either (const (pure ())) (assertFailure . show)
        )
        [disk [dir </> "key"], disk [], publishing "web" [dir </> "p.json", dir </> "p.json"], publishing "../web" [dir </> "p.json"]]

refused :: IO ()
refused = withSystemTempDirectory "minimal" $ \dir -> do
    writeFile (dir </> "d.json") "{}"
    mapM_
        fails
        [ SeedImage (Just dir) "out" Nothing Nothing
        , SeedImage (Just "..") "out" (Just (dir </> "d.json")) Nothing
        , SeedPrograms (Just dir) "out"
        , SeedMachine "one.img" "10.0.2.15" Nothing [] [] Nothing
        , SeedMachine "one.img" "10.0.2.15/24" Nothing ["token"] [] Nothing
        , SeedMachine "one.img" "10.0.2.15/24" Nothing [] ["ns.example"] Nothing
        ]
  where
    fails seed =
        (try (gen configure seed) :: IO (Either IOException Spec)) >>= either (const (pure ())) (assertFailure . show)
