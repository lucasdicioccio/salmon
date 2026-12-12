-- | Layer 0 (structural) + Layer 1 (sandboxed real IO) tests for
-- "SreBox.JWTSigning", picked as the first target because it is
-- self-contained: it only touches the filesystem, no daemons/root needed.
module Test.JWTSigningSpec (tests, unlessSigningChild) where

import Control.Comonad.Cofree (Cofree (..))
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as B64
import qualified Data.ByteString.Base64.URL as B64Url
import qualified Data.ByteString.Char8 as C8
import Data.List (isInfixOf)
import System.IO (IOMode (ReadMode), hFlush, hPutStrLn, stderr, stdout, withBinaryFile)
import Text.Printf (printf)
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.Nodes.Secrets as Secrets
import Salmon.Builtin.Extension (Op, evalDeps, ignoreTrack)
import Salmon.Op.Track (pureTracked)
import Salmon.Reporter (ReporterM (..), Reporter, silent)
import qualified SreBox.JWTSigning as JWT
import System.Directory (doesFileExist)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.Process (CreateProcess (..), proc)
import qualified System.Process.ByteString as ProcessBS
import Test.Harness
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
    testGroup
        "SreBox.JWTSigning"
        [ testCase "Layer 0: ref is stable and derived from the output path" layer0Ref
        , testCase "Layer 0: help, notes and ref never carry the key" layer0NoKeyInText
        , testCase "Layer 1: up writes a token file, a second up is a no-op" layer1UpIsIdempotent
        , testCase "Layer 1: up prints no key byte, nor its digest, on stdout or stderr (hex key)" (noKeyOnOutput Secrets.Hex)
        , testCase "Layer 1: up prints no key byte, nor its digest, on stdout or stderr (base64 key)" (noKeyOnOutput Secrets.Base64)
        , testCase "Layer 1: up prints no key byte, nor its digest, on stdout or stderr (base64url key)" (noKeyOnOutput Secrets.Base64SafeUrl)
        ]

-- A secret that is entirely test-managed: we write the raw key bytes
-- ourselves and hand it in via 'ignoreTrack', so the op under test has no
-- dependency to provision (mirrors how a real caller would pass in an
-- already-existing secret file).
mkOp :: FilePath -> FilePath -> Op
mkOp = mkOpWith silent Secrets.Hex

mkOpWith :: Reporter JWT.Report -> Secrets.SecretType -> FilePath -> FilePath -> Op
mkOpWith r ty secretPath jwtPath =
    JWT.signHmac r secretTracked "{\"sub\":\"test\"}" jwtPath
  where
    secret = Secrets.Secret ty 32 secretPath
    secretTracked = pureTracked ignoreTrack secret

layer0Ref :: IO ()
layer0Ref = do
    let o1 = mkOp "/tmp/does-not-matter-key" "/tmp/a.jwt"
        o2 = mkOp "/tmp/does-not-matter-key" "/tmp/a.jwt"
        o3 = mkOp "/tmp/does-not-matter-key" "/tmp/b.jwt"
        r1 :< _ = evalDeps o1
        r2 :< _ = evalDeps o2
        r3 :< _ = evalDeps o3
    -- same output path => same identity (so upTree dedups correctly)
    assertEqual "same jwtPath yields the same node" (show r1) (show r2)
    -- different output path => different identity
    assertBool "different jwtPath yields a different node" (show r1 /= show r3)

{- | The node's text is built before any key exists, from the path only: put a
real key at the path first and check none of it shows in what the graph
renders.
-}
layer0NoKeyInText :: IO ()
layer0NoKeyInText = withTempDir $ \dir -> do
    let secretPath = dir </> "hmac.key"
    key <- randomKey
    let keyHex = hexEncode key
    ByteString.writeFile secretPath keyHex
    let r :< _ = evalDeps (mkOp secretPath (dir </> "token.jwt"))
        rendered = show r
    assertBool "the rendered node does not hold the key" (not (C8.unpack keyHex `isInfixOf` rendered))

layer1UpIsIdempotent :: IO ()
layer1UpIsIdempotent = withTempDir $ \dir -> do
    let secretPath = dir </> "hmac.key"
        jwtPath = dir </> "token.jwt"
    -- test manages the secret material directly: 32 raw bytes, hex-decodable
    C8.writeFile secretPath (C8.replicate 64 'a')

    let o = mkOp secretPath jwtPath

    -- first up: the file doesn't exist yet, check must report Failure, and the
    -- token gets written for real
    reports1 <- runUpCapturing o
    assertBool "first up evaluates (file did not exist)" (any isEval reports1)
    exists1 <- doesFileExist jwtPath
    exists1 @?= True

    -- second up: skipIfFileExists now sees the file, check must skip, and
    -- content is left untouched (no re-signing)
    contentsAfterFirstUp <- C8.readFile jwtPath
    reports2 <- runUpCapturing o
    assertBool "second up is skipped (file now exists)" (any isSkip reports2 && not (any isEval reports2))
    contentsAfterSecondUp <- C8.readFile jwtPath
    contentsAfterSecondUp @?= contentsAfterFirstUp
  where
    isEval (UpDown.Eval _) = True
    isEval _ = False
    isSkip (UpDown.Skip _) = True
    isSkip _ = False

-------------------------------------------------------------------------------
-- No key on the process's output.
--
-- 'signHmac' used to 'print' the decoded key from its 'up'. Capturing fd 1
-- and 2 in this process would swallow the output of the groups running in
-- parallel (tasty's own included), so the 'up' runs in a child: this test
-- executable re-executed with 'childEnv' set, which 'unlessSigningChild'
-- turns into one signing run instead of the suite. The child reports through
-- a reporter that prints every 'JWT.Report' to both stdout and stderr, as a
-- binary's text reporter would.

childEnv :: String
childEnv = "SALMON_TEST_JWT_SIGNING_CHILD"

childTypeEnv :: String
childTypeEnv = "SALMON_TEST_JWT_SIGNING_CHILD_TYPE"

{- | Run the suite, unless this process is the signing child of
'noKeyOnOutput': then sign once with the key in the directory 'childEnv'
names and exit 0 if the token was written.
-}
unlessSigningChild :: IO () -> IO ()
unlessSigningChild suite = do
    child <- lookupEnv childEnv
    case child of
        Nothing -> suite
        Just dir -> do
            tyName <- lookupEnv childTypeEnv
            let ty = case tyName of
                    Just "base64" -> Secrets.Base64
                    Just "base64url" -> Secrets.Base64SafeUrl
                    _ -> Secrets.Hex
                printing = ReporterM $ \rep -> do
                    print rep
                    hPutStrLn stderr (show rep)
                jwtPath = dir </> "token.jwt"
            ok <- runUp (mkOpWith printing ty (dir </> "hmac.key") jwtPath)
            written <- doesFileExist jwtPath
            hFlush stdout
            hFlush stderr
            exitWith (if ok && written then ExitSuccess else ExitFailure 3)

noKeyOnOutput :: Secrets.SecretType -> IO ()
noKeyOnOutput ty = withTempDir $ \dir -> do
    key <- randomKey
    let (tyName, fileBytes, decoded) = case ty of
            -- 'signHmac' uses a Hex file's bytes as the key as they are
            Secrets.Hex -> ("hex", hexEncode key, hexEncode key)
            Secrets.Base64 -> ("base64", B64.encode key, key)
            Secrets.Base64SafeUrl -> ("base64url", B64Url.encode key, key)
    ByteString.writeFile (dir </> "hmac.key") fileBytes
    exe <- getExecutablePath
    env <- getEnvironment
    let cp =
            (proc exe [])
                { env = Just ((childEnv, dir) : (childTypeEnv, tyName) : env)
                }
    (code, out, err) <- ProcessBS.readCreateProcessWithExitCode cp ""
    case code of
        ExitSuccess -> pure ()
        _ -> assertFailure ("the signing child failed: " <> show code <> "\nstderr: " <> C8.unpack err)
    let digest = SHA256.hash decoded
        needles =
            [ ("the key file's bytes", fileBytes)
            , ("the key's raw bytes", decoded)
            , ("the key, shown", C8.pack (show decoded))
            , ("the key, hex", hexEncode decoded)
            , ("the key, base64", B64.encode decoded)
            , ("the key's sha256, hex", hexEncode digest)
            , ("the key's sha256, base64", B64.encode digest)
            ]
    -- the child did report (its reporter prints), so a silent child does not
    -- pass vacuously
    assertBool "the child printed its report on stdout" ("Sign" `ByteString.isInfixOf` out)
    assertBool "the child printed its report on stderr" ("Sign" `ByteString.isInfixOf` err)
    sequence_
        [ assertBool (what <> " appears on " <> stream) (not (needle `ByteString.isInfixOf` text))
        | (what, needle) <- needles
        , (stream, text) <- [("stdout", out), ("stderr", err)]
        ]

-- | 32 bytes from the kernel, so no two runs share a key.
randomKey :: IO ByteString.ByteString
randomKey = withBinaryFile "/dev/urandom" ReadMode (\h -> ByteString.hGet h 32)

-- | Lowercase hex, the way @sha256sum@ and 'Secrets.Hex' files spell bytes.
hexEncode :: ByteString.ByteString -> ByteString.ByteString
hexEncode = C8.pack . concatMap (printf "%02x") . ByteString.unpack
