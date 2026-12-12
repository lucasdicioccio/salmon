-- | Layer 0 (structural) + Layer 1 (sandboxed real IO) tests for
-- "SreBox.JWTSigning", picked as the first target because it is
-- self-contained: it only touches the filesystem, no daemons/root needed.
module Test.JWTSigningSpec (tests, unlessSigningChild) where

import Control.Comonad.Cofree (Cofree (..))
import Control.Exception (displayException)
import Data.Foldable (toList)
import qualified Jose.Jwa as Jose
import qualified Jose.Jws as Jose
import qualified Jose.Jwt as Jose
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
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack)
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Ref (mkRef)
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
        , testCase "Layer 0: an existing Hex declaration renders the same help, notes and ref" layer0HexRendersAsBefore
        , testCase "Layer 0: Hex keys are the hex text, HexDecoded keys the bytes it spells" layer0HmacKey
        , testCase "Layer 0: a malformed HexDecoded key is an error that holds no key byte" layer0MalformedHex
        , testCase "Layer 0: a jose signing error is kept, and its text holds no key byte" layer0SigningError
        , testCase "Layer 1: a HexDecoded token verifies under the decoded bytes, not the hex text" layer1HexDecodedRoundTrip
        , testCase "Layer 1: a Hex token still verifies under the hex text (existing tokens unchanged)" layer1HexUnchanged
        , testCase "Layer 1: up fails on a malformed HexDecoded key, writes no token, names no key byte" layer1MalformedHexFails
        , testCase "Layer 1: up writes a token file, a second up is a no-op" layer1UpIsIdempotent
        , testCase "Layer 1: up prints no key byte, nor its digest, on stdout or stderr (hex key)" (noKeyOnOutput Secrets.Hex)
        , testCase "Layer 1: up prints no key byte, nor its digest, on stdout or stderr (base64 key)" (noKeyOnOutput Secrets.Base64)
        , testCase "Layer 1: up prints no key byte, nor its digest, on stdout or stderr (base64url key)" (noKeyOnOutput Secrets.Base64SafeUrl)
        , testCase "Layer 1: up prints no key byte, nor its digest, on stdout or stderr (decoded hex key)" (noKeyOnOutput Secrets.HexDecoded)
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

{- | The help, notes and ref of a declaration that predates 'Secrets.HexDecoded'
are what they were: a changed representative restarts what depends on it.
-}
layer0HexRendersAsBefore :: IO ()
layer0HexRendersAsBefore = do
    let o = mkOp "/tmp/does-not-matter-key" "/tmp/a.jwt"
        exts = toList o.node
    map (.help) exts @?= ["derive a JWT for claims and and a given signing Key"]
    map (null . (.notes)) exts @?= [True]
    map (show . (.ref)) exts @?= [show (mkRef "sign-jwt" ("/tmp/a.jwt" :: FilePath))]

layer0HmacKey :: IO ()
layer0HmacKey = do
    key <- randomKey
    let hex = hexEncode key
        secret ty = Secrets.Secret ty 32 "/tmp/k"
    either (assertFailure . show) (@?= hex) (JWT.hmacKey (secret Secrets.Hex) hex)
    either (assertFailure . show) (@?= key) (JWT.hmacKey (secret Secrets.HexDecoded) hex)
    -- a trailing newline, as an editor leaves it, is not part of the key
    either (assertFailure . show) (@?= key) (JWT.hmacKey (secret Secrets.HexDecoded) (hex <> "\n"))
    -- uppercase hex spells the same bytes
    either (assertFailure . show) (@?= key) (JWT.hmacKey (secret Secrets.HexDecoded) (C8.map toUpperAscii hex))
  where
    toUpperAscii c = if c >= 'a' && c <= 'f' then toEnum (fromEnum c - 32) else c

{- | Malformed in both ways the decoder knows: a non-hex character, and an odd
length. The error, rendered as @up@ would throw it, names the path and holds
none of the file's bytes.
-}
layer0MalformedHex :: IO ()
layer0MalformedHex = do
    key <- randomKey
    let hex = hexEncode key
        badChar = C8.take 40 hex <> "zz" <> C8.drop 42 hex
        oddLength = C8.drop 1 hex
        secret = Secrets.Secret Secrets.HexDecoded 32 "/tmp/k.hex"
    sequence_
        [ case JWT.hmacKey secret bad of
            Right _ -> assertFailure (what <> ": a malformed key was accepted")
            Left err -> do
                let txt = JWT.renderSignError "/tmp/t.jwt" err
                assertBool (what <> ": names the key file") ("/tmp/k.hex" `isInfixOf` txt)
                assertBool (what <> ": says it is not hex") ("not valid hex" `isInfixOf` txt)
                assertNoKeyIn (what <> ": the error") [bad, hex, key] (C8.pack (txt <> show err))
        | (what, bad) <- [("non-hex character", badChar), ("odd length", oddLength)]
        ]

{- | An HS256 signature over a 'ByteString' key does not fail, so the error
path is driven with an algorithm 'Jose.hmacEncode' refuses: the error is
kept (it used to be dropped by @for_@) and rendered without the key.
-}
layer0SigningError :: IO ()
layer0SigningError = do
    key <- randomKey
    case JWT.signWith Jose.RS256 key "{}" of
        Right _ -> assertFailure "RS256 through hmacEncode signed"
        Left err -> do
            let txt = JWT.renderSignError "/tmp/t.jwt" err
            assertBool "says signing failed" ("HS256 signing failed" `isInfixOf` txt)
            assertNoKeyIn "the signing error" [key] (C8.pack (txt <> show err))

-- | The token 'signHmac' wrote: the file holds the compact JWS as a JSON string.
readToken :: FilePath -> IO ByteString.ByteString
readToken path = do
    raw <- C8.readFile path
    pure (C8.filter (/= '"') raw)

{- | A real signing round trip with a decoded-hex key: the token verifies under
the 32 decoded bytes (by jose-jwt, and by recomputing the HMAC-SHA256 with
an independent implementation) and does not verify under the hex text.
-}
layer1HexDecodedRoundTrip :: IO ()
layer1HexDecodedRoundTrip = withTempDir $ \dir -> do
    key <- randomKey
    let secretPath = dir </> "hmac.key"
        jwtPath = dir </> "token.jwt"
    -- as 'Secrets.sharedSecretFile' leaves it, plus a newline
    ByteString.writeFile secretPath (hexEncode key <> "\n")
    ok <- runUp (mkOpWith silent Secrets.HexDecoded secretPath jwtPath)
    assertBool "up succeeded" ok
    token <- readToken jwtPath
    case Jose.hmacDecode key token of
        Left err -> assertFailure ("the token does not verify under the decoded key: " <> show err)
        Right (hdr, claims) -> do
            Jose.jwsAlg hdr @?= Jose.HS256
            claims @?= "{\"sub\":\"test\"}"
    Jose.hmacDecode (hexEncode key) token @?= Left Jose.BadSignature
    let (signingInput, dotSig) = C8.breakEnd (== '.') token
        expected = B64Url.encodeUnpadded (SHA256.hmac key (C8.init signingInput))
    assertEqual "HMAC-SHA256 under the decoded bytes" expected dotSig

{- | 'Secrets.Hex' is unchanged: the hex text is the HMAC key, so the tokens
existing declarations write stay the same.
-}
layer1HexUnchanged :: IO ()
layer1HexUnchanged = withTempDir $ \dir -> do
    key <- randomKey
    let secretPath = dir </> "hmac.key"
        jwtPath = dir </> "token.jwt"
        hex = hexEncode key
    ByteString.writeFile secretPath hex
    ok <- runUp (mkOpWith silent Secrets.Hex secretPath jwtPath)
    assertBool "up succeeded" ok
    token <- readToken jwtPath
    case Jose.hmacDecode hex token of
        Left err -> assertFailure ("the token does not verify under the hex text: " <> show err)
        Right _ -> pure ()
    Jose.hmacDecode key token @?= Left Jose.BadSignature

layer1MalformedHexFails :: IO ()
layer1MalformedHexFails = withTempDir $ \dir -> do
    key <- randomKey
    let secretPath = dir </> "hmac.key"
        jwtPath = dir </> "token.jwt"
        hex = hexEncode key
        bad = C8.take 10 hex <> "g" <> C8.drop 11 hex
    ByteString.writeFile secretPath bad
    reports <- runUpCapturing (mkOpWith silent Secrets.HexDecoded secretPath jwtPath)
    case [e | UpDown.Failed _ e <- reports] of
        [e] -> do
            let txt = displayException e
            assertBool "the failure names the key file" (secretPath `isInfixOf` txt)
            assertBool "the failure says it is not hex" ("not valid hex" `isInfixOf` txt)
            assertNoKeyIn "the failure" [bad, hex, key] (C8.pack txt)
        other -> assertFailure ("expected one failed node, got " <> show (length other))
    written <- doesFileExist jwtPath
    assertBool "no token was written" (not written)

{- | None of the given secrets, nor their hex, base64, @show@ or SHA-256,
appears in the text.
-}
assertNoKeyIn :: String -> [ByteString.ByteString] -> ByteString.ByteString -> IO ()
assertNoKeyIn what secrets text =
    sequence_
        [ assertBool (what <> " holds " <> form) (not (needle `ByteString.isInfixOf` text))
        | s <- secrets
        , not (ByteString.null s)
        , (form, needle) <-
            [ ("a key's bytes", s)
            , ("a key, shown", C8.pack (show s))
            , ("a key, hex", hexEncode s)
            , ("a key, base64", B64.encode s)
            , ("a key's sha256, hex", hexEncode (SHA256.hash s))
            , ("a key's sha256, base64", B64.encode (SHA256.hash s))
            ]
        ]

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
                    Just "hexdecoded" -> Secrets.HexDecoded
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
            Secrets.HexDecoded -> ("hexdecoded", hexEncode key, key)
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
