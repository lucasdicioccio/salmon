{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | A non-UTF-8 locale and non-ASCII text ("Salmon.Builtin.Console").

Under @LANG=C@ GHC gives the standard handles the ASCII encoding and makes a
character it cannot write an exception: the first non-ASCII character in a
streamed node line killed the node that printed it (#445). Salmon now writes
and reads UTF-8 whatever the locale, file names and @argv@ included.

The process's own standard handles and file-system encoding cannot be
switched here without changing every other group running in this process, so
the Layer 0 cases give a file handle the encoding a C locale gives @stdout@
and drive the same functions 'Console.setupConsole' applies, and the Layer 1
cases run a real salmon binary (@salmon-ops-self-upload-fixture@, which
@cabal test@ puts on @PATH@) under an environment of @LC_ALL=C@ alone, as
@env -i LC_ALL=C@ would. They also run @\/bin\/sh@ for the two places that
read a child's output with the locale's decoder: a daemon's pump, which
stopped draining the pipe, and a readiness probe, which failed a command that
had passed.
-}
module Test.ConsoleEncodingSpec (tests) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import qualified GHC.Foreign as Foreign
import System.Directory (createDirectory, doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), TextEncoding, hGetLine, hPutStr, hSetEncoding, mkTextEncoding, utf8, withFile, hPutStrLn, stderr)
import System.Process (proc)
import qualified System.Process as Process
import qualified System.Process.ByteString as ProcessBytes
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Builtin.Console as Console
import qualified Salmon.Builtin.NodeLog as NodeLog
import qualified Salmon.Builtin.Nodes.Daemon as Daemon
import qualified Salmon.Builtin.Nodes.Readiness as Readiness
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (ReporterM (..), silent)
import qualified Salmon.Reporter.Tagged as Tagged
import Test.Harness (withTempDir, writeExecutable)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Console: a non-UTF-8 locale"
        [ testGroup
            "Layer 0"
            [ testCase "unprepared, an ASCII handle throws on a node's non-ASCII line (the crash)" unpreparedThrows
            , testCase "prepared, an ASCII (LANG=C) handle writes the same line as its UTF-8 bytes" preparedWritesUtf8
            , testCase "prepared under a UTF-8 locale, the line's bytes are exactly its UTF-8" utf8Unchanged
            , testCase "prepared, a non-UTF-8 file name's byte prints as ?" surrogatePrintsQuestionMark
            , testCase "prepared, a seed line reads as UTF-8 and a byte that is not UTF-8 is kept" inputRoundTrips
            , testCase "the file-name encoding gives a byte that is not UTF-8 back as the same byte" fileNameRoundTrips
            ]
        , testGroup
            "Layer 1 (a real salmon binary under LC_ALL=C, /bin/sh)"
            [ testCase "config decodes a non-ASCII argument as UTF-8 into the directive" configArgvIsUtf8
            , testCase "run up writes a file whose directive path is non-ASCII" runUpNonAsciiPath
            , testCase "a file name that is not UTF-8 opens the right file and prints as ?" nonUtf8FileName
            , testCase "a child's argument is passed as its UTF-8 bytes" childArgvIsUtf8
            , testCase "a daemon line that is not UTF-8 does not stop its pipe being drained" daemonKeepsDraining
            , testCase "a probe whose command prints a byte that is not UTF-8 and exits 0 passes" probeIgnoresBytes
            ]
        ]

-- | What a C or POSIX locale gives the standard handles.
cLocale :: IO TextEncoding
cLocale = mkTextEncoding "ASCII"

-- | A streamed stdout line of a node, as an @apt-get@ or a French @ls@ prints.
nonAsciiLine :: NodeLog.Line
nonAsciiLine = NodeLog.Line (mkRef "console-spec" ("node" :: Text)) NodeLog.Stdout "caf\233 \8212 \65533 end"

-- | Write through a fresh file whose handle has this encoding (after
-- @prepare@), and read back the bytes.
writeWith :: TextEncoding -> (Handle -> IO ()) -> (Handle -> IO ()) -> IO (Either SomeException ByteString.ByteString)
writeWith enc prepare act = withTempDir $ \dir -> do
    let path = dir </> "stdout"
    written <- try $ withFile path WriteMode $ \h -> do
        hSetEncoding h enc
        prepare h
        act h
    case written of
        Left e -> pure (Left e)
        Right () -> Right <$> ByteString.readFile path

-- | The line through the text reporter of a run.
writeThrough :: TextEncoding -> (Handle -> IO ()) -> IO (Either SomeException ByteString.ByteString)
writeThrough enc prepare = writeWith enc prepare (\h -> runReporter (Tagged.reportNodeLogText h) nonAsciiLine)

-- | The reporter's line ends with the channel's @| @ and the node's text.
assertEndsWith :: String -> ByteString.ByteString -> ByteString.ByteString -> IO ()
assertEndsWith what suffix bytes =
    assertBool (what <> ": " <> show bytes) (suffix `ByteString.isSuffixOf` bytes)

lineUtf8 :: ByteString.ByteString
lineUtf8 = "out| " <> Text.encodeUtf8 (NodeLog.lineText nonAsciiLine) <> "\n"

unpreparedThrows :: IO ()
unpreparedThrows = do
    enc <- cLocale
    r <- writeThrough enc (\_ -> pure ())
    case r of
        Left _ -> pure ()
        Right bytes -> assertFailure ("expected the write to throw, as GHC's default does; wrote " <> show bytes)

preparedWritesUtf8 :: IO ()
preparedWritesUtf8 = do
    enc <- cLocale
    bytes <- either (\e -> assertFailure ("the write threw: " <> show e)) pure =<< writeThrough enc Console.prepareOutputHandle
    assertEndsWith "the line's UTF-8, byte for byte, whatever the locale" lineUtf8 bytes

utf8Unchanged :: IO ()
utf8Unchanged = do
    bytes <- either (\e -> assertFailure ("the write threw: " <> show e)) pure =<< writeThrough utf8 Console.prepareOutputHandle
    assertEndsWith "the line's UTF-8, byte for byte" lineUtf8 bytes

-- | GHC holds a file name's byte that is not UTF-8 as a lone surrogate
-- (U+DC80 to U+DCFF), which UTF-8 cannot carry: it prints as @?@.
surrogatePrintsQuestionMark :: IO ()
surrogatePrintsQuestionMark = do
    enc <- cLocale
    bytes <- either (\e -> assertFailure ("the write threw: " <> show e)) pure =<< writeWith enc Console.prepareOutputHandle (\h -> hPutStr h "r\233-\xDCFF\n")
    assertEqual "é as its UTF-8, the stray byte as ?" "r\195\169-?\n" bytes

inputRoundTrips :: IO ()
inputRoundTrips = withTempDir $ \dir -> do
    enc <- cLocale
    let path = dir </> "stdin"
    ByteString.writeFile path "up --name caf\195\169 \255\n"
    line <- withFile path ReadMode $ \h -> do
        hSetEncoding h enc
        Console.prepareInputHandle h
        l <- hGetLine h
        _ <- evaluate (length l)
        pure l
    -- UTF-8 decoded; the stray byte kept as GHC keeps one in a file name
    assertEqual "the line" "up --name caf\233 \xDCFF" line

fileNameRoundTrips :: IO ()
fileNameRoundTrips = do
    enc <- Console.fileNameEncoding
    let raw = "r\255\195\169" :: ByteString.ByteString
    decoded <- ByteString.useAsCStringLen raw (Foreign.peekCStringLen enc)
    assertEqual "decoded: the stray byte as a lone surrogate, é as é" "r\xDCFF\233" decoded
    back <- Foreign.withCStringLen enc decoded ByteString.packCStringLen
    assertEqual "encoded again: the same bytes" raw back

-------------------------------------------------------------------------------
-- A real binary under LC_ALL=C

fixtureName :: String
fixtureName = "salmon-ops-self-upload-fixture"

{- | Bytes as a 'String' this test process encodes back to exactly those bytes
in a file name, whatever its own locale: every byte past ASCII as the lone
surrogate GHC's @//ROUNDTRIP@ file-name encoding gives back as that byte.
(Not in an argv: "System.Process" encodes those with the foreign encoding,
which drops such a character; the arguments below are made by @printf@.)
-}
rawPath :: ByteString.ByteString -> FilePath
rawPath = map (\c -> if c < '\128' then c else toEnum (0xDC00 + fromEnum c)) . C8.unpack

-- | What a run of the fixture gave: exit code, stdout, stderr.
type Ran = (ExitCode, ByteString.ByteString, ByteString.ByteString)

{- | Run the fixture as @exec "$0" ARGS@ through @\/bin\/sh@, in this directory,
under @LC_ALL=C@ and these variables only (as @env -i LC_ALL=C@ would), with
this stdin. @ARGS@ is shell words, so a non-ASCII argument is written
@"$(printf 'caf\\303\\251')"@ and reaches the fixture as exactly those bytes.
Skipped loudly without the fixture.
-}
withFixture :: (([(String, String)] -> FilePath -> String -> ByteString.ByteString -> IO Ran) -> Assertion) -> Assertion
withFixture k = do
    found <- findExecutable fixtureName
    case found of
        Nothing -> hPutStrLn stderr ("SKIPPED: `" <> fixtureName <> "` not on PATH (cabal test puts it there)")
        Just bin -> k $ \vars cwd args input ->
            ProcessBytes.readCreateProcessWithExitCode
                (proc "/bin/sh" ["-c", "exec \"$0\" " <> args, bin]){Process.env = Just (("LC_ALL", "C") : vars), Process.cwd = Just cwd}
                input

-- | @config push@ arguments, then these.
configPush :: String -> String
configPush more =
    "config push --host h --user u --identity /nonexistent/key --known-hosts /nonexistent/known " <> more

-- | Before, @argv@ was decoded with ASCII: @é@ was two undecodable bytes,
-- U+FFFD twice in the directive.
configArgvIsUtf8 :: IO ()
configArgvIsUtf8 = withFixture $ \run -> withTempDir $ \dir -> do
    (code, out, err) <- run [] dir (configPush "--marker \"$(printf '/srv/caf\\303\\251')\"") ""
    assertEqual ("exit code; stderr: " <> show err) ExitSuccess code
    assertBool ("the directive carries caf\\195\\169: " <> show out) ("\"/srv/caf\195\169\"" `ByteString.isInfixOf` out)

markDirective :: ByteString.ByteString -> ByteString.ByteString
markDirective path = "{\"tag\":\"DirMark\",\"contents\":\"" <> path <> "\"}"

-- | Before, the file-system encoding was ASCII and the node failed with
-- @recoverEncode@.
runUpNonAsciiPath :: IO ()
runUpNonAsciiPath = withFixture $ \run -> withTempDir $ \dir -> do
    let dirBytes = C8.pack dir
    (code, out, err) <- run [] dir "run up" (markDirective (dirBytes <> "/caf\195\169"))
    assertEqual ("exit code; stdout: " <> show out <> "; stderr: " <> show err) ExitSuccess code
    made <- doesFileExist (dir </> rawPath "caf\195\169")
    assertBool "the file is named caf\\195\\169" made

{- | A file name that is not UTF-8, given as an argument: @run up --plan@ with
a plan that does not parse. The error names the file, so the file was found
(its byte round-tripped), and prints that byte as @?@.
-}
nonUtf8FileName :: IO ()
nonUtf8FileName = withFixture $ \run -> withTempDir $ \dir -> do
    ByteString.writeFile (dir </> rawPath "plan\255") "not a plan"
    (code, out, err) <- run [] dir "run up --plan \"$(printf 'plan\\377')\"" (markDirective "unused")
    assertEqual ("exit code; stderr: " <> show err) (ExitFailure 1) code
    let said = out <> err
    assertBool ("the plan was read and failed to parse, its name printed with ?: " <> show said) ("failed to json-parse plan plan?:" `ByteString.isInfixOf` said)

{- | A child's argv: @run up@ of a push whose remote directory is @r\\303\\251@,
with stand-in @ssh@ and @rsync@ on @PATH@ that write their arguments down and
fail (and a @dpkg-query@ saying both are installed). Before, "System.Process" encoded a child's argv with the locale's
encoding, dropping what it cannot carry: under @LC_ALL=C@ the child got @r@.
-}
childArgvIsUtf8 :: IO ()
childArgvIsUtf8 = withFixture $ \run -> withTempDir $ \dir -> do
    let bin = dir </> "bin"
        logFile = dir </> "argv.log"
        fake = "#!/bin/sh\nfor a in \"$@\"; do printf '%s\\n' \"$a\"; done >> " <> logFile <> "\nexit 1\n"
        -- the push installs ssh and rsync first: say both are
        installed = "#!/bin/sh\nprintf 'installed|openssh-client|ssh-client\\ninstalled|rsync|\\n'\n"
    createDirectory bin
    mapM_ (\name -> writeExecutable (bin </> name) fake) ["ssh", "rsync"]
    writeExecutable (bin </> "dpkg-query") installed
    (code, directive, err) <- run [] dir (configPush "--marker /m --remote-dir \"$(printf 'r\\303\\251')\"") ""
    assertEqual ("config exit code; stderr: " <> show err) ExitSuccess code
    (_, out, err') <- run [("PATH", bin)] dir "run up" directive
    present <- doesFileExist logFile
    assertBool ("a stand-in ran; stdout: " <> show out <> "; stderr: " <> show err') present
    said <- ByteString.readFile logFile
    assertBool ("an argument holds r\\303\\251: " <> show said) ("r\195\169" `ByteString.isInfixOf` said)

{- | Before, the pump decoded in the locale's encoding and ended at the first
byte it could not decode; the pipe was no longer read, and a process writing
more than a pipe buffer after it blocked for ever. The process here writes a
@\\377@ line, then 256 KiB, then exits: it can only exit if the pipe is drained.
-}
daemonKeepsDraining :: IO ()
daemonKeepsDraining = do
    seen <- newIORef []
    let script = "printf '\\377\\n'; i=0; while [ $i -lt 4096 ]; do printf '%063d\\n' $i; i=$((i+1)); done; printf 'last\\n'"
        d = Daemon.defaultDaemon "console-spec-daemon" (proc "/bin/sh" ["-c", script])
        out l = atomicModifyIORef' seen (\ls -> (l : ls, ()))
    r <- timeout (20 * 1000000) (Daemon.runDaemon silent d out)
    case r of
        Nothing -> assertFailure "the process did not exit: its pipe stopped being drained"
        Just code -> assertEqual "exit code" ExitSuccess code
    ls <- reverse <$> readIORef seen
    case ls of
        first : _ -> assertEqual "the undecodable byte, as U+FFFD" "\65533" first
        [] -> assertFailure "no line read"
    assertBool "lines after it were read too" (length ls > 64)

probeIgnoresBytes :: IO ()
probeIgnoresBytes = do
    ok <- Readiness.runProbe (Readiness.ProbeCommand "/bin/sh" ["-c", "printf 'caf\\303\\251 \\377\\n'; printf '\\377' >&2"])
    assertBool "exit 0 is a pass, whatever the command printed" ok
