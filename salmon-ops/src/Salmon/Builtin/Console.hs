{-# LANGUAGE TypeApplications #-}

{- | What a salmon binary writes and reads in: UTF-8, whatever the locale
(the owner's answers on PRs 455 and 458, 2026-12-21).

GHC gives @stdout@, @stderr@ and @stdin@ the locale's encoding, decodes the
command line and file names with the locale's encoding too, and makes a
character the encoding cannot carry an exception. Under a non-UTF-8 locale
(@LANG=C@, @LC_ALL=POSIX@: the default of many container images) the first
non-ASCII character printed — a path, an @apt-get@ line streamed from a
node ("Salmon.Builtin.NodeLog") — threw @commitBuffer: invalid argument
(cannot encode character …)@ out of the reporter; when the line was a node's
streamed output the throw happened inside that node's @up@, so the node
failed (#445). And a directive path such as @\/srv\/ré@ could not be opened
(@recoverEncode@), because the file-system encoding was ASCII.

'setupConsole' is the one place this is set. It is called once per process,
before the command line is read: by 'Salmon.Builtin.CommandLine.parseCommandLine',
which every binary's @main@ reads its command with, and by
'Salmon.Builtin.RoleSupervisor.roleMainWith'. It must come before the
command line is read because GHC decodes @argv@ with the file-system
encoding of the moment 'System.Environment.getArgs' is called, not once at
start-up.

* @stdout@ and @stderr@: @UTF-8\/\/TRANSLIT@. Every character is written as
  its UTF-8 bytes. The one thing UTF-8 cannot carry is a lone surrogate,
  which is how GHC holds a byte of a file name that is not UTF-8 (below);
  it prints as @?@ instead of throwing. Under a UTF-8 locale no byte
  changes, except that lone surrogate, which used to throw.
* @stdin@ (@run serve@'s seed lines): @UTF-8\/\/ROUNDTRIP@, the encoding the
  command line is now decoded with, so a seed line reads exactly like the
  same seed given as arguments, and a byte that is not UTF-8 neither kills
  the command channel nor changes: it is kept as a lone surrogate, and a
  path holding it opens the same file. The directive of @run up@ is read as
  bytes and is untouched by this.
* The file-system encoding (file names, this process's @argv@ and
  environment) and the foreign encoding (what "System.Process" encodes a
  child's argv with, and any C string handed to a foreign library):
  @UTF-8\/\/ROUNDTRIP@. Before, a child's argv was encoded with the locale's
  encoding and GHC's default foreign failure mode, which drops what it
  cannot encode: under @LANG=C@, @mkdir \/srv\/ré@ ran as @mkdir \/srv\/r@,
  silently, and a file name's stray byte was dropped under any locale. A file name that
  is not valid UTF-8 round-trips: each undecodable byte becomes a lone
  surrogate in the 'String' (U+DC80 to U+DCFF), and encoding that 'String'
  gives the original byte back, so salmon opens, lists and removes the
  right file. Printed, that byte is @?@ (TRANSLIT, above). Turned into
  'Data.Text.Text' (a seed field of type @Text@, any JSON directive) it is
  U+FFFD: a directive cannot carry a file name that is not UTF-8.

Not changed: the locale encoding itself ('GHC.IO.Encoding.setLocaleEncoding'),
which every other handle is opened with: file contents a node reads or
writes as 'String' or with "Data.Text.IO", sockets (the @--listen@ socket's
lines) and child pipes salmon reads as text. Most child output is read as
bytes and decoded as lenient UTF-8 already.
-}
module Salmon.Builtin.Console (
    setupConsole,
    outputEncoding,
    inputEncoding,
    fileNameEncoding,
    prepareOutputHandle,
    prepareInputHandle,
) where

import Control.Exception (IOException, try)
import Control.Monad (void)
import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding)
import System.IO (Handle, TextEncoding, hSetEncoding, mkTextEncoding, stderr, stdin, stdout)

-- | The file-system and foreign encodings, then 'prepareOutputHandle' on
-- @stdout@ and @stderr@ and 'prepareInputHandle' on @stdin@. Call it once,
-- before the command line is read.
setupConsole :: IO ()
setupConsole = do
    names <- fileNameEncoding
    setFileSystemEncoding names
    setForeignEncoding names
    prepareOutputHandle stdout
    prepareOutputHandle stderr
    prepareInputHandle stdin

-- | What a handle a person reads is written in: UTF-8, a lone surrogate
-- (a non-UTF-8 file name's byte) written as @?@.
outputEncoding :: IO TextEncoding
outputEncoding = mkTextEncoding "UTF-8//TRANSLIT"

-- | What salmon reads command lines from @stdin@ with: UTF-8, a byte that is
-- not UTF-8 kept as a lone surrogate, like 'fileNameEncoding'.
inputEncoding :: IO TextEncoding
inputEncoding = mkTextEncoding "UTF-8//ROUNDTRIP"

-- | File names, @argv@ (this process's and its children's) and the
-- environment: UTF-8, a byte that is not UTF-8 kept as a lone surrogate and
-- given back as the same byte.
fileNameEncoding :: IO TextEncoding
fileNameEncoding = mkTextEncoding "UTF-8//ROUNDTRIP"

-- | Give an output handle 'outputEncoding'. A handle that is closed or not a
-- text handle keeps what it had.
prepareOutputHandle :: Handle -> IO ()
prepareOutputHandle = setWith outputEncoding

-- | Give an input handle 'inputEncoding'. Same fallback.
prepareInputHandle :: Handle -> IO ()
prepareInputHandle = setWith inputEncoding

setWith :: IO TextEncoding -> Handle -> IO ()
setWith mk h = do
    enc <- mk
    void (try @IOException (hSetEncoding h enc))
