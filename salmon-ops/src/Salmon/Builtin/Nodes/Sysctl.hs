module Salmon.Builtin.Nodes.Sysctl where

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Control.Exception (IOException, try)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.IO.Exception (ExitCode (..))

import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess, proc)

-------------------------------------------------------------------------------
data Report
    = RunSysctl !SysctlCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

data Setting
    = Setting
    { settingKey :: Text
    , settingValue :: Text
    }
    deriving (Show)

{- | Idempotently sets a runtime kernel parameter (e.g. @net.ipv4.ip_forward@).

'check' reads the value back (@sysctl -n KEY@) and compares it with the
wanted one ('compareReadBack'): 'Success' when they agree, so a satisfied node
is not re-applied by @run up@; 'Failure' when they differ.

The read-back is what notices a key @sysctl -w@ ignored. With @\/proc\/sys@
mounted read-only (a container's default, or one joining another's network
namespace) procps prints @setting key "...", ignoring: Read-only file
system@ on stderr, @KEY = VALUE@ on stdout, and exits 0, so 'up' completes
while nothing changed. 'up' is left as it is and does not throw on such a
mismatch (the owner's choice): the pass reports the node done, and the next
look at its 'check' (the following @run up@, or @run serve@'s re-checks)
says 'Failure'.
-}
set :: Reporter Report -> Track' (Binary "sysctl") -> Setting -> Op
set = setVia id

{- | 'set', with every process the node starts (the @sysctl -w@ of 'up' and
the @sysctl -n@ of 'check') passed through a wrapper first. 'set' is
@setVia id@. The tests use it to run both inside a disposable container
(@podman exec NAME sysctl ...@) and never on the host; the node's 'ref',
'help' and 'notes' do not depend on the wrapper.
-}
setVia :: (CreateProcess -> CreateProcess) -> Reporter Report -> Track' (Binary "sysctl") -> Setting -> Op
setVia wrap r sysctl s =
    withBinary sysctl (wrapCommand wrap sysctlcommand) cmd $ \apply ->
        op "sysctl-set" nodeps $ \actions ->
            actions
                { help = mconcat ["sets kernel parameter ", s.settingKey, " = ", s.settingValue]
                , ref = mkRef "sysctl-set" s.settingKey
                , check = checkSetting wrap s
                , up = apply r'
                }
  where
    r' = contramap (RunSysctl cmd) r
    cmd = Set s

wrapCommand :: (CreateProcess -> CreateProcess) -> Command x a -> Command x a
wrapCommand wrap (Command f) = Command (wrap . f)

data SysctlCommand
    = Set Setting
    deriving (Show)

sysctlcommand :: Command "sysctl" SysctlCommand
sysctlcommand = Command $ \cmd -> case cmd of
    (Set s) ->
        proc
            "sysctl"
            [ "-w"
            , Text.unpack (s.settingKey <> "=" <> s.settingValue)
            ]

-- | @sysctl -n KEY@: the value alone, as sysctl prints it.
readCommand :: Text -> CreateProcess
readCommand key = proc "sysctl" ["-n", Text.unpack key]

{- | The 'check' of 'set': runs 'readCommand' (through the wrapper) with an
empty standard input and hands its exit code and output to 'compareReadBack'.
A @sysctl@ that cannot be started at all is 'Unknown', like any other failed
read.
-}
checkSetting :: (CreateProcess -> CreateProcess) -> Setting -> IO CheckResult
checkSetting wrap s = do
    res <- try (readCreateProcessWithExitCode (wrap (readCommand s.settingKey)) "")
    pure $ case res of
        Left (_ :: IOException) -> Unknown
        Right (code, out, _err) -> compareReadBack s code (Text.decodeUtf8With Text.lenientDecode out)

{- | Compares @sysctl -n@'s answer with the wanted value.

* Exit 0, same words: 'Success'. Values are compared word by word
  ('normaliseValue'), because sysctl separates the fields of a multi-value key
  with a tab (@net.ipv4.ip_local_port_range@ prints @32768\\t60999@) while a
  'Setting' is usually written with a space, and the output ends in a newline.
  Nothing else is normalised: a value the kernel prints differently from how it
  was written (@01@ for @1@, a hex number) never matches, and the node is
  re-applied on every pass, which is what it did before it had a check.
* Exit 0, different words: 'Failure', naming the key, the value read and the
  value wanted (a kernel parameter is not a secret; the wanted value is in
  'help' already).
* Exit non-zero (no such key: an interface not created yet, a module not
  loaded; a key that cannot be read): 'Unknown'. The check ran and could not
  tell. In @run up@ 'Unknown' runs 'up' exactly as 'Failure' does, and 'up'
  then fails loudly on a key that does not exist, so nothing is hidden. Under
  @run serve@ 'Unknown' restarts nothing, where a 'Failure' would re-apply a
  key that cannot be looked at (a write-only key such as
  @net.ipv4.route.flush@) on every re-check.
-}
compareReadBack :: Setting -> ExitCode -> Text -> CheckResult
compareReadBack s code out = case code of
    ExitFailure _ -> Unknown
    ExitSuccess
        | normaliseValue out == normaliseValue s.settingValue -> Success
        | otherwise ->
            Failure $
                mconcat
                    [ "kernel parameter "
                    , s.settingKey
                    , " is "
                    , Text.unwords (normaliseValue out)
                    , ", wanted "
                    , Text.unwords (normaliseValue s.settingValue)
                    ]

-- | A value as its whitespace-separated words: tabs, runs of spaces and the trailing newline do not count.
normaliseValue :: Text -> [Text]
normaliseValue = Text.words
