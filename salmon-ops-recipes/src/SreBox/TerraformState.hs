{- | Reading Terraform outputs into typed seed values (step 1 of
@specs/terraform-integration.md@, the read-only "Model A").

Terraform is run by whoever already runs it; salmon only reads its
outputs, either from a captured @terraform -chdir=ROOT output -json > FILE@
('CapturedOutputs') or by running @terraform -chdir=ROOT output -json@
itself ('LiveWorkdir', step 3 of the spec). @output@ only reads the state:
nothing here runs @apply@, creates a workspace, or is an
'Salmon.Builtin.Extension.Op'. The one write is a workspace's selection:
a 'LiveWorkdir' with a workspace runs @terraform workspace select@ when the
root has another one selected, and selects that one back after reading
(see 'readOutputsWith'). It is derivation logic
for a 'Salmon.Op.Configure.Configure' step (@gen@), so a missing output is
an error at seed-to-directive time, before any node runs.

The naming contract is the spec's: a dependent asks for the names /it/
uses (@machine_ab_0_ip@) through an 'OutputsHandle', which maps them to
whatever the team's Terraform calls them, identity by default, so nobody
edits a @.tf@ file to be readable.

Sensitive outputs. @terraform output -json@ prints a @sensitive@ output's
value in clear, so a captured file is secret material and is handled like
any other pre-provisioned secret file, and a live run's standard output
is held in memory only, never reported and never quoted in an error.
'parseOutputs' keeps only the fact
that a sensitive output exists: its value is dropped and is not in
'Outputs', its 'Show', or any 'ReadError'. 'output' refuses it.
'sensitiveOutput' checks at @gen@ time that it exists and returns a
'SensitiveOutput', a reference (file and name, no value) that can travel
in a directive; 'readSensitive' reads the value from the file at @up@ or
@check@ time, wrapped in a 'Secret' whose 'Show' says nothing. No digest
of a value is computed anywhere.
-}
module SreBox.TerraformState (
    -- * Where outputs come from
    TerraformSource (..),
    OutputsHandle (..),
    capturedOutputs,
    renaming,
    sourceDescription,
    liveWorkdir,

    -- * Running @terraform output -json@
    terraformOutputArgs,
    terraformWorkspaceShowArgs,
    terraformWorkspaceSelectArgs,
    terraformEnv,
    workspaceNameProblem,

    -- * Reading
    Outputs,
    outputsHandle,
    outputNames,
    sensitiveNames,
    readOutputs,
    readOutputsWith,
    parseOutputs,

    -- * Looking outputs up
    output,
    sensitiveOutput,
    SensitiveOutput (..),
    readSensitive,
    readSensitiveWith,
    Secret,
    revealSecret,

    -- * Errors
    ReadError (..),
    renderReadError,
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (IOException, onException, try)
import Data.Char (isControl, isSpace)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Aeson
import qualified Data.ByteString as ByteString
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (..), proc)
import System.IO.Unsafe (unsafePerformIO)
import System.Process.ByteString (readCreateProcessWithExitCode)

-- | Where a root's outputs are read from.
data TerraformSource
    = -- | a @terraform output -json > FILE@ snapshot
      CapturedOutputs FilePath
    | {- | a Terraform root directory, read by running
      @terraform -chdir=DIR output -json@ each time the outputs are read
      (at @gen@, and again by 'readSensitive' at @up@\/@check@), in the
      workspace when one is given (selected with @terraform workspace
      select@, which must already exist: see 'readOutputsWith')
      -}
      LiveWorkdir FilePath (Maybe Text)
    deriving (Eq, Ord, Show)

-- | @{"captured_outputs": FILE}@, or @{"live_workdir": DIR}@ with an optional @"workspace"@.
instance ToJSON TerraformSource where
    toJSON (CapturedOutputs path) = Aeson.object ["captured_outputs" .= path]
    toJSON (LiveWorkdir dir ws) = Aeson.object (("live_workdir" .= dir) : maybe [] (\w -> ["workspace" .= w]) ws)

instance FromJSON TerraformSource where
    parseJSON = Aeson.withObject "TerraformSource" $ \o -> do
        captured <- o .:? "captured_outputs"
        live <- o .:? "live_workdir"
        ws <- o .:? "workspace"
        case (captured, live, ws) of
            (Just path, Nothing, Nothing) -> pure (CapturedOutputs path)
            (Nothing, Just dir, _) -> case ws >>= workspaceNameProblem of
                Just why -> fail (Text.unpack why)
                Nothing -> pure (LiveWorkdir dir ws)
            (Just _, Nothing, Just _) -> fail "\"workspace\" goes with \"live_workdir\", not with \"captured_outputs\""
            (Just _, Just _, _) -> fail "a Terraform source is either \"captured_outputs\" or \"live_workdir\", not both"
            (Nothing, Nothing, _) -> fail "a Terraform source needs \"captured_outputs\" (a file) or \"live_workdir\" (a root directory)"

{- | A root's outputs as a dependent sees them: the source, and a mapping
from the name salmon asks for to the name in the Terraform root. A name
not in the mapping is asked for as is.
-}
data OutputsHandle
    = OutputsHandle
    { handleSource :: TerraformSource
    , handleNames :: Map Text Text
    }
    deriving (Eq, Show)

instance ToJSON OutputsHandle where
    toJSON h = Aeson.object ["source" .= h.handleSource, "names" .= h.handleNames]

instance FromJSON OutputsHandle where
    parseJSON = Aeson.withObject "OutputsHandle" $ \o ->
        OutputsHandle <$> o .: "source" <*> o .:? "names" .!= Map.empty

-- | A captured file, every name asked for as is.
capturedOutputs :: FilePath -> OutputsHandle
capturedOutputs path = OutputsHandle (CapturedOutputs path) Map.empty

-- | A root read live, every name asked for as is.
liveWorkdir :: FilePath -> Maybe Text -> OutputsHandle
liveWorkdir dir ws = OutputsHandle (LiveWorkdir dir ws) Map.empty

-- | Ask for salmon's first name under Terraform's second one (the last pair wins).
renaming :: [(Text, Text)] -> OutputsHandle -> OutputsHandle
renaming pairs h = h{handleNames = Map.union (Map.fromList pairs) h.handleNames}

-- | How errors name the root: the path of the captured file, or the root directory and its workspace.
sourceDescription :: TerraformSource -> Text
sourceDescription (CapturedOutputs path) = "terraform outputs captured in " <> Text.pack path
sourceDescription (LiveWorkdir dir ws) =
    "terraform outputs of the root in " <> Text.pack dir <> maybe "" (\w -> " (workspace \"" <> w <> "\")") ws

-- | The arguments of @terraform@ that print a root's outputs: @-chdir=DIR output -json@.
terraformOutputArgs :: FilePath -> [String]
terraformOutputArgs dir = ["-chdir=" <> dir, "output", "-json"]

-- | @-chdir=DIR workspace show@: the workspace the root has selected.
terraformWorkspaceShowArgs :: FilePath -> [String]
terraformWorkspaceShowArgs dir = ["-chdir=" <> dir, "workspace", "show"]

{- | @-chdir=DIR workspace select WS@. Without @-or-create@: a workspace
that does not exist is an error, never created (workspace management is a
non-goal of @specs/terraform-integration.md@).
-}
terraformWorkspaceSelectArgs :: FilePath -> Text -> [String]
terraformWorkspaceSelectArgs dir ws = ["-chdir=" <> dir, "workspace", "select", Text.unpack ws]

{- | The environment every @terraform@ of a 'LiveWorkdir' runs in, from the
current one: unchanged without a workspace (an ambient @TF_WORKSPACE@ is
then honoured, as it would be for a human); with one, without
@TF_WORKSPACE@, which would override the selection (and makes
@terraform workspace select@ refuse to run).
-}
terraformEnv :: Maybe Text -> [(String, String)] -> Maybe [(String, String)]
terraformEnv Nothing _ = Nothing
terraformEnv (Just _) env = Just (filter ((/= "TF_WORKSPACE") . fst) env)

{- | Why a workspace name is refused before anything runs, if it is: an
empty one, one starting with @-@ (it would be read as a flag), or one
with a blank, a control character or a @/@ (Terraform refuses those too).
-}
workspaceNameProblem :: Text -> Maybe Text
workspaceNameProblem ws
    | Text.null ws = Just "the workspace name is empty"
    | "-" `Text.isPrefixOf` ws = Just ("the workspace name " <> shown <> " starts with '-'")
    | Text.any (\c -> isSpace c || isControl c || c == '/') ws = Just ("the workspace name " <> shown <> " has a blank, a control character or a '/'")
    | otherwise = Nothing
  where
    shown = Text.pack (show ws)

{- | Serialises the select, read, select-back sequences of this process, so
two reads of one root in different workspaces cannot interleave. Another
process (or a human) selecting in the same root meanwhile is not excluded.
-}
liveLock :: MVar ()
liveLock = unsafePerformIO (newMVar ())
{-# NOINLINE liveLock #-}

terraformName :: OutputsHandle -> Text -> Text
terraformName h asked = Map.findWithDefault asked asked h.handleNames

data Entry = Plain Value | Sensitive
    deriving (Eq, Show)

{- | A parsed outputs document. A sensitive output's value is not kept, so
this 'Show' is safe to print.
-}
data Outputs
    = Outputs
    { outputsHandle :: OutputsHandle
    , outputsEntries :: Map Text Entry
    }
    deriving (Eq, Show)

-- | Every output name in the document (Terraform's names).
outputNames :: Outputs -> [Text]
outputNames = Map.keys . (.outputsEntries)

-- | The names of the outputs marked @sensitive@ (Terraform's names).
sensitiveNames :: Outputs -> [Text]
sensitiveNames o = [k | (k, Sensitive) <- Map.toList o.outputsEntries]

{- | Why outputs could not be read or an output could not be had. Nothing
here carries an output's value, nor the document's text: the rendered
error is public.
-}
data ReadError
    = -- | the file could not be read (the reason is the IO error's), or a live @terraform@ (@workspace show@, @workspace select@ or @output -json@) could not be run or failed (which one, its exit code and stderr, never its stdout), or the workspace name was refused
      CannotRead TerraformSource Text
    | -- | the file is not JSON at all (the parser's message is not kept: it may quote the file)
      NotJson TerraformSource
    | -- | JSON, but not the shape @terraform output -json@ prints; the reason names at most an output
      NotOutputs TerraformSource Text
    | -- | no output under that name: salmon's name, then Terraform's
      MissingOutput TerraformSource Text Text
    | -- | 'output' was asked for a @sensitive@ one: use 'sensitiveOutput'
      SensitiveRefused TerraformSource Text Text
    | -- | the value does not decode as asked; the decoder's message for a non-sensitive output, none for a sensitive one
      WrongType TerraformSource Text Text (Maybe Text)
    deriving (Eq, Show)

renderReadError :: ReadError -> Text
renderReadError err = case err of
    CannotRead src@(CapturedOutputs _) why -> sourceDescription src <> ": cannot read the file: " <> why
    CannotRead src@(LiveWorkdir _ _) why -> sourceDescription src <> ": cannot read the outputs: " <> why
    NotJson src -> sourceDescription src <> ": not JSON"
    NotOutputs src why -> sourceDescription src <> ": not a `terraform output -json` document: " <> why
    MissingOutput src asked tf -> sourceDescription src <> ": no output " <> named asked tf
    SensitiveRefused src asked tf ->
        sourceDescription src <> ": output " <> named asked tf <> " is sensitive; read it with sensitiveOutput/readSensitive"
    WrongType src asked tf why ->
        sourceDescription src <> ": output " <> named asked tf <> " does not have the expected type" <> maybe "" (": " <>) why
  where
    named asked tf
        | asked == tf = quoted asked
        | otherwise = quoted tf <> " (asked for as " <> quoted asked <> ")"
    quoted t = "\"" <> t <> "\""

-- | Read and parse the handle's outputs: its captured file, or a live @terraform output -json@ (the @terraform@ on @PATH@).
readOutputs :: OutputsHandle -> IO (Either ReadError Outputs)
readOutputs = readOutputsWith "terraform"

{- | 'readOutputs' with the program to run for a 'LiveWorkdir' (a path, or a name looked up on @PATH@).

A 'LiveWorkdir' with a workspace: @terraform workspace show@; when that is
another workspace, @terraform workspace select WS@ (a workspace that does
not exist is an error naming it, and is not created); @terraform output
-json@; then @terraform workspace select@ of the one that was selected
before, whether or not the read succeeded. When the workspace is already
selected nothing is selected at all, so nothing in the root is written.
Every one of these runs without @TF_WORKSPACE@ and with an empty, closed
standard input, and the workspace name is checked first
('workspaceNameProblem'). Without a workspace, only @output -json@ runs.
-}
readOutputsWith :: FilePath -> OutputsHandle -> IO (Either ReadError Outputs)
readOutputsWith program h = do
    r <- readSource program h.handleSource
    pure (r >>= parseOutputs h)

{- | The bytes of a source. A live run's failure is 'CannotRead' with the
exit code and what @terraform@ wrote on its standard error (its
diagnostics, cut to 'stderrKept' characters); its standard output, which
holds sensitive values in clear, is in no error.
-}
readSource :: FilePath -> TerraformSource -> IO (Either ReadError ByteString.ByteString)
readSource _ src@(CapturedOutputs path) = do
    r <- try (ByteString.readFile path)
    pure $ case r of
        Left (e :: IOException) -> Left (CannotRead src (Text.pack (show e)))
        Right bytes -> Right bytes
readSource program src@(LiveWorkdir dir Nothing) = do
    env <- getEnvironment
    either (Left . CannotRead src) Right <$> runTerraform program (terraformEnv Nothing env) "output -json" (terraformOutputArgs dir)
readSource program src@(LiveWorkdir dir (Just ws)) = case workspaceNameProblem ws of
    Just why -> pure (Left (CannotRead src why))
    Nothing -> withMVar liveLock $ \() -> do
        env <- terraformEnv (Just ws) <$> getEnvironment
        let run what = runTerraform program env what
            output' = run "output -json" (terraformOutputArgs dir)
            select what w = run what (terraformWorkspaceSelectArgs dir w)
        shown <- run "workspace show" (terraformWorkspaceShowArgs dir)
        r <- case Text.strip . Text.decodeUtf8With Text.lenientDecode <$> shown of
            Left why -> pure (Left why)
            Right before
                | before == ws -> output'
                | Just why <- workspaceNameProblem before ->
                    pure (Left ("terraform workspace show: " <> why <> "; nothing was selected"))
                | otherwise -> do
                    let back = select ("workspace select " <> before <> " (back)") before
                    selected <- select "workspace select" ws `onException` back
                    case selected of
                        Left why -> pure (Left why)
                        Right _ -> do
                            out <- output' `onException` back
                            restored <- back
                            pure $ case (out, restored) of
                                (_, Right _) -> out
                                (Right _, Left why) -> Left ("the outputs were read, but the root's workspace could not be selected back: " <> why)
                                (Left why, Left why') -> Left (why <> "; and the root's workspace could not be selected back: " <> why')
        pure (either (Left . CannotRead src) Right r)

{- | Run @terraform@ with the given arguments, an empty and closed standard
input and the given environment. Its standard output on success; on a
failure, what failed (WHAT names the subcommand), with the exit code and
the end of its standard error, never its standard output.
-}
runTerraform :: FilePath -> Maybe [(String, String)] -> Text -> [String] -> IO (Either Text ByteString.ByteString)
runTerraform program env what args = do
    r <- try (readCreateProcessWithExitCode (proc program args){env = env} "")
    pure $ case r of
        Left (e :: IOException) -> Left ("cannot run " <> Text.pack program <> ": " <> Text.pack (show e))
        Right (ExitSuccess, out, _) -> Right out
        Right (ExitFailure n, _, err) ->
            Left (Text.pack program <> " " <> what <> " exited with code " <> Text.pack (show n) <> diagnostics err)
  where
    diagnostics err = case Text.strip (Text.decodeUtf8With Text.lenientDecode err) of
        "" -> ""
        t -> ": " <> Text.takeEnd stderrKept t

-- | How much of a failed @terraform@'s standard error an error keeps (its end).
stderrKept :: Int
stderrKept = 2000

{- | Parse the bytes of a @terraform output -json@ document: an object of
outputs, each an object with a boolean @sensitive@ and a @value@ (and a
@type@, not used). A missing @sensitive@ is refused rather than taken as
false, since it is what tells a secret apart.
-}
parseOutputs :: OutputsHandle -> ByteString.ByteString -> Either ReadError Outputs
parseOutputs h bytes = do
    doc <- maybe (Left (NotJson src)) Right (Aeson.decodeStrict bytes)
    top <- case doc of
        Object o -> Right o
        _ -> Left (NotOutputs src "the document is not an object of outputs")
    entries <- traverse entry (KeyMap.toList top)
    pure (Outputs h (Map.fromList entries))
  where
    src = h.handleSource
    entry (k, v) = do
        let name = Key.toText k
            bad why = Left (NotOutputs src ("output \"" <> name <> "\": " <> why))
        o <- case v of
            Object o -> Right o
            _ -> bad "not an object"
        sensitive <- case KeyMap.lookup "sensitive" o of
            Just (Bool b) -> Right b
            Just _ -> bad "\"sensitive\" is not a boolean"
            Nothing -> bad "no \"sensitive\" field"
        value <- maybe (bad "no \"value\" field") Right (KeyMap.lookup "value" o)
        pure (name, if sensitive then Sensitive else Plain value)

{- | A non-sensitive output decoded as @a@, by salmon's name. A missing
output, a sensitive one and one of another type are errors naming the
output and the root.
-}
output :: (FromJSON a) => Text -> Outputs -> Either ReadError a
output asked o =
    case Map.lookup tf o.outputsEntries of
        Nothing -> Left (MissingOutput src asked tf)
        Just Sensitive -> Left (SensitiveRefused src asked tf)
        Just (Plain v) -> case Aeson.parseEither parseJSON v of
            Left why -> Left (WrongType src asked tf (Just (Text.pack why)))
            Right a -> Right a
  where
    src = o.outputsHandle.handleSource
    tf = terraformName o.outputsHandle asked

{- | Where to read a secret output from at @up@ time: the source and the
name, never the value. It is meant to travel in a directive.
-}
data SensitiveOutput
    = SensitiveOutput
    { sensitiveSource :: TerraformSource
    , sensitiveAsked :: Text
    , sensitiveTerraformName :: Text
    }
    deriving (Eq, Show)

instance ToJSON SensitiveOutput where
    toJSON s =
        Aeson.object
            [ "source" .= s.sensitiveSource
            , "asked" .= s.sensitiveAsked
            , "terraform_name" .= s.sensitiveTerraformName
            ]

instance FromJSON SensitiveOutput where
    parseJSON = Aeson.withObject "SensitiveOutput" $ \o ->
        SensitiveOutput <$> o .: "source" <*> o .: "asked" <*> o .: "terraform_name"

{- | Check, at @gen@ time, that an output exists, and refer to it without
its value. A non-sensitive output may be taken this way too (it is then
treated as a secret).
-}
sensitiveOutput :: Text -> Outputs -> Either ReadError SensitiveOutput
sensitiveOutput asked o
    | Map.member tf o.outputsEntries = Right (SensitiveOutput src asked tf)
    | otherwise = Left (MissingOutput src asked tf)
  where
    src = o.outputsHandle.handleSource
    tf = terraformName o.outputsHandle asked

-- | A secret value. 'Show' does not show it; take it out with 'revealSecret'.
newtype Secret a = Secret a

instance Show (Secret a) where
    show _ = "<sensitive terraform output>"

revealSecret :: Secret a -> a
revealSecret (Secret a) = a

{- | Read a 'SensitiveOutput''s value from its source, for @up@ or @check@
(a 'LiveWorkdir' runs @terraform output -json@ again).
A type mismatch says only that it is one, not what the decoder said.
-}
readSensitive :: (FromJSON a) => SensitiveOutput -> IO (Either ReadError (Secret a))
readSensitive = readSensitiveWith "terraform"

-- | 'readSensitive' with the program to run for a 'LiveWorkdir'.
readSensitiveWith :: (FromJSON a) => FilePath -> SensitiveOutput -> IO (Either ReadError (Secret a))
readSensitiveWith program s = do
    r <- readSource program src
    pure $ do
        bytes <- r
        doc <- maybe (Left (NotJson src)) Right (Aeson.decodeStrict bytes)
        top <- case doc of
            Object top -> Right top
            _ -> Left (NotOutputs src "the document is not an object of outputs")
        entry <- case KeyMap.lookup (Key.fromText tf) top of
            Nothing -> Left (MissingOutput src asked tf)
            Just (Object e) -> Right e
            Just _ -> Left (NotOutputs src ("output \"" <> tf <> "\": not an object"))
        v <- maybe (Left (NotOutputs src ("output \"" <> tf <> "\": no \"value\" field"))) Right (KeyMap.lookup "value" entry)
        case Aeson.parseMaybe parseJSON v of
            Nothing -> Left (WrongType src asked tf Nothing)
            Just a -> Right (Secret a)
  where
    src = s.sensitiveSource
    asked = s.sensitiveAsked
    tf = s.sensitiveTerraformName
