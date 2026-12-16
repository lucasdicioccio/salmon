{- | Reading Terraform outputs into typed seed values (step 1 of
@specs/terraform-integration.md@, the read-only "Model A").

Terraform is run by whoever already runs it; salmon only reads a captured
@terraform -chdir=ROOT output -json > FILE@. Nothing here runs @terraform@,
is an 'Salmon.Builtin.Extension.Op', or writes anything: it is derivation
logic for a 'Salmon.Op.Configure.Configure' step (@gen@), so a missing
output is an error at seed-to-directive time, before any node runs.

The naming contract is the spec's: a dependent asks for the names /it/
uses (@machine_ab_0_ip@) through an 'OutputsHandle', which maps them to
whatever the team's Terraform calls them, identity by default, so nobody
edits a @.tf@ file to be readable.

Sensitive outputs. @terraform output -json@ prints a @sensitive@ output's
value in clear, so a captured file is secret material and is handled like
any other pre-provisioned secret file. 'parseOutputs' keeps only the fact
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

    -- * Reading
    Outputs,
    outputsHandle,
    outputNames,
    sensitiveNames,
    readOutputs,
    parseOutputs,

    -- * Looking outputs up
    output,
    sensitiveOutput,
    SensitiveOutput (..),
    readSensitive,
    Secret,
    revealSecret,

    -- * Errors
    ReadError (..),
    renderReadError,
) where

import Control.Exception (IOException, try)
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

-- | Where a root's outputs are read from. Only a captured file for now; a
-- live @terraform output -json@ is a later step of the spec.
newtype TerraformSource
    = -- | a @terraform output -json > FILE@ snapshot
      CapturedOutputs FilePath
    deriving (Eq, Ord, Show)

instance ToJSON TerraformSource where
    toJSON (CapturedOutputs path) = Aeson.object ["captured_outputs" .= path]

instance FromJSON TerraformSource where
    parseJSON = Aeson.withObject "TerraformSource" $ \o -> CapturedOutputs <$> o .: "captured_outputs"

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

-- | Ask for salmon's first name under Terraform's second one (the last pair wins).
renaming :: [(Text, Text)] -> OutputsHandle -> OutputsHandle
renaming pairs h = h{handleNames = Map.union (Map.fromList pairs) h.handleNames}

-- | How errors name the root: the path of the captured file.
sourceDescription :: TerraformSource -> Text
sourceDescription (CapturedOutputs path) = "terraform outputs captured in " <> Text.pack path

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
    = -- | the file could not be read (the reason is the IO error's)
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
    CannotRead src why -> sourceDescription src <> ": cannot read the file: " <> why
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

-- | Read and parse the handle's captured file.
readOutputs :: OutputsHandle -> IO (Either ReadError Outputs)
readOutputs h = do
    r <- readSource h.handleSource
    pure (r >>= parseOutputs h)

readSource :: TerraformSource -> IO (Either ReadError ByteString.ByteString)
readSource src@(CapturedOutputs path) = do
    r <- try (ByteString.readFile path)
    pure $ case r of
        Left (e :: IOException) -> Left (CannotRead src (Text.pack (show e)))
        Right bytes -> Right bytes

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

{- | Read a 'SensitiveOutput''s value from its source, for @up@ or @check@.
A type mismatch says only that it is one, not what the decoder said.
-}
readSensitive :: (FromJSON a) => SensitiveOutput -> IO (Either ReadError (Secret a))
readSensitive s = do
    r <- readSource src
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
