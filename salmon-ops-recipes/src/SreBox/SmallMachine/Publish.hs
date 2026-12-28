{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The other side of "SreBox.SmallMachine.Programs": from programs on this
machine to a directory that any HTTP server can serve as a registry
(@specs\/minimal-image.md@). Each file goes to @programs\/SHA256@, then the
signed declaration to @LABEL.json@, so that a machine never reads of a file
that is not there yet.
-}
module SreBox.SmallMachine.Publish (
    Source (..),
    SourceFile (..),
    Publication (..),
    publication,
    publish,
) where

import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), encode, object, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (UTCTime)
import GHC.Generics (Generic)
import System.Directory (copyFile, doesFileExist, getFileSize, removePathForcibly, renameFile)
import System.FilePath (takeDirectory, (</>))

import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Follow.Signature as Signature
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.Ref (mkRef)
import SreBox.MinimalImage (ImageSpec, strict)
import SreBox.SmallMachine.Programs

-- | A 'Program' whose files are still files here.
data Source = Source
    { source_version :: Text
    , source_files :: [SourceFile]
    , source_run :: ImageSpec
    , source_secrets :: [Text]
    , source_healthy_within_ms :: Int
    }
    deriving (Eq, Show)

data SourceFile = SourceFile
    { source_path :: FilePath
    , source_from :: FilePath
    , source_executable :: Bool
    }
    deriving (Eq, Show)

instance FromJSON Source where
    parseJSON = strict "the program" ["version", "files", "run", "secrets", "healthy_within_ms"] $ \o ->
        Source <$> o .: "version" <*> o .: "files" <*> o .: "run" <*> o .: "secrets" <*> o .: "healthy_within_ms"

instance ToJSON Source where
    toJSON s = object ["version" .= s.source_version, "files" .= s.source_files, "run" .= s.source_run, "secrets" .= s.source_secrets, "healthy_within_ms" .= s.source_healthy_within_ms]

instance FromJSON SourceFile where
    parseJSON = strict "a file" ["path", "from", "executable"] $ \o -> SourceFile <$> o .: "path" <*> o .: "from" <*> o .: "executable"

instance ToJSON SourceFile where
    toJSON f = object ["path" .= f.source_path, "from" .= f.source_from, "executable" .= f.source_executable]

-- | All that a publication does, digests and time included.
data Publication = Publication
    { pub_registry :: FilePath
    , pub_label :: Text
    , pub_key :: FilePath
    -- ^ the private key, read when the node runs
    , pub_document :: Value
    , pub_files :: [(Text, FilePath)]
    }
    deriving (Eq, Show, Generic)

instance FromJSON Publication
instance ToJSON Publication

-- | Looks at the files as they are now. 'Left': no machine would take it.
publication :: FilePath -> Text -> FilePath -> Text -> UTCTime -> [Source] -> IO (Either [Text] Publication)
publication registry label key ident now sources = do
    programs <- forM sources $ \s -> do
        files <- forM s.source_files $ \f -> do
            digest <- digestOf f.source_from
            size <- getFileSize f.source_from
            pure (ProgramFile f.source_path digest (fromIntegral size) f.source_executable, (digest, f.source_from))
        pure (Program s.source_version (map fst files) s.source_run s.source_secrets s.source_healthy_within_ms, map snd files)
    let doc = Follow.Document ident [Follow.SeedDirective (toJSON p) | (p, _) <- programs] (Just now)
        labelled = case toJSON doc of
            Object o -> Object (o <> labels)
            v -> v
        labels = case object ["label" .= label] of Object o -> o; _ -> mempty
        wrong = either (\w -> ["label: " <> w]) (const []) (Follow.mkLabel label) <> either id (const []) (declaration (Limits maxBound maxBound) doc)
    pure (if null wrong then Right (Publication registry label key labelled (Map.toList (Map.fromList (foldMap snd programs)))) else Left wrong)

digestOf :: FilePath -> IO Text
digestOf path = do
    bytes <- LByteString.readFile path
    pure $! Text.decodeUtf8 (Base16.encode (SHA256.hashlazy bytes))

publish :: Publication -> Op
publish p =
    op "publish-declaration" (deps (FS.sharedDir (FS.Directory p.pub_registry) : map file p.pub_files)) $ \actions ->
        actions
            { help = "signs the declaration of " <> p.pub_label <> " and puts it at " <> Text.pack target
            , notes = ["declaration: " <> Text.decodeUtf8 (LByteString.toStrict (encode p.pub_document)), "signed with the key in " <> Text.pack p.pub_key]
            , ref = mkRef "publish-declaration" target
            , check = do
                r <- try $ do
                    there <- LByteString.readFile target
                    key <- readKey
                    lbl <- label'
                    pure (Signature.verifyEnvelopeFor Signature.RefuseUnlabelled [Signature.trustsAnyLabel (Signature.publicKey key)] lbl there)
                pure $ case r of
                    Left (_ :: IOException) -> Failure "not there"
                    Right (Right inside) | Aeson.decode inside == Just p.pub_document -> Success
                    Right _ -> Failure "it says something else, or another key signed it"
            , up = do
                key <- readKey
                lbl <- label'
                signed <- either refuse pure =<< Signature.signDocumentFor key (Just lbl) (encode p.pub_document)
                LByteString.writeFile (target <> ".new") signed
                renameFile (target <> ".new") target
            , -- the files stay: other declarations may name them
              down = removePathForcibly target
            }
  where
    target = p.pub_registry </> Text.unpack p.pub_label <> ".json"
    readKey = either refuse pure =<< Signature.readPrivateKeyFile p.pub_key
    label' = either refuse pure (Follow.mkLabel p.pub_label)
    file (digest, from) =
        op "publish-file" (deps [FS.sharedDir (FS.Directory (takeDirectory (at digest)))]) $ \actions ->
            actions
                { help = "puts " <> Text.pack from <> " into the registry under its digest"
                , notes = ["sha256 " <> digest]
                , ref = mkRef "publish-file" (at digest)
                , check = do
                    there <- doesFileExist (at digest)
                    same <- if there then (== digest) <$> digestOf (at digest) else pure False
                    pure (if same then Success else Failure "not there")
                , up = do
                    copyFile from (at digest <> ".new")
                    found <- digestOf (at digest <> ".new")
                    if found == digest then renameFile (at digest <> ".new") (at digest) else refuse (Text.pack from <> " has changed since the declaration was made")
                }
    at digest = p.pub_registry </> "programs" </> Text.unpack digest

refuse :: Text -> IO a
refuse = throwIO . userError . Text.unpack
