{-# LANGUAGE FlexibleContexts #-}
{- | The programs a signed declaration names, for a machine that follows it
(@specs\/minimal-image.md@, "A machine that runs what a declaration names"):
what may be declared, which version of a program is to run, and what is said of
it. Pure; "SreBox.SmallMachine.Keeper" acts.
-}
module SreBox.SmallMachine.Programs (
    -- * What is declared
    Program (..),
    ProgramFile (..),
    programName,
    programId,
    programSize,
    programProblems,
    Limits (..),
    declaration,
    isProgram,

    -- * Which version runs
    Kept (..),
    Refusal (..),
    Mode (..),
    Outcome (..),
    choose,
    after,
    inUse,

    -- * What is said
    Seen (..),
    RefusedDeclaration (..),
    machineValue,
) where

import Control.Monad (unless)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, (.:), (.=))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Base16 as Base16
import Data.Char (isDigit)
import Data.Either (partitionEithers)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time.Clock (UTCTime)
import System.FilePath (takeDirectory)

import qualified Salmon.Actions.Follow as Follow
import Salmon.Actions.Follow.Signature (canonicalBytes)
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as Protocol
import SreBox.MinimalImage (ImageSpec (..), Job (..), Status (..), placeProblems, specProblems, strict, within)

-------------------------------------------------------------------------------
-- What is declared

data Program = Program
    { program_version :: Text
    -- ^ the publisher's own word for it
    , program_files :: [ProgramFile]
    , program_run :: ImageSpec
    -- ^ as an image declares its one job; its name is the program's
    , program_secrets :: [Text]
    -- ^ which of the machine's secrets it is given, by name
    , program_healthy_within_ms :: Int
    -- ^ a new version that is not well by then goes back to the one before
    }
    deriving (Eq, Show)

data ProgramFile = ProgramFile
    { pfile_path :: FilePath
    -- ^ where the program finds it, below @\/job@
    , pfile_sha256 :: Text
    -- ^ and with this the registry
    , pfile_size :: Int
    , pfile_executable :: Bool
    }
    deriving (Eq, Show)

instance ToJSON Program where
    toJSON p =
        object
            [ "salmon-program" .= (1 :: Int)
            , "version" .= p.program_version
            , "files" .= p.program_files
            , "run" .= p.program_run
            , "secrets" .= p.program_secrets
            , "healthy_within_ms" .= p.program_healthy_within_ms
            ]

instance FromJSON Program where
    parseJSON = strict "the program" ["salmon-program", "version", "files", "run", "secrets", "healthy_within_ms"] $ \o -> do
        v <- o .: "salmon-program"
        unless (v == (1 :: Int)) $ fail "salmon-program: only version 1 is known"
        Program <$> o .: "version" <*> o .: "files" <*> o .: "run" <*> o .: "secrets" <*> o .: "healthy_within_ms"

instance ToJSON ProgramFile where
    toJSON f = object ["path" .= f.pfile_path, "sha256" .= f.pfile_sha256, "size" .= f.pfile_size, "executable" .= f.pfile_executable]

instance FromJSON ProgramFile where
    parseJSON = strict "a file" ["path", "sha256", "size", "executable"] $ \o ->
        ProgramFile <$> o .: "path" <*> o .: "sha256" <*> o .: "size" <*> o .: "executable"

-- | Whether a directive is one of these.
isProgram :: Value -> Bool
isProgram v = case v of
    Object o -> KeyMap.member "salmon-program" o
    _ -> False

programName :: Program -> Text
programName p = p.program_run.image_name

-- | Another declaration is another version, whatever it calls itself.
programId :: Program -> Text
programId = Text.decodeUtf8 . Base16.encode . SHA256.hashlazy . canonicalBytes . toJSON

programSize :: Program -> Int
programSize p = sum [f.pfile_size | f <- p.program_files]

-- | Why it cannot be run, on whatever machine; empty when it can.
programProblems :: Program -> [Text]
programProblems p =
    concat
        [ specProblems p.program_run
        , ["the name cannot be a slot of PID 1's" | not (Protocol.validSlotName name) || name `elem` Protocol.reservedSlots]
        , ["version: 1 to 80 printable characters" | Text.null p.program_version || Text.length p.program_version > 80 || Text.any (\c -> c < ' ' || c > '~') p.program_version]
        , foldMap file p.program_files
        , ["at most 1000 files" | length p.program_files > 1000]
        , ["two files at " <> Text.pack f | f <- twice paths]
        , ["a file and a directory at " <> Text.pack f | f <- paths, f `elem` concatMap above paths]
        , ["the program " <> a <> " is not among the files, or cannot be run" | a <- take 1 job.job_argv, a `notElem` [Text.pack f.pfile_path | f <- p.program_files, f.pfile_executable]]
        , foldMap (within "port, below those the kernel hands out," 1024 32767) job.job_port
        , ["status: the machine has a sink, a program has none" | isJust p.program_run.image_status.status_sink]
        , ["secrets: the same one twice" | not (null (twice p.program_secrets))]
        , ["secret " <> s <> ": not a name of one" | s <- p.program_secrets, Text.null s || "." `Text.isPrefixOf` s || Text.any (`elem` ("/\NUL" :: String)) s]
        , within "healthy_within_ms" 100 600000 p.program_healthy_within_ms
        ]
  where
    name = programName p
    job = p.program_run.image_job
    paths = map (.pfile_path) p.program_files
    above = takeWhile (/= "/") . drop 1 . iterate takeDirectory
    file :: ProgramFile -> [Text]
    file f =
        ["file " <> Text.pack f.pfile_path <> ": " <> why | why <- placeProblems [] f.pfile_path]
            <> ["file " <> Text.pack f.pfile_path <> ": sha256 is not 64 lowercase hex digits" | Text.length f.pfile_sha256 /= 64 || not (Text.all (\c -> isDigit c || c `elem` ("abcdef" :: String)) f.pfile_sha256)]
            <> within ("file " <> Text.pack f.pfile_path <> ": size") 0 (2 ^ (40 :: Int)) f.pfile_size

twice :: (Ord a) => [a] -> [a]
twice xs = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(x, 1) | x <- xs]))

-- | What a machine has for programs.
data Limits = Limits
    { limit_space :: Int
    -- ^ for the files of a declaration
    , limit_memory :: Int
    -- ^ for the programs and their files, which are in memory too
    }
    deriving (Eq, Show)

{- | The programs of a document, or every reason why it is not one for this
machine. A part of a document is never taken: what it says holds as a whole.
-}
declaration :: Limits -> Follow.Document -> Either [Text] [Program]
declaration limits doc = case (concat bad <> whole, good) of
    ([], ps) -> Right ps
    (whys, _) -> Left whys
  where
    (bad, good) = partitionEithers (zipWith seed [0 :: Int ..] doc.docSeeds)
    seed i entry = either (Left . map (("seeds[" <> tshow i <> "]: ") <>)) Right $ case entry of
        Follow.SeedDirective v -> case parseEither parseJSON v of
            Left why -> Left [Text.pack why]
            Right p -> case programProblems p of
                [] -> Right p
                whys -> Left [programName p <> ": " <> w | w <- whys]
        Follow.SeedWords _ -> Left ["not a program"]
    whole =
        concat
            [ ["published: missing, so that an older document could not be told from a newer" | isNothing doc.docPublished]
            , ["two programs are named " <> n | n <- twice (map programName good)]
            , ["two programs have the user " <> tshow u | u <- twice [p.program_run.image_job.job_uid | p <- good]]
            , ["two programs have the port " <> tshow q | q <- twice (mapMaybe (\p -> p.program_run.image_job.job_port) good)]
            , ["too large: " <> tshow size <> " bytes of programs, and this machine takes " <> tshow limits.limit_space | size > limits.limit_space]
            , [ "too much memory: " <> tshow memory <> " bytes for the programs and two versions of their files, and this machine has " <> tshow limits.limit_memory
              | memory > limits.limit_memory
              ]
            ]
    size = sum (map programSize good)
    memory = sum [p.program_run.image_job.job_memory_bytes | p <- good] + 2 * size

-------------------------------------------------------------------------------
-- Which version runs

-- | What is remembered of a program, by 'programId'.
data Kept = Kept
    { kept_good :: Maybe Text
    -- ^ the last version that was well
    , kept_refused :: Maybe Refusal
    }
    deriving (Eq, Show)

data Refusal = Refusal
    { refusal_id :: Text
    , refusal_version :: Text
    , refusal_why :: Text
    }
    deriving (Eq, Show)

instance ToJSON Kept where
    toJSON k = object ["good" .= k.kept_good, "refused" .= k.kept_refused]

instance FromJSON Kept where
    parseJSON = strict "a program's memory" ["good", "refused"] $ \o -> Kept <$> o .: "good" <*> o .: "refused"

instance ToJSON Refusal where
    toJSON r = object ["id" .= r.refusal_id, "version" .= r.refusal_version, "why" .= r.refusal_why]

instance FromJSON Refusal where
    parseJSON = strict "a refusal" ["id", "version", "why"] $ \o -> Refusal <$> o .: "id" <*> o .: "version" <*> o .: "why"

data Mode
    = -- | it was well once
      Settled
    | -- | it has to become well, or it goes
      OnTrial
    | -- | it did not become well, and there is no other to go back to
      Again
    deriving (Eq, Show, Bounded, Enum)

{- | What to run, given the version that is declared and whose files are there
and checked. While they are not, what was good goes on.
-}
choose :: Maybe Text -> Kept -> Maybe (Mode, Text)
choose ready k = case (ready, k.kept_good) of
    (Just w, Just g) | w == g -> Just (Settled, w)
    (Just w, good)
        | not (refused w) -> Just (OnTrial, w)
        | Just g <- good -> Just (Settled, g)
        | otherwise -> Just (Again, w)
    (Nothing, good) -> (,) Settled <$> good
  where
    refused w = fmap (.refusal_id) k.kept_refused == Just w

data Outcome
    = Well
    | -- | it ended, or was not well in time
      NotWell Text
    deriving (Eq, Show)

-- | What is remembered once a version that was run (its id and its own word)
-- turned out so. One that was well before may end: it is started again.
after :: Mode -> (Text, Text) -> Outcome -> Kept -> Kept
after mode (i, version) outcome k = case (mode, outcome) of
    (Settled, _) -> k
    (_, Well) -> Kept (Just i) Nothing
    (_, NotWell why) -> k{kept_refused = Just (Refusal i version why)}

-- | The versions whose files are needed.
inUse :: Maybe Text -> Kept -> [Text]
inUse ready k = Map.keys (Map.fromList [(i, ()) | i <- catMaybes [ready, k.kept_good]])

-------------------------------------------------------------------------------
-- What is said

-- | What is known of one program.
data Seen = Seen
    { seen_declared :: Program
    , seen_kept :: Kept
    , seen_running :: Maybe Program
    , seen_problem :: Maybe Text
    -- ^ why the declared version is not there
    , seen_runner :: Maybe Value
    -- ^ the runner's own status of the version that runs
    }
    deriving (Eq, Show)

data RefusedDeclaration = RefusedDeclaration
    { refused_sha256 :: Text
    , refused_why :: Text
    , refused_at :: UTCTime
    }
    deriving (Eq, Show)

-- | The @machine@ member of the status; the last is why nothing outlives a
-- restart, if so.
machineValue :: [Seen] -> Maybe RefusedDeclaration -> Maybe Text -> Value
machineValue seen refused store =
    object
        [ "programs" .= map one seen
        , "refused_declaration" .= fmap (\r -> object ["sha256" .= r.refused_sha256, "why" .= r.refused_why, "at" .= r.refused_at]) refused
        , "not_kept" .= store
        ]
  where
    one :: Seen -> Value
    one s =
        object
            [ "name" .= programName s.seen_declared
            , "wanted" .= version s.seen_declared
            , "running" .= fmap version s.seen_running
            , "job" .= (field "job" =<< s.seen_runner)
            , "memory" .= (field "memory" =<< s.seen_runner)
            , "problem" .= s.seen_problem
            , "refused" .= s.seen_kept.kept_refused
            ]
    version :: Program -> Value
    version p = object ["version" .= p.program_version, "id" .= programId p]
    field k v = case v of
        Object o -> KeyMap.lookup k o
        _ -> Nothing

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
