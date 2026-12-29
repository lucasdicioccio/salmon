{- | Ordering a thing that costs money at most once, and deleting only what
that order made. Written for any Scaleway product that has tags ('Goods'):
the Elastic Metal servers of "Salmon.Builtin.Nodes.Scaleway.ElasticMetal" are
the one there is.

Scaleway documents nothing that makes an order safe to send twice (no
idempotency key). Two things stand in for one:

* __The mark__ ('Mark'), a tag sent with the order. It is looked for before
  ordering, and nothing without it is ever taken over or deleted.
* __The record__ ('Record'), a file on the machine that orders, written
  /before/ the order is sent. The mark alone is not enough: an order whose
  answer got lost may not be in the list yet, and somebody can remove a tag.
  With a record there and no marked thing in the list, nothing is ordered; a
  person looks and removes the file.

So what a crash or a lost answer can cost is a question to a person, never a
second server. The price is that the file must be kept: from another machine,
or with the file gone, only the mark protects.
-}
module Salmon.Builtin.Nodes.Scaleway.Guard (
    -- * The mark
    Mark (..),
    markFor,
    markProblem,

    -- * The record
    Record (..),
    Records (..),
    recordFile,

    -- * What is sold
    Goods (..),
    Order (..),

    -- * Before deciding
    Standing (..),
    judge,
    standing,

    -- * Deciding
    ensureOrdered,
    ensureDeleted,
) where

import Control.Exception (IOException, bracket, mask, onException, try)
import Control.Monad (unless, void)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isAsciiLower, isDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesDirectoryExist, removeFile, renameFile)
import System.FilePath (takeDirectory)
import System.IO.Error (isDoesNotExistError)
import qualified System.Posix.ByteString as PosixBytes
import qualified System.Posix.Files as Posix
import qualified System.Posix.IO as Posix
import System.Posix.Unistd (fileSynchronise)

import Salmon.Builtin.Nodes.Scaleway.Core

-------------------------------------------------------------------------------

-- | The tag that says which declaration ordered a thing.
newtype Mark = Mark {markText :: Text}
    deriving (Eq, Show)

-- | The mark of the declaration of that key. A name, never a credential.
markFor :: Text -> Mark
markFor key = Mark ("salmon-order:" <> key)

markProblem :: Text -> Maybe Text
markProblem key
    | not (Text.null key) && Text.length key <= 63 && Text.all (\c -> isAsciiLower c || isDigit c || c == '-') key = Nothing
    | otherwise = Just "the order's key is not 1 to 63 lowercase letters, digits and '-'"

-------------------------------------------------------------------------------

-- | That a request was sent, or is about to be.
data Record = Record
    { recordFor :: Text
    -- ^ what for, so that a file is not read as another declaration's
    , recordId :: Maybe Text
    -- ^ what came of it; 'Nothing' while nobody knows
    }
    deriving (Eq, Show)

instance ToJSON Record where
    toJSON r = Aeson.object ["for" .= r.recordFor, "id" .= r.recordId]
instance FromJSON Record where
    parseJSON = Aeson.withObject "record" $ \o -> Record <$> o .: "for" <*> o .:? "id"

data Records = Records
    { recordsAt :: Text
    , recordRead :: IO (Either Text (Maybe Record))
    -- ^ 'Left' when it cannot be told whether there is one
    , recordClaim :: Record -> IO ()
    -- ^ writes the first one, and throws if there is one
    , recordSettle :: Record -> IO ()
    -- ^ replaces whatever is there
    , recordClear :: IO ()
    }

{- | A record in a file, on the disk before any function returns. Its
directory has to be there: made on the spot, it would hide that the disk with
the records is not mounted.
-}
recordFile :: FilePath -> Records
recordFile path =
    Records
        { recordsAt = Text.pack path
        , recordRead = do
            got <- try (ByteString.readFile path) :: IO (Either IOException ByteString.ByteString)
            case got of
                Right bytes -> pure (maybe (Left (Text.pack path <> " is not a record of salmon's")) (Right . Just) (Aeson.decodeStrict bytes))
                Left e | isDoesNotExistError e -> do
                    there <- doesDirectoryExist (takeDirectory path)
                    pure (if there then Right Nothing else Left ("the directory of " <> Text.pack path <> " is not there"))
                Left _ -> pure (Left (Text.pack path <> " cannot be read"))
        , recordClaim = \r -> do
            fd <- open path
            -- nothing was sent yet, so a file half written goes away again
            (fill fd r >> syncDirectory) `onException` removeFile path
        , recordSettle = \r -> do
            let new = path <> ".new"
            void (try (removeFile new) :: IO (Either IOException ()))
            fd <- open new
            fill fd r
            renameFile new path
            syncDirectory
        , recordClear = removeFile path >> syncDirectory
        }
  where
    open at = Posix.openFd at Posix.WriteOnly Posix.defaultFileFlags{Posix.creat = Just (Posix.unionFileModes Posix.ownerReadMode Posix.ownerWriteMode), Posix.exclusive = True, Posix.nofollow = True, Posix.cloexec = True}
    fill fd r = bracket (pure fd) Posix.closeFd $ \h -> put h (LByteString.toStrict (Aeson.encode r)) >> fileSynchronise h
    put h bytes = unless (ByteString.null bytes) $ do
        n <- PosixBytes.fdWrite h bytes
        put h (ByteString.drop (fromIntegral n) bytes)
    syncDirectory = bracket (Posix.openFd (takeDirectory path) Posix.ReadOnly Posix.defaultFileFlags{Posix.cloexec = True}) Posix.closeFd fileSynchronise

-------------------------------------------------------------------------------

-- | A product, in one place of one Project.
data Goods a = Goods
    { goodsWhat :: Text
    -- ^ "Elastic Metal server"
    , goodsWhere :: Text
    , goodsId :: a -> Text
    , goodsName :: a -> Text
    , goodsTags :: a -> [Text]
    , goodsList :: IO (Answer [a])
    -- ^ all of them, those of other people too
    , goodsRead :: Text -> IO (Answer a)
    , goodsDelete :: Text -> IO (Answer ())
    , goodsHeld :: a -> Maybe Text
    -- ^ why it must not be deleted, whoever ordered it
    , goodsGoing :: a -> Bool
    -- ^ its deletion is under way
    }

data Order a = Order
    { orderMark :: Mark
    , orderNamed :: Text
    , orderRecords :: Records
    , orderPrepare :: IO (Either Text (IO (Answer a)))
    -- ^ everything that can be found wrong before ordering, then the order
    }

data Standing a
    = Ordered a
    | NotOrdered
    | -- | neither may an order be sent, nor is the thing there
      Doubtful Text
    deriving (Eq, Show)

recordOf :: Goods a -> Order a -> Maybe Text -> Record
recordOf g o = Record (o.orderMark.markText <> " in " <> g.goodsWhere)

marked :: Goods a -> Order a -> a -> Bool
marked g o a = o.orderMark.markText `elem` g.goodsTags a

{- | What the record and the list say together. The only way to 'NotOrdered',
and so to an order, is no record, no mark, and nobody else's thing of the
same name (it could be this one, with its mark taken off).
-}
judge :: Goods a -> Order a -> Either Text (Maybe Record) -> [a] -> Standing a
judge g o record listed = case (record, filter (marked g o) listed) of
    (Left why, _) -> Doubtful why
    (Right (Just r), _) | r.recordFor /= (recordOf g o Nothing).recordFor -> Doubtful (at <> " is the record of another order (" <> r.recordFor <> ")")
    (_, found@(_ : _ : _)) -> Doubtful (Text.pack (show (length found)) <> " " <> g.goodsWhat <> "s carry the mark " <> o.orderMark.markText <> ": " <> Text.intercalate ", " (map g.goodsId found))
    (Right (Just (Record _ (Just i))), [a])
        | i /= g.goodsId a -> Doubtful (at <> " says that " <> i <> " was ordered, and " <> g.goodsId a <> " carries the mark")
    (_, [a])
        | g.goodsGoing a -> Doubtful (g.goodsId a <> " is being deleted")
        | otherwise -> Ordered a
    (Right (Just (Record _ (Just i))), []) ->
        Doubtful (i <> " was ordered, and nothing in the list carries its mark: it was deleted or its mark was taken off. To order another one, remove " <> at)
    (Right (Just (Record _ Nothing)), []) ->
        Doubtful ("an order was sent, or was about to be, and nobody knows what came of it. Look in Scaleway's console; if nothing was ordered, remove " <> at)
    (Right Nothing, [])
        | twin : _ <- filter ((== o.orderNamed) . g.goodsName) listed ->
            Doubtful ("there is a " <> g.goodsWhat <> " named " <> o.orderNamed <> " already (" <> g.goodsId twin <> "), without this order's mark: it is left alone, and no second one is ordered")
        | otherwise -> NotOrdered
  where
    at = o.orderRecords.recordsAt

-- | 'judge', on what is there now. Changes nothing.
standing :: Goods a -> Order a -> IO (Answer (Standing a))
standing g o = do
    record <- o.orderRecords.recordRead
    fmap (judge g o record) <$> g.goodsList

{- | The thing ordered, by this call or an earlier one. Throws whenever it
cannot be sure that an order would be the first.
-}
ensureOrdered :: Goods a -> Order a -> IO a
ensureOrdered g o = do
    now <- clearly =<< standing g o
    case now of
        Ordered a -> adopt a
        Doubtful why -> refuse why
        NotOrdered -> do
            place <- either refuse pure =<< o.orderPrepare
            mask $ \restore -> do
                -- From here on nobody else on this machine orders it.
                records.recordClaim (recordOf g o Nothing)
                again <- restore (clearly =<< g.goodsList) `onException` records.recordClear
                case judge g o (Right Nothing) again of
                    Ordered a -> adopt a
                    Doubtful why -> records.recordClear >> refuse why
                    NotOrdered -> do
                        answer <- restore place
                        case answer of
                            Answered a -> do
                                records.recordSettle (recordOf g o (Just (g.goodsId a)))
                                unless (marked g o a) $ refuse (g.goodsId a <> " was ordered, but Scaleway does not show the mark on it")
                                pure a
                            Unclear _ -> refuse ("the order may have been carried out: " <> whyNot answer <> ". The next pass looks for it, and orders nothing")
                            _ -> records.recordClear >> refuse ("nothing was ordered: " <> whyNot answer)
  where
    records = o.orderRecords
    adopt a = do
        records.recordSettle (recordOf g o (Just (g.goodsId a)))
        pure a

clearly :: Answer a -> IO a
clearly (Answered a) = pure a
clearly a = refuse (whyNot a)

{- | Deletes what the order made, and waits until Scaleway says it is gone.
Only a thing that carries the mark when read by its id, just before, and is
the one the record names if there is a record. Whether something was deleted.
-}
ensureDeleted :: Pace -> Goods a -> Order a -> IO Bool
ensureDeleted pace g o = do
    record <- either refuse pure =<< records.recordRead
    listed <- clearly =<< g.goodsList
    -- one that is on its way out is still the one
    case judge g{goodsGoing = const False} o (Right record) listed of
        Ordered a -> remove (g.goodsId a)
        NotOrdered -> pure False
        Doubtful why -> case (record, filter (marked g o) listed) of
            (Just r@(Record _ (Just i)), []) | r == recordOf g o (Just i) -> do
                there <- g.goodsRead i
                case there of
                    Missing -> records.recordClear >> pure False
                    Answered _ -> refuse (i <> " was ordered by this declaration but no longer carries its mark: it is not deleted")
                    _ -> refuse (whyNot there)
            -- no record: a namesake is not this declaration's, and stays
            (Nothing, []) -> pure False
            _ -> refuse ("nothing is deleted: " <> why)
  where
    records = o.orderRecords
    -- there is none when the order was sent from another machine
    clearIfThere = do
        there <- records.recordRead
        case there of
            Right Nothing -> pure ()
            _ -> records.recordClear
    remove i = do
        there <- g.goodsRead i
        case there of
            Missing -> clearIfThere >> pure False
            Answered a
                | g.goodsId a /= i || not (marked g o a) -> refuse (i <> " does not carry this order's mark: it is not deleted")
                | g.goodsGoing a -> gone i
                | Just why <- g.goodsHeld a -> refuse (i <> " is not deleted: " <> why)
                | otherwise -> do
                    answer <- g.goodsDelete i
                    case answer of
                        Answered () -> gone i
                        Missing -> gone i
                        _ -> refuse (i <> " may still be there, and be billed: " <> whyNot answer)
            _ -> refuse (whyNot there)
    gone i = look pace.paceAttempts
      where
        look n = do
            there <- g.goodsRead i
            case there of
                Missing -> clearIfThere >> pure True
                _ | n <= 1 -> refuse (i <> " was asked to go and is still there, and may be billed: run down again to look")
                _ -> pace.paceSleep pace.paceDelay >> look (n - 1)
