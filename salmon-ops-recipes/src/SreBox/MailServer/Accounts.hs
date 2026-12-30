{-# LANGUAGE OverloadedStrings #-}

{- | The passwords of the mail server's accounts: made on the machine, each in
a file for its program, and known to the server only by a salted hash.

The server has two tables, 'nowTable' and 'beforeTable', in Dovecot's
passwd-file form. The first has each account's password in use, the second the
one before it while that is still declared. Dovecot reads them again when they
change, so nothing is restarted.

What is in a table is also what salmon knows: the number of a password is kept
beside its hash. 'decide' compares the program's file with them.

Neither a password, nor its hash, nor any digest is said anywhere: a failure
names the file.
-}
module SreBox.MailServer.Accounts (
    Holder (..),
    accountsOp,
    nowTable,
    beforeTable,

    -- * Parts
    Entry (..),
    parseTable,
    renderTable,
    Handed (..),
    Step (..),
    decide,
    kept,
    passwordIn,
    leastLength,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (forM, unless, when)
import Crypto.Random (getRandomBytes)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64.URL as Base64Url
import qualified Data.ByteString.Char8 as C8
import Data.Either (lefts, rights)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Posix.User (getUserEntryForName)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.SecretDelivery (Placement (..), checkInstalledSecret, installSecretBytes)
import Salmon.Op.Ref (mkRef)

-------------------------------------------------------------------------------

-- | An account and who has its password.
data Holder = Holder
    { holder_account :: Text
    , holder_passwords :: [Int]
    -- ^ the first is in use and in the file, a second still good
    , holder_file :: FilePath
    , holder_owner :: Text
    }
    deriving (Eq, Show)

-- | One line of a table: whose, which one, and the hash.
data Entry = Entry
    { entry_account :: Text
    , entry_password :: Int
    , entry_hash :: Text
    }
    deriving (Eq)

-- | Without the hash, so that no failing test or trace shows one.
instance Show Entry where
    show e = "Entry " <> show e.entry_account <> " " <> show e.entry_password

nowTable, beforeTable :: FilePath -> FilePath
nowTable dir = dir </> "passwords"
beforeTable dir = dir </> "passwords-before"

{- | Dovecot's fields are @user:password:uid:gid:gecos:home:shell@; the number
is in the fifth, which it does not use. Never empty: to Dovecot a table that is
not there is a fault, not a table without the account.
-}
renderTable :: [Entry] -> Text
renderTable es = Text.unlines $ "# written by salmon" : [Text.intercalate ":" [e.entry_account, "{SHA512-CRYPT}" <> e.entry_hash, "", "", tshow e.entry_password, "", ""] | e <- es]

-- | A line that is not ours is a table that is not ours.
parseTable :: Text -> Either Text [Entry]
parseTable = mapM line . filter (not . Text.isPrefixOf "#") . Text.lines
  where
    line l = case Text.splitOn ":" l of
        [name, hash, "", "", number, "", ""]
            | Just h <- Text.stripPrefix "{SHA512-CRYPT}" hash
            , [_, "6", _, _] <- Text.splitOn "$" h
            , Just n <- readMaybe (Text.unpack number) ->
                Right (Entry name n h)
        _ -> Left "has a line that salmon did not write"

-- | An account that is as it should be, with its entry and its password; or why it is not.
type Outcome = Either (Holder, Text) (Holder, [Entry], ByteString)

-- | What the program's file has.
data Handed
    = NoFile
    | -- | the password of these numbers, as the tables know them
      KnownAs [Int]
    | -- | one that no table knows
      Unknown_
    deriving (Eq, Show)

data Step
    = Keep
    | -- | a new password for the file
      Make
    | -- | the one in the file, which somebody put there or an earlier server had
      Adopt
    deriving (Eq, Show)

{- | What to do for an account whose password in use should be this number. A
file that has another number's password is one that is being changed. One that
nobody knows is taken as it is: it may be in use by a program.
-}
decide :: Int -> Handed -> Step
decide wanted handed = case handed of
    NoFile -> Make
    KnownAs ns
        | wanted `elem` ns -> Keep
        | otherwise -> Make
    Unknown_ -> Adopt

-- | The entries of the passwords that are still good but no longer in use.
kept :: Holder -> [Entry] -> [Entry]
kept h known = take 1 [e | n <- drop 1 h.holder_passwords, e <- known, e.entry_account == h.holder_account, e.entry_password == n]

{- | The password in its file: one line. One a person chose is held to
'leastLength' characters, because the server does not slow a guesser down much.
-}
passwordIn :: ByteString -> Either Text ByteString
passwordIn content
    | ByteString.any (\c -> c <= 0x20 || c >= 0x7f) line = Left "is not one line of plain characters without spaces"
    | ByteString.length line < leastLength = Left ("has a password of fewer than " <> tshow leastLength <> " characters")
    | ByteString.length line > 200 = Left "has a password of more than 200 characters"
    | otherwise = Right line
  where
    line = maybe content id (ByteString.stripSuffix "\n" content)

leastLength :: Int
leastLength = 16

-------------------------------------------------------------------------------

{- | The tables in this directory and every account's file. The order at @up@ is
what leaves no gap: first the table of the passwords before, then that of those
in use, then the files.

An account whose file or owner is not right does not hold up the others: they
are done, and then the node fails and names it. An account that is no longer
declared is in no table after this. Its file is left.
-}
accountsOp :: FilePath -> [Holder] -> Op
accountsOp dir holders =
    op "mail-accounts" nodeps $ \actions ->
        actions
            { help = "the passwords of " <> tshow (length holders) <> " mail accounts"
            , notes =
                [h.holder_account <> ": password " <> tshow (take 1 h.holder_passwords) <> " in " <> Text.pack h.holder_file <> ", for " <> h.holder_owner <> " alone" <> mconcat ["; password " <> tshow n <> " is still good" | n <- drop 1 h.holder_passwords] | h <- holders]
                    <> ["made here if there is none; the server keeps a salted hash", "neither a password nor a digest of one is ever said", "down removes the tables and leaves the files"]
            , ref = mkRef "mail-accounts" dir
            , check = checking
            , up = applying
            , down = mapM_ (\f -> doesFileExist f >>= \there -> when there (removeFile f)) [nowTable dir, beforeTable dir]
            }
  where
    table path = Placement path "root" "dovecot" "0640"
    place :: Holder -> Placement
    place h = Placement h.holder_file h.holder_owner "root" "0400"

    known :: IO (Either Text ([Entry], [Entry]))
    known = do
        now <- readTable (nowTable dir)
        before <- readTable (beforeTable dir)
        pure ((,) <$> now <*> before)
    readTable path = do
        there <- doesFileExist path
        content <- if there then try (ByteString.readFile path) else pure (Right "")
        pure $ case content of
            Left (_ :: IOException) -> Left (Text.pack path <> " cannot be read")
            Right c -> either (Left . ((Text.pack path <> " ") <>)) Right (parseTable (Text.decodeLatin1 c))

    -- what the file of an account has, with the password
    look :: [Entry] -> Holder -> IO (Either Text (Handed, ByteString))
    look entries h = do
        there <- doesFileExist h.holder_file
        if not there
            then pure (Right (NoFile, ""))
            else do
                content <- try (ByteString.readFile h.holder_file)
                case content of
                    Left (_ :: IOException) -> pure (Left (Text.pack h.holder_file <> " cannot be read"))
                    Right c -> case passwordIn c of
                        Left why -> pure (Left (Text.pack h.holder_file <> " " <> why <> ": remove it for a new one"))
                        Right p -> do
                            same <- filterIO (\e -> matches e.entry_hash p) [e | e <- entries, e.entry_account == h.holder_account]
                            pure (Right (if null same then Unknown_ else KnownAs (map entry_password same), p))

    checking = do
        tables <- known
        case tables of
            Left why -> pure (Failure why)
            Right (now, before) -> do
                each <- forM holders $ \h -> do
                    seen <- look now h
                    case seen of
                        Left why -> pure (Failure why)
                        Right (handed, p)
                            | decide (inUse h) handed /= Keep -> pure (Failure (h.holder_account <> " has no password " <> tshow (inUse h) <> " in " <> Text.pack h.holder_file))
                            | otherwise -> owned h (checkInstalledSecret (place h) (p <> "\n"))
                a <- checkTable (nowTable dir) (renderTable now)
                b <- checkTable (beforeTable dir) (renderTable before)
                pure $ case [f | f@(Failure _) <- each <> [a, b]] of
                    f : _ -> f
                    []
                        | map entry_account now /= map holder_account holders -> Failure "the accounts are not those declared"
                        | before /= concatMap (`kept` (before <> now)) holders -> Failure "a password that was replaced is still good, or should be"
                        | otherwise -> Success
    checkTable path content = checkInstalledSecret (table path) (Text.encodeUtf8 content)

    applying = do
        (now, before) <- known >>= either refuse pure
        done <- forM holders $ \h -> do
            seen <- look (now <> before) h
            case seen of
                Left why -> pure (Left (h, why))
                Right (handed, p) -> owned h (pure Success) >>= \o -> case o of
                    Failure why -> pure (Left (h, why))
                    _ -> case decide (inUse h) handed of
                        Keep -> pure (Right (h, [e | e <- now <> before, e.entry_account == h.holder_account, e.entry_password == inUse h], p))
                        step -> do
                            password <- if step == Adopt then pure p else Base64Url.encodeUnpadded <$> getRandomBytes 32
                            hash <- newHash password
                            pure (Right (h, [Entry h.holder_account (inUse h) hash], password))
        -- an account that cannot be done stays as the server knows it
        let entriesOf :: Outcome -> [Entry]
            entriesOf d = case d of
                Left (h, _) -> take 1 [e | e <- now, e.entry_account == h.holder_account]
                Right (_, es, _) -> take 1 es
            stays :: Outcome -> [Entry]
            stays d = case d of
                Left (h, _) -> [e | e <- before, e.entry_account == h.holder_account]
                Right (h, _, _) -> kept h (now <> before)
        first <- write (beforeTable dir) (renderTable (concatMap stays done))
        second <- write (nowTable dir) (renderTable (concatMap entriesOf done))
        -- Dovecot looks at a table once in a second at most: until it has, a new
        -- password is not good yet, and one that went still is. It sees a change by
        -- the size, which stays the same, and by the time in seconds: this keeps two
        -- writes apart as well
        when (first || second) (threadDelay 2000000)
        failed <- forM (rights done) $ \(h, _, p) -> do
            r <- try $ do
                createDirectoryIfMissing True (takeDirectory h.holder_file)
                right <- checkInstalledSecret (place h) (p <> "\n")
                unless (right == Success) (installSecretBytes (place h) (p <> "\n"))
            pure $ case r of
                Left (_ :: IOException) -> Just (Text.pack h.holder_file <> " cannot be written")
                Right () -> Nothing
        let wrong = [h.holder_account <> ": " <> why | (h, why) <- lefts done] <> catMaybes failed
        unless (null wrong) (refuse (Text.intercalate "; " wrong))

    inUse :: Holder -> Int
    inUse h = case h.holder_passwords of n : _ -> n; [] -> 1

    owned :: Holder -> IO CheckResult -> IO CheckResult
    owned h go = do
        there <- try (getUserEntryForName (Text.unpack h.holder_owner))
        case there of
            Left (_ :: IOException) -> pure (Failure ("there is no user " <> h.holder_owner <> " on this machine, to have the password of " <> h.holder_account))
            Right _ -> go

    -- whether there was anything to write
    write path content = do
        let bytes = Text.encodeUtf8 content
        right <- checkInstalledSecret (table path) bytes
        if right == Success then pure False else True <$ installSecretBytes (table path) bytes

refuse :: Text -> IO a
refuse = throwIO . userError . Text.unpack

filterIO :: (a -> IO Bool) -> [a] -> IO [a]
filterIO f xs = concat <$> mapM (\x -> (\ok -> [x | ok]) <$> f x) xs

-- | Whether a hash is this password's: hashed again with the same salt.
matches :: Text -> ByteString -> IO Bool
matches hash password = case Text.splitOn "$" hash of
    [_, "6", salt, _] -> (== hash) <$> hashed salt password
    _ -> pure False

newHash :: ByteString -> IO Text
newHash password = do
    salt <- Text.decodeLatin1 . C8.map (\c -> if c == '-' then '.' else if c == '_' then '/' else c) . Base64Url.encodeUnpadded <$> getRandomBytes 12
    hashed salt password

{- | @crypt(3)@'s SHA-512, by openssl. The salt is on its command line, the
password on its stdin, and what it prints is not repeated.
-}
hashed :: Text -> ByteString -> IO Text
hashed salt password = do
    (code, out, _) <- readCreateProcessWithExitCode (proc "openssl" ["passwd", "-6", "-salt", Text.unpack salt, "-stdin"]) (password <> "\n")
    case code of
        ExitSuccess -> pure (Text.strip (Text.decodeLatin1 out))
        _ -> refuse "openssl passwd failed"

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
