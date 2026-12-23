{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}

{- | Putting a graph's open questions ("Salmon.Builtin.Question") to a person,
and storing what they answer: the asking half of @run up --ask@, @run questions@
and @run answer@. Nothing here runs inside a node.

Two ways of asking:

* 'AskTerminal' talks to @\/dev\/tty@ and not to standard input, which carried
  the directive. A secret is read with the echo off; the terminal is put back
  however the read ends (Ctrl-C included), and what is left of a paste is
  discarded first, so its second line is never echoed.
* 'AskMarkdownEye' opens one <https://github.com/lucasdicioccio/markdown-eye>
  window per question, with a form. Its answers come back as JSON on a pipe
  only this process reads; a message about that JSON never quotes it.

Leaving a question (Ctrl-D, or closing the window) answers nothing.
-}
module Salmon.Actions.Ask (
    -- * Asking
    AskWith (..),
    Ask,
    withAsking,

    -- * Answering from a command line
    AnswerArgs (..),
    answerWith,
    splitPair,

    -- * Rendering
    renderQuestion,
    renderOpen,

    -- * The markdown-eye form
    formMarkdown,
    parseForm,
    FormContext (..),
    emptyForm,
) where

import Control.Concurrent (threadWaitRead)
import Control.Exception (IOException, bracket, catch, finally, throwIO, try)
import Control.Monad (forM, void)
import Data.Aeson (FromJSON, ToJSON, Value, object, (.=))
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Char (isControl)
import Data.Either (isRight, lefts, rights)
import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Text.Encoding.Error (lenientDecode)
import GHC.Generics (Generic)
import System.Directory (findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO (IOMode (ReadMode), hClose, withBinaryFile)
import System.IO.Error (isEOFError)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite), closeFd, defaultFileFlags, openFd)
import System.Posix.IO.ByteString (fdRead, fdWrite)
import System.Posix.Terminal (TerminalMode (EnableEcho), TerminalState (WhenFlushed), getTerminalAttributes, setTerminalAttributes, terminalMode, withoutMode)
import System.Posix.Types (Fd)
import System.Posix.User (getRealUserID, getUserEntryForID, userName)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)

import Salmon.Builtin.Question

-- | How @--ask@ asks.
data AskWith
    = AskTerminal
    | AskMarkdownEye
    deriving (Eq, Ord, Show, Generic)

instance FromJSON AskWith
instance ToJSON AskWith

-- | Puts the questions to the person, one after the other, and says how many
-- were settled.
type Ask = [Question] -> IO Int

{- | Get ready to ask, or say why nobody can be asked. Done before the first
node runs: finding out afterwards would leave a script half-way.
-}
withAsking :: AskWith -> (Ask -> IO a) -> IO (Either Text a)
withAsking how act = case how of
    AskTerminal -> maybe (Left "--ask needs a terminal") Right <$> withTty (\tty -> act (askEach (askAtTerminal tty)))
    AskMarkdownEye -> do
        exe <- findExecutable "markdown-eye"
        display <- or <$> mapM (fmap (maybe False (not . null)) . lookupEnv) ["DISPLAY", "WAYLAND_DISPLAY"]
        case (exe, display) of
            (Nothing, _) -> pure (Left "--ask=markdown-eye: no markdown-eye on the PATH")
            (_, False) -> pure (Left "--ask=markdown-eye needs a display")
            (Just path, True) -> Right <$> act (askEach (\_ -> askInWindow path))
  where
    askEach :: ((Int, Int) -> Question -> IO Bool) -> Ask
    askEach ask qs = length . filter id <$> mapM (\(i, q) -> ask (i, length qs) q) (zip [1 ..] qs)

login :: IO Text
login = do
    uid <- getRealUserID
    entry <- try (getUserEntryForID uid)
    pure (either (\(_ :: IOException) -> "uid " <> tshow uid) (Text.pack . userName) entry)

-------------------------------------------------------------------------------
-- Rendering

-- | What a person reads: the title, what it is about, the steps to carry out.
renderQuestion :: Question -> [Text]
renderQuestion q =
    map oneLine $
        concat
            [ [q.questionTitle <> "  (" <> q.questionName <> ")"]
            , ["  for " <> k <> ": " <> v | (k, v) <- q.questionAbout]
            , concat (zipWith numbered [1 :: Int ..] q.questionSteps)
            ]
  where
    numbered n s =
        ("  " <> tshow n <> ". " <> s.stepText)
            : ["     " <> l | Just l <- [s.stepLink]]
                <> ["       " <> k <> ": " <> v | (k, v) <- s.stepCopy]

-- | An open question and where it stands, with what it will ask for.
renderOpen :: Question -> State -> [Text]
renderOpen q state =
    map oneLine $
        concat
            [ renderQuestion q
            , ["  asks for: " <> Text.intercalate ", " [f.fieldLabel <> kindWord f | f <- q.questionFields] | not (null q.questionFields)]
            , ["  state: " <> stateReason q state]
            ]
  where
    kindWord f = case f.fieldKind of
        SecretField p _ -> " (secret, stored in " <> Text.pack p.secretPath <> ")"
        _ -> ""

-- | Nothing a declaration says can move the cursor or start a new line.
oneLine :: Text -> Text
oneLine = Text.map (\c -> if isControl c then ' ' else c)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------
-- The terminal

newtype Tty = Tty Fd

-- | The controlling terminal, if there is one; never standard input.
withTty :: (Tty -> IO a) -> IO (Maybe a)
withTty act = do
    opened <- try (openFd "/dev/tty" ReadWrite defaultFileFlags{cloexec = True, noctty = True})
    case opened of
        Left (_ :: IOException) -> pure Nothing
        Right fd -> Just <$> act (Tty fd) `finally` closeFd fd

put :: Tty -> Text -> IO ()
put (Tty fd) = go . Text.encodeUtf8
  where
    go b
        | ByteString.null b = pure ()
        | otherwise = fdWrite fd b >>= \n -> go (ByteString.drop (fromIntegral n) b)

putLines :: Tty -> [Text] -> IO ()
putLines tty = mapM_ (\l -> put tty (l <> "\n"))

{- | The longest line a terminal hands over: the kernel silently cuts a longer
one, so one this long is refused rather than stored short.
-}
ttyLine :: Int
ttyLine = 4095

-- | One line without its end; 'Nothing' at Ctrl-D. Waiting is interruptible.
getTtyLine :: Tty -> IO (Maybe ByteString)
getTtyLine (Tty fd) = go ""
  where
    go acc = do
        threadWaitRead fd
        -- fdRead throws at Ctrl-D
        chunk <- fdRead fd 4096 `catch` \e -> if isEOFError e then pure "" else throwIO e
        let got = acc <> chunk
        if ByteString.null chunk
            then pure (if ByteString.null acc then Nothing else Just acc)
            else
                if Char8.last chunk == '\n'
                    then pure (Just (ByteString.dropEnd 1 got))
                    else go got

-- | A public line; 'Left' is a refusal to show.
readPublic :: Tty -> IO (Maybe (Either Text Text))
readPublic tty = fmap decoded <$> getTtyLine tty
  where
    decoded b
        | ByteString.length b >= ttyLine = Left "too long to be typed at a terminal"
        | otherwise = Right (Text.strip (Text.decodeUtf8With lenientDecode b))

{- | A line typed with the echo off. Restoring the terminal with 'WhenFlushed'
is what discards the rest of a paste while the echo is still off.
-}
readMasked :: Tty -> IO (Maybe (Either Text Secret))
readMasked tty@(Tty fd) = do
    got <- bracket (getTerminalAttributes fd) (\old -> setTerminalAttributes fd old WhenFlushed) $ \old -> do
        setTerminalAttributes fd (old `withoutMode` EnableEcho) WhenFlushed
        now <- getTerminalAttributes fd
        if terminalMode EnableEcho now
            then pure (Just (Left "this terminal's echo cannot be turned off, so a secret cannot be typed here"))
            else do
                line <- getTtyLine tty
                -- the second line of a paste is there at once
                more <- timeout 200000 (threadWaitRead fd)
                pure $ case line of
                    Nothing -> Nothing
                    Just b
                        | isJust more -> Just (Left "more than one line came in; nothing was kept")
                        | ByteString.length b >= ttyLine -> Just (Left "too long to be typed at a terminal")
                        | otherwise -> Just (Right (mkSecret b))
    put tty "\n"
    pure got

askAtTerminal :: Tty -> (Int, Int) -> Question -> IO Bool
askAtTerminal tty (i, n) q = do
    putLines tty ("" : ("Question " <> tshow i <> " of " <> tshow n) : renderQuestion q)
    putLines tty ["  (Ctrl-D leaves this question for later)"]
    previous <- previousValues q <$> readAnswer q
    given <- if null q.questionFields then pure Nothing else fields previous q.questionFields noneGiven
    case given of
        Nothing | null q.questionFields -> confirmProbe
        Nothing -> putLines tty ["", "left for later"] >> pure False
        Just g -> do
            by <- login
            stored <- storeAnswer (Asker by "run up --ask" False) q g
            case stored of
                Right _ -> putLines tty ["stored"] >> pure True
                Left why -> do
                    putLines tty (map oneLine why)
                    settled <$> questionState q
  where
    settled s = case s of
        Settled _ -> True
        _ -> False

    -- nothing to fill: the probe says when it is done
    confirmProbe = do
        put tty "Press Enter when this is done: "
        line <- getTtyLine tty
        case line of
            Nothing -> putLines tty ["", "left for later"] >> pure False
            Just _ -> do
                state <- questionState q
                if settled state
                    then putLines tty ["found in place"] >> pure True
                    else putLines tty ["not there yet: " <> oneLine (stateReason q state)] >> confirmProbe

    fields :: Map Text Text -> [Field] -> Given -> IO (Maybe Given)
    fields _ [] g = pure (Just g)
    fields previous (f : fs) g = do
        got <- field previous f g
        maybe (pure Nothing) (fields previous fs) got

    field :: Map Text Text -> Field -> Given -> IO (Maybe Given)
    field previous f g = case f.fieldKind of
        SecretField place _ -> do
            keepable <- isRight <$> keepableSecret f
            keep <-
                if keepable
                    then yes ("Keep the " <> f.fieldLabel <> " already stored in " <> Text.pack place.secretPath <> "?")
                    else pure (Just False)
            case keep of
                Nothing -> pure Nothing
                Just True -> pure (Just g{givenSecrets = Map.insert f.fieldName KeepStored g.givenSecrets})
                Just False -> do
                    prompt (f.fieldLabel <> hint f <> ", not shown as you type")
                    got <- readMasked tty
                    case got of
                        Nothing -> pure Nothing
                        Just (Left why) -> again [why]
                        Just (Right s) -> case checkSecret f s of
                            [] -> do
                                putLines tty ["received"]
                                pure (Just g{givenSecrets = Map.insert f.fieldName (NewSecret s) g.givenSecrets})
                            why -> again why
        Confirm -> do
            ok <- yes f.fieldLabel
            case ok of
                Nothing -> pure Nothing
                Just True -> value "yes"
                Just False -> again (checkValue f "no")
        Choice os -> do
            putLines tty (zipWith (\k o -> "  " <> tshow k <> ") " <> oneLine o) [1 :: Int ..] os)
            public $ \t -> case readMaybe (Text.unpack t) of
                Just k | t `notElem` os, k >= 1, k <= length os -> os !! (k - 1)
                _ -> t
        TextField _ -> public id
      where
        again why = putLines tty (map oneLine why) >> field previous f g
        value v = pure (Just g{givenValues = Map.insert f.fieldName v g.givenValues})
        before = Map.lookup f.fieldName previous
        public meaning = do
            prompt (f.fieldLabel <> hint f <> maybe "" (\v -> " [Enter keeps " <> v <> "]") before)
            got <- readPublic tty
            case got of
                Nothing -> pure Nothing
                Just (Left why) -> again [why]
                Just (Right "") | Just v <- before -> value v
                Just (Right t) -> case checkValue f (meaning t) of
                    [] -> value (meaning t)
                    why -> again why

    hint f = if Text.null f.fieldHint then "" else " (" <> f.fieldHint <> ")"
    prompt t = put tty (oneLine t <> ": ")

    -- never yes by default
    yes :: Text -> IO (Maybe Bool)
    yes t = do
        put tty (oneLine t <> " [y/N] ")
        line <- readPublic tty
        pure (either (const False) ((`elem` ["y", "yes"]) . Text.toLower) <$> line)

-------------------------------------------------------------------------------
-- markdown-eye

-- | What a form opens with: values to offer again, secrets that could be kept,
-- what was wrong with the last try.
data FormContext = FormContext
    { formValues :: Map Text Text
    , formKeepable :: Set Text
    , formProblems :: [Text]
    }
    deriving (Show, Eq)

emptyForm :: FormContext
emptyForm = FormContext Map.empty Set.empty []

{- | The question as markdown with a @form@ block. The block is one line of
JSON, so nothing in it can close its fence, and every other line is one of
ours. A secret never has a default.
-}
formMarkdown :: FormContext -> Question -> Text
formMarkdown ctx q =
    Text.unlines $
        concat
            [ ["# " <> plain q.questionTitle, ""]
            , concat [["**" <> plain p <> "**", ""] | p <- ctx.formProblems]
            , concat [["- " <> plain k <> ": " <> code v] | (k, v) <- q.questionAbout]
            , [""]
            , concat (zipWith numbered [1 :: Int ..] q.questionSteps)
            , ["", "```form", Text.decodeUtf8 (LByteString.toStrict (Aeson.encode (object ["fields" .= concatMap entry fields]))), "```"]
            ]
  where
    fields = q.questionFields
    numbered n s =
        (tshow n <> ". " <> plain s.stepText)
            : ["   - <" <> plain l <> ">" | Just l <- [s.stepLink]]
                <> ["   - " <> plain k <> ": " <> code v | (k, v) <- s.stepCopy]
    plain = Text.map (\c -> if c `elem` ("`<>*_[]\\" :: String) then ' ' else c) . oneLine
    code v = "`" <> Text.replace "`" "'" (oneLine v) <> "`"

    entry :: Field -> [Value]
    entry f = case f.fieldKind of
        Confirm -> [widget "question" f.fieldName f.fieldLabel []]
        TextField _ -> [widget "entry" f.fieldName (labelled f " (public)") (was f)]
        Choice os -> [widget "list" f.fieldName (labelled f "") (("options" .= os) : was f)]
        SecretField p _ ->
            [widget "question" (keepName f) ("Keep the " <> f.fieldLabel <> " already stored in " <> Text.pack p.secretPath) [] | Set.member f.fieldName ctx.formKeepable]
                <> [widget "password" f.fieldName (labelled f "") []]
    was f = ["default" .= v | Just v <- [Map.lookup f.fieldName ctx.formValues]]
    labelled f extra = f.fieldLabel <> (if Text.null f.fieldHint then "" else " (" <> f.fieldHint <> ")") <> extra
    widget :: Text -> Text -> Text -> [(Aeson.Key, Value)] -> Value
    widget kind name label rest = object (["name" .= name, "type" .= kind, "label" .= oneLine label] <> rest)

-- | Not a field's name: a colon is not allowed in one.
keepName :: Field -> Text
keepName f = "keep:" <> f.fieldName

{- | What the form printed. The JSON decoder's own message is dropped: it quotes
its input, and that may be the secret.
-}
parseForm :: Question -> ByteString -> Either [Text] Given
parseForm q bytes = case Aeson.decodeStrict' bytes :: Maybe (Map Text Text) of
    Nothing -> Left ["the form's answer could not be read"]
    Just answers ->
        let of' name = Map.lookup name answers
            secretOf f
                | of' (keepName f) == Just "yes" = Just KeepStored
                | otherwise = case of' f.fieldName of
                    Just v | not (Text.null v) -> Just (NewSecret (mkSecret (Text.encodeUtf8 v)))
                    _ -> Nothing
         in Right
                Given
                    { givenValues = Map.fromList [(f.fieldName, Text.strip v) | f <- q.questionFields, not (isSecret f), Just v <- [of' f.fieldName]]
                    , givenSecrets = Map.fromList [(f.fieldName, s) | f <- q.questionFields, isSecret f, Just s <- [secretOf f]]
                    }

isSecret :: Field -> Bool
isSecret f = case f.fieldKind of
    SecretField _ _ -> True
    _ -> False

askInWindow :: FilePath -> Question -> IO Bool
askInWindow exe q = do
    previous <- previousValues q <$> readAnswer q
    keepable <- Set.fromList . rights <$> forM (filter isSecret q.questionFields) (\f -> (f.fieldName <$) <$> keepableSecret f)
    go (FormContext previous keepable [])
  where
    go ctx = do
        got <- runForm (formMarkdown ctx q)
        case got of
            Nothing -> pure False
            Just bytes
                | null q.questionFields -> do
                    state <- questionState q
                    case state of
                        Settled _ -> pure True
                        _ -> go ctx{formProblems = [stateReason q state]}
                | otherwise -> case parseForm q bytes of
                    Left why -> go ctx{formProblems = why}
                    Right given -> do
                        by <- login
                        stored <- storeAnswer (Asker by "run up --ask=markdown-eye" False) q given
                        case stored of
                            Right _ -> pure True
                            Left why -> do
                                state <- questionState q
                                case state of
                                    Settled _ -> pure True
                                    _ -> go ctx{formValues = Map.filterWithKey (\k v -> valid k v) given.givenValues, formProblems = why}
    valid k v = or [null (checkValue f v) | f <- q.questionFields, f.fieldName == k]

    -- read here and not through a tracked command, whose report would carry
    -- the output
    runForm markdown =
        withCreateProcess (proc exe ["run", "--mode", "form"]){std_in = CreatePipe, std_out = CreatePipe, close_fds = True} $ \mi mo _ ph ->
            case (mi, mo) of
                (Just i, Just o) -> do
                    -- a window that died before reading is its exit code's to tell
                    void (try (ByteString.hPut i (Text.encodeUtf8 markdown) >> hClose i) :: IO (Either IOException ()))
                    out <- ByteString.hGetContents o
                    code <- waitForProcess ph
                    pure (if code == ExitSuccess then Just out else Nothing)
                _ -> pure Nothing

-------------------------------------------------------------------------------
-- run answer

data AnswerArgs = AnswerArgs
    { answerName :: Text
    , answerValue :: [Text]
    -- ^ @NAME=VALUE@
    , answerConfirm :: [Text]
    , answerSecret :: [Text]
    -- ^ to be typed masked
    , answerSecretFrom :: [Text]
    -- ^ @NAME=FILE@
    , answerKeep :: [Text]
    , answerReplace :: Bool
    }
    deriving (Eq, Ord, Show, Generic)

instance FromJSON AnswerArgs
instance ToJSON AnswerArgs

-- | At the first @=@.
splitPair :: Text -> Maybe (Text, Text)
splitPair t = case Text.breakOn "=" t of
    (k, rest) | not (Text.null k), Just v <- Text.stripPrefix "=" rest -> Just (k, v)
    _ -> Nothing

-- | Answer one of these questions with what a command line gave.
answerWith :: AnswerArgs -> [Question] -> IO (Either [Text] Question)
answerWith args qs = case [q | q <- qs, q.questionName == args.answerName] of
    [] -> pure (Left ["no question named " <> args.answerName <> "; the graph asks: " <> (if null qs then "nothing" else Text.intercalate ", " (map questionName qs))])
    [q] -> do
        let pairs flag = map (maybe (Left (flag <> " takes NAME=...")) Right . splitPair)
            values = pairs "--value" args.answerValue
            files = pairs "--secret-from" args.answerSecretFrom
            named = map fst (rights values) <> args.answerConfirm <> args.answerSecret <> map fst (rights files) <> args.answerKeep
            wrong =
                concat
                    [ lefts values
                    , lefts files
                    , ["a field is given twice" | length (nub named) /= length named]
                    , -- before anything is asked for or read
                      [w | (k, v) <- rights values, f <- q.questionFields, f.fieldName == k, isSecret f, w <- checkValue f v]
                    , ["not a secret field: " <> k | k <- args.answerSecret, k `notElem` [f.fieldName | f <- q.questionFields, isSecret f]]
                    ]
        if not (null wrong)
            then pure (Left wrong)
            else do
                read' <- forM (rights files) $ \(k, path) -> fmap ((,) k . NewSecret) <$> secretFrom path
                typed <- typedSecrets q
                case lefts read' <> either pure (const []) typed of
                    why@(_ : _) -> pure (Left why)
                    [] -> do
                        by <- login
                        let given =
                                Given
                                    { givenValues = Map.fromList (rights values <> [(k, "yes") | k <- args.answerConfirm])
                                    , givenSecrets = Map.fromList (rights read' <> either (const []) id typed <> [(k, KeepStored) | k <- args.answerKeep])
                                    }
                        (q <$) <$> storeAnswer (Asker by "run answer" args.answerReplace) q given
    _ -> pure (Left ["several questions are named " <> args.answerName])
  where
    typedSecrets q
        | null args.answerSecret = pure (Right [])
        | otherwise = do
            got <- withTty $ \tty -> forM args.answerSecret $ \k -> do
                put tty (oneLine (Text.concat [f.fieldLabel | f <- q.questionFields, f.fieldName == k]) <> ", not shown as you type: ")
                fmap (fmap ((,) k . NewSecret)) <$> readMasked tty
            pure $ case got of
                Nothing -> Left "--secret needs a terminal (or give --secret-from NAME=FILE)"
                Just entries -> maybe (Left "nothing was typed") sequence (sequence entries)

    -- one line end is the file's, not the secret's
    secretFrom path = do
        bytes <- try (withBinaryFile (Text.unpack path) ReadMode (`ByteString.hGet` 8192))
        pure $ case bytes of
            Left (_ :: IOException) -> Left ("--secret-from: cannot read " <> path)
            Right b -> Right (mkSecret (chomp b))
    chomp b = case ByteString.stripSuffix "\n" b of
        Just rest -> maybe rest id (ByteString.stripSuffix "\r" rest)
        Nothing -> b
