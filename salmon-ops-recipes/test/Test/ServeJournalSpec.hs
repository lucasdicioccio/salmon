{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | @run serve --journal@: the declarations survive a restart, and only the
declarations ("Salmon.Actions.Serve.Journal", 'Serve.serveJournaled').

Three layers. The format and the bookkeeping as properties, without a loop.
The loop in this process, over a journal in a temporary directory: any
sequence of commands, cut anywhere by a restart, against the same sequence
without one; and beside a followed registry. Then @salmon-ops-serve-fixture@
as a real process that is stopped, killed (@SIGKILL@) and started again.
-}
module Test.ServeJournalSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar)
import Control.Concurrent.STM (atomically, writeTChan)
import Control.Exception (IOException, bracket, throwIO, try)
import Control.Monad (foldM, forM, forM_, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), decode, encode)
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as LByteString
import Data.Functor.Contravariant (contramap)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (foldl', isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import qualified Network.HTTP.Client as HTTP
import qualified Network.HTTP.Client.Internal as HTTP (makeConnection)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBytes
import System.Directory (createDirectory, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, listDirectory, removeDirectoryRecursive, removeFile, renameDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (Handle, IOMode (..), hClose, hFlush, hPutStrLn, openFile, stderr)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getPid, getProcessExitCode, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Test.QuickCheck hiding ((.&.))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.Follow as Follow
import Salmon.Actions.Follow (Entry (..))
import qualified Salmon.Actions.Follow.Scheduler as Scheduler
import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.Serve (Epoch (..), Line (..), NodeState (..), Origin (..), Producer (..), World (..))
import qualified Salmon.Actions.Serve.Journal as Journal
import Salmon.Actions.Serve.Journal (Book (..), Declared (..), Journal, JournalStatus (..), Opened (..), Record (..), Source (..), State (..))
import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension, Track', deps, down, nodeps, op, ref, up)
import qualified Salmon.Op.Ledger as Ledger
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef, unRef)
import Salmon.Op.Track (Track (..))
import qualified Salmon.Op.Window as Window
import Salmon.Reporter (Reporter, silent)
import Test.Harness (capture, replaceFile, withSocketDir, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Actions.Serve (journal)"
        [ testGroup
            "the format"
            [ testProperty "a snapshot reads back as the state it is of" prop_snapshotRoundTrip
            , testProperty "the lines of a history read back as its last state, and as its snapshot does" prop_historyRoundTrip
            , testProperty "a last line cut anywhere leaves the state before it, and says so" prop_cutLastLine
            , testProperty "one byte changed is never read as something else" prop_oneByteChanged
            , testProperty "no reason to refuse a file quotes it" prop_reasonsQuoteNothing
            , testProperty "saying the same again writes nothing" prop_repeatedWritesNothing
            , testProperty "a label's new document takes only that label's own" prop_reconcile
            , testCase "a record about a declaration nobody made is refused" unknownDeclaration
            ]
        , testGroup
            "the file"
            [ testProperty "after any changes it is bounded, private, and says the last state" prop_fileBounded
            , testCase "what is refused, and left as it was" refusals
            , testCase "two at once: the second is refused, and has it once the first is gone" twoAtOnce
            ]
        , testGroup
            "the loop"
            [ testProperty "what a journal replays is the ledger the loop ended with" prop_replayIsTheLedger
            , testProperty "a restart anywhere in a sequence of commands does not show in the world" prop_restartDoesNotShow
            , testCase "a declaration is in the file before anything acts on it, and so is a retraction" recordedBeforeThePass
            , testCase "a teardown that failed is taken up again by the next start" teardownTakenUpAgain
            , testCase "a journal that cannot be written: said, shown by status, and made up for" writeFailure
            , testCase "a full down at shutdown is not recorded: the next start declares the same" fullDownNotRecorded
            , testCase "a directive that does not read back is said when it is declared, not at the next start" oneWayDirective
            , testCase "without a journal, Settle and DocumentTaken do nothing" nothingWithoutAJournal
            ]
        , testGroup
            "beside a followed registry"
            [ testCase "a seed retired while the loop was down is taken down, without being brought up first" retiredWhileDown
            , testCase "the registry away: the journal stands, not an older cached document" journalBeforeCache
            , testCase "a new document with a seed that cannot be declared retires nothing" brokenDocumentRetiresNothing
            , testCase "a seed typed by hand, another label's, and a label not followed any more, all stay" othersStay
            , testCase "the same directive in other words is the same declaration" sameDirectiveOtherWords
            ]
        , testGroup
            "a real process"
            [ testCase "stopped, and killed: declared again, and converged" (withFixture stoppedAndKilled)
            , testCase "killed between a down and its pass: taken down by the next start" (withFixture killedBeforeTheDown)
            , testCase "killed while it held a service that lives on: the next one gets the journal" (withFixture lockNotInherited)
            , testCase "a second one on the same file, --follow-switch, and a damaged file: refused, nothing touched" (withFixture refusedStarts)
            , testCase "a document changed while it was down: what it lost is taken down" (withFixture documentChangedWhileDown)
            , testCase "a first document that cannot be declared whole, then one that can: what it lost is taken down then" (withFixture documentMended)
            ]
        ]

-------------------------------------------------------------------------------
-- the format

-- | What can happen to a book; a key stands for a directive.
data Change
    = Up Int Who
    | Down Int
    | Retire [Int]
    | Gone [Int]
    | Taken Text
    deriving (Show)

data Who = ByHand | ByLabel Text
    deriving (Show, Eq)

genChange :: Gen Change
genChange =
    frequency
        [ (6, Up <$> key <*> genWho)
        , (2, Down <$> key)
        , (2, Retire <$> listOf1 key)
        , (2, Gone <$> listOf1 key)
        , (1, Taken <$> genLabel)
        ]
  where
    key = choose (0, 5)

genWho :: Gen Who
genWho = frequency [(1, pure ByHand), (2, ByLabel <$> genLabel)]

genLabel :: Gen Text
genLabel = elements ["web", "db"]

genHistory :: Gen [Change]
genHistory = choose (0, 25) >>= (`vectorOf` genChange)

keyOf :: Int -> LByteString.ByteString
keyOf = encode . directiveOf

-- | With things a file has to be careful about: line ends, quotes, a NUL.
directiveOf :: Int -> Value
directiveOf n = toJSON (Map.fromList [("n" :: Text, toJSON n), ("text", String ("s3cret " <> Text.replicate n "é\n\"\\\0"))])

declared :: Int -> Bool -> Who -> Declared
declared n live who =
    Declared
        { declaredKey = keyOf n
        , declaredUp = live
        , declaredFits = True
        , declaredSource = case who of
            ByHand -> if even n then SourceStdin else SourceNamed "sock#1"
            ByLabel l -> SourceDocument "/reg" l "doc" "abc"
        , declaredWords = ["--n", Text.pack (show n), "a\nb"]
        , declaredDirective = directiveOf n
        }

emptyBook :: Book
emptyBook = Book Journal.emptyState Map.empty Set.empty

change :: Book -> Change -> Book
change b c = case c of
    Up n who -> Journal.declareIn (declared n True who) b
    Down n -> retire [n] (Journal.declareIn (declared n False ByHand) b)
    Retire ns -> retire ns b
    Gone ns -> Journal.alignTo (\k -> if k `elem` map keyOf ns && not (live k) then Nothing else Just (live k)) b
    Taken l -> Journal.noteLabel l b
  where
    retire ns bk = Journal.alignTo (\k -> Just (k `notElem` map keyOf ns && liveIn bk k)) bk
    live = liveIn b

liveIn :: Book -> LByteString.ByteString -> Bool
liveIn b k = maybe False Journal.entryLive ((`Map.lookup` stateEntries (bookState b)) =<< Map.lookup k (bookKeys b))

-- | A state but for the next id, which a snapshot does not keep.
said :: State -> (Map.Map Int Journal.Entry, Set.Set Text)
said st = (stateEntries st, stateLabels st)

-- | Every state of a history, the first empty; and the records between them.
unfolded :: [Change] -> ([State], [Record])
unfolded cs =
    let states = map bookState (scanl change emptyBook cs)
     in (states, [r | (a, b) <- zip states (drop 1 states), Just r <- [Journal.delta a b]])

fileOf :: [Record] -> ByteString.ByteString
fileOf rs = Journal.renderSnapshot "me" Journal.emptyState <> ByteString.concat (map Journal.renderRecord rs)

prop_snapshotRoundTrip :: Property
prop_snapshotRoundTrip = forAll genHistory $ \cs ->
    let st = last (fst (unfolded cs))
     in fmap (\(s, cut) -> (said s, cut)) (Journal.readState "me" (Journal.renderSnapshot "me" st)) === Right (said st, False)

prop_historyRoundTrip :: Property
prop_historyRoundTrip = forAllShrink genHistory (shrinkList (const [])) $ \cs ->
    let (states, rs) = unfolded cs
     in fmap (\(s, cut) -> (said s, cut)) (Journal.readState "me" (fileOf rs)) === Right (said (last states), False)

prop_cutLastLine :: Property
prop_cutLastLine = forAll (genHistory `suchThat` (not . null . snd . unfolded)) $ \cs ->
    let rs = snd (unfolded cs)
        before = fileOf (init rs)
        lastLine = Journal.renderRecord (last rs)
        expected = either (error . Text.unpack) (said . fst) (Journal.readState "me" before)
     in conjoin
            [ counterexample ("cut at " <> show n) $
                fmap (\(s, cut) -> (said s, cut)) (Journal.readState "me" (before <> ByteString.take n lastLine)) === Right (expected, n > 0)
            | n <- [0 .. ByteString.length lastLine - 1]
            ]

prop_oneByteChanged :: Property
prop_oneByteChanged = forAll (genHistory `suchThat` (not . null . snd . unfolded)) $ \cs ->
    let rs = snd (unfolded cs)
        file = fileOf rs
        whole = fmap (said . fst) (Journal.readState "me" file)
        withoutLast = fmap (said . fst) (Journal.readState "me" (fileOf (init rs)))
     in forAll (choose (0, ByteString.length file - 1)) $ \at ->
            forAll (arbitrary `suchThat` (/= ByteString.index file at)) $ \byte ->
                let (a, b) = ByteString.splitAt at file
                    damaged = a <> ByteString.cons byte (ByteString.drop 1 b)
                 in case Journal.readState "me" damaged of
                        Left _ -> property True
                        -- only the very last line end can go: a cut line
                        Right (s, cut) -> counterexample "read as something else" (cut && Right (said s) == withoutLast && at == ByteString.length file - 1 && isRight whole)
  where
    isRight = either (const False) (const True)

prop_reasonsQuoteNothing :: Property
prop_reasonsQuoteNothing = forAll (genHistory `suchThat` (not . null . snd . unfolded)) $ \cs ->
    let file = fileOf (snd (unfolded cs))
     in forAll (choose (0, ByteString.length file - 2)) $ \at ->
            let (a, b) = ByteString.splitAt at file
             in case Journal.readState "me" (a <> "?" <> ByteString.drop 1 b) of
                    Left why -> counterexample (Text.unpack why) (not ("s3cret" `Text.isInfixOf` why) && Text.length why < 200)
                    Right _ -> property True

prop_repeatedWritesNothing :: Property
prop_repeatedWritesNothing = forAll genHistory $ \cs -> forAll (choose (0, 5)) $ \n -> forAll genWho $ \who ->
    let once = change (foldl' change emptyBook cs) (Up n who)
     in Journal.delta (bookState once) (bookState (change once (Up n who))) === Nothing

prop_reconcile :: Property
prop_reconcile = forAll genHistory $ \cs -> forAll genLabel $ \lbl -> forAll (sublistOf [0 .. 5]) $ \new ->
    let b = foldl' change emptyBook (cs <> [Up n (ByLabel lbl) | n <- new])
        (b', retired) = Journal.reconcile lbl (Set.fromList (map keyOf new)) b
        entry bk n = (`Map.lookup` stateEntries (bookState bk)) =<< Map.lookup (keyOf n) (bookKeys bk)
        wanted e = Journal.entryByHand e || not (Set.null (Set.delete lbl (Journal.entryLabels e)))
     in conjoin
            [ counterexample (show n) $ case entry b n of
                Just e
                    | Journal.entryLive e
                    , Set.member lbl (Journal.entryLabels e)
                    , n `notElem` new ->
                        if wanted e
                            then property (keyOf n `notElem` retired && fmap Journal.entryLabels (entry b' n) == Just (Set.delete lbl (Journal.entryLabels e)))
                            else property (keyOf n `elem` retired)
                other -> property (keyOf n `notElem` retired && entry b' n == other)
            | n <- [0 .. 5]
            ]

unknownDeclaration :: Assertion
unknownDeclaration =
    forM_ [Record [] [7] [] [], Record [] [] [7] []] $ \r ->
        assertBool "" (either ("line 2" `Text.isInfixOf`) (const False) (Journal.readState "me" (fileOf [r])))

-------------------------------------------------------------------------------
-- the file

opening :: FilePath -> IO (Journal, Opened)
opening path = Journal.openJournal path "me" >>= either (assertFailure . Text.unpack) pure

{- | Entries of up to 30 kB, so that the bound is reached again and again. The
size is checked after each change, and now and then the file is read by
another opening of it.
-}
prop_fileBounded :: Property
prop_fileBounded = withMaxSuccess 25 $ forAll (choose (20, 60) >>= (`vectorOf` ((,) <$> genChange <*> choose (0, 30000)))) $ \cs -> ioProperty $ withTempDir $ \dir -> do
    let path = dir </> "journal"
    (j0, _) <- opening path
    rewrites <- newIORef (0 :: Int)
    ((j, book, _), checks) <- foldM (one path rewrites) ((j0, emptyBook, (0, 0)), []) cs
    Journal.closeJournal j
    (j', o) <- opening path
    Journal.closeJournal j'
    n <- readIORef rewrites
    files <- listDirectory dir
    pure $ cover 50 (n > 0) "rewritten" $ conjoin (checks <> [said (openedState o) === said (bookState book), openedCut o === False, sort files === ["journal", "journal.lock"]])
  where
    one path rewrites ((j, book, (size, most)), checks) (c, pad) = do
        let book' = padded pad (change book c)
        writeIORef (Journal.journalBook j) book'
        written <- Journal.recordBook j
        size' <- ByteString.length <$> ByteString.readFile path
        when (size' < size) $ modifyIORef' rewrites (+ 1)
        mode <- fileMode <$> getFileStatus path
        let snap = ByteString.length (Journal.renderSnapshot "me" (bookState book'))
            -- the largest any snapshot so far could have been
            largest = max snap most
        -- a restart now and then
        j' <- if pad `mod` 5 == 0 then Journal.closeJournal j >> fst <$> opening path else pure j
        pure ((j', book', (size', largest)), checks <> [written === Right (), mode .&. 0o777 === 0o600, counterexample (show (size', snap)) (size' <= largest + max Journal.slackBytes largest)])
    padded pad b = case Map.lookupMax (stateEntries (bookState b)) of
        Just (i, e) | Journal.entryId e == i, i == stateNext (bookState b) - 1 -> b{bookState = (bookState b){stateEntries = Map.insert i e{Journal.entryDirective = String (Text.replicate pad "x")} (stateEntries (bookState b))}}
        _ -> b

refusals :: Assertion
refusals = withTempDir $ \dir -> do
    let path = dir </> "journal"
        good = fileOf (snd (unfolded [Up 1 ByHand, Up 2 ByHand, Down 1]))
        refusedWith what why = do
            before <- ByteString.readFile path
            r <- Journal.openJournal path "me"
            case r of
                Right (j, _) -> Journal.closeJournal j >> assertFailure (what <> ": taken")
                Left said' -> do
                    assertBool (what <> ": " <> Text.unpack said') (why `Text.isInfixOf` said')
                    assertBool "it quotes the file" (not ("s3cret" `Text.isInfixOf` said'))
            assertEqual (what <> ": the file as it was") before =<< ByteString.readFile path
        write bytes = ByteString.writeFile path bytes >> setFileMode path 0o600
    write ""
    refusedWith "an empty file" "it is empty"
    write "hello\n"
    refusedWith "no journal" "does not start as a journal"
    write (Char8.takeWhile (/= '\n') good)
    refusedWith "a header cut short" "does not start as a journal"
    write (Journal.renderSnapshot "other" Journal.emptyState)
    refusedWith "another program's" "it is the journal of other, and this is me"
    write "{\"salmon-journal\":2,\"program\":\"me\"}\n"
    refusedWith "a later format" "format 2"
    let (l1, rest) = ByteString.breakSubstring "s3cret" good
    write (l1 <> "s3creT" <> ByteString.drop 6 rest)
    refusedWith "damage in the middle" "line 2: it is damaged"
    write good
    setFileMode path 0o640
    refusedWith "readable by others" "others can read"
    setFileMode path 0o600
    (j, o) <- opening path
    Journal.closeJournal j
    assertEqual "mended, it is taken" [False, True] (map Journal.entryLive (Map.elems (stateEntries (openedState o))))
    assertBool "no directory is made" . either ("does not exist" `Text.isInfixOf`) (const False) =<< Journal.openJournal (dir </> "not-mounted" </> "journal") "me"
    createDirectory (dir </> "d")
    assertBool "a directory" . either ("not a regular file" `Text.isInfixOf`) (const False) =<< Journal.openJournal (dir </> "d") "me"

twoAtOnce :: Assertion
twoAtOnce = withTempDir $ \dir -> do
    (j, _) <- opening (dir </> "journal")
    second <- Journal.openJournal (dir </> "journal") "me"
    assertBool "" (either ("another process" `Text.isInfixOf`) (const False) second)
    Journal.closeJournal j
    (j', _) <- opening (dir </> "journal")
    Journal.closeJournal j'

-------------------------------------------------------------------------------
-- the loop

newtype Spec = Spec {specNames :: [String]}
    deriving (Eq, Show, Generic)

instance ToJSON Spec
instance FromJSON Spec

-- | In any order: the words are not the directive.
parseSpec :: [String] -> Either Text Spec
parseSpec [] = Left "expected a name"
parseSpec args = Right (Spec (sort args))

-- | What ran, newest first: @up NAME@, @down NAME@.
type Trace = IORef [String]

{- | Nodes that note what is done to them. One whose name starts with @stuck@
cannot be taken down; @during@ runs in each action.
-}
program :: Trace -> (String -> IO ()) -> Track' Spec
program trace during = Track $ \spec ->
    op "journal-root" (deps (map nodeOp (specNames spec))) $ \a -> a{ref = mkRef "journal-root" (specNames spec)}
  where
    nodeOp name =
        op "journal-node" nodeps $ \a ->
            a
                { ref = mkRef "journal-node" name
                , up = note ("up " <> name)
                , down = do
                    note ("down " <> name)
                    when (take 5 name == "stuck") (throwIO (userError "stuck"))
                }
    note what = atomicModifyIORef' trace (\t -> (what : t, ())) >> during what

opened' :: FilePath -> IO (Serve.Journaled Spec)
opened' path = Serve.openJournaled path "me" >>= either (assertFailure . Text.unpack) pure

-- | One process's worth of loop: the journal opened, these lines, closed.
session :: FilePath -> Track' Spec -> [Line] -> IO (World Spec Spec, [Serve.Report])
session path prog ls = sessionOf path prog [Producer $ \inbox -> atomically (mapM_ (writeTChan inbox) (Settle (Origin "startup") : ls <> [Eof Stdin]))]

sessionOf :: FilePath -> Track' Spec -> [Producer] -> IO (World Spec Spec, [Serve.Report])
sessionOf path prog producers =
    bracket (opened' path) (Journal.closeJournal . Serve.journaledFile) $ \j -> do
        (r, readReports) <- capture
        w <- looped (Just j) r Nothing prog producers
        (,) w <$> readReports

looped :: Maybe (Serve.Journaled Spec) -> Reporter Serve.Report -> Maybe Serve.Followed -> Track' Spec -> [Producer] -> IO (World Spec Spec)
looped j r followed prog =
    Serve.serveJournaled j Serve.UntilQuit Window.noWindows silent (const (pure ())) [] Nothing True (contramap Serve.attributed r) (silent :: Reporter (Serve.Attributed (UpDown.Report Extension))) parseSpec (Configure pure) prog followed

typed :: [String] -> [Line]
typed = map (Line Stdin)

genCommands :: Gen [String]
genCommands = choose (1, 14) >>= (`vectorOf` command)
  where
    command = frequency [(4, ("up " <>) <$> seed), (3, ("down " <>) <$> seed), (2, ("only " <>) <$> seed), (1, pure "clear"), (1, pure "converge")]
    seed = elements ["a", "a b", "b c", "stuck", "a stuck"]

-- | Everything of a world a restart is to keep: who wants what, in which order declared, and how far each node is.
shapeOf :: World Spec Spec -> (Map.Map LByteString.ByteString Ledger.Contribution, [LByteString.ByteString], [(Text, String)])
shapeOf w = (worldLedger w, map epochKey (worldEpochs w), [(unRef r, show (nodeDirection st, nodeConvergence st)) | (r, st) <- Map.toList (worldNodes w)])

prop_replayIsTheLedger :: Property
prop_replayIsTheLedger = forAllShrink ((,) <$> genCommands <*> arbitrary) (\(cs, b) -> [(cs', b) | cs' <- shrinkList (const []) cs, not (null cs')]) $ \(cmds, auto) -> ioProperty $ withTempDir $ \dir -> do
    trace <- newIORef []
    let prog = program trace (const (pure ()))
        path = dir </> "journal"
    (w, _) <- session path prog (typed (["autoconverge off" | not auto] <> cmds))
    j <- opened' path
    Journal.closeJournal (Serve.journaledFile j)
    let replayed = fst (Serve.replayWorld prog (Serve.journaledEntries j)) :: World Spec Spec
        (ledger, order, _) = shapeOf w
        (ledger', order', _) = shapeOf replayed
    pure $ counterexample (unlines cmds) (ledger' === ledger .&&. order' === order)

prop_restartDoesNotShow :: Property
prop_restartDoesNotShow = forAllShrink ((,) <$> genCommands <*> genCommands) (\(a, b) -> [(a', b) | a' <- shrinkList (const []) a] <> [(a, b') | b' <- shrinkList (const []) b]) $ \(before, after) -> ioProperty $ withTempDir $ \dir -> do
    trace <- newIORef []
    let prog = program trace (const (pure ()))
        -- a pass to end with, so that both have tried everything there is
        ending = ["converge"]
    (whole, _) <- session (dir </> "whole") prog (typed ("supervise off" : before <> after <> ending))
    _ <- session (dir </> "parts") prog (typed ("supervise off" : before))
    (parts, _) <- session (dir </> "parts") prog (typed ("supervise off" : after <> ending))
    pure $ counterexample (unlines (before <> ["-- restart"] <> after)) (shapeOf parts === shapeOf whole)

entriesOf :: FilePath -> IO [(Bool, [Text])]
entriesOf path = do
    bytes <- ByteString.readFile path
    (st, _) <- either (assertFailure . Text.unpack) pure (Journal.readState "me" bytes)
    pure [(Journal.entryLive e, Journal.entryWords e) | e <- Map.elems (stateEntries st)]

recordedBeforeThePass :: Assertion
recordedBeforeThePass = withTempDir $ \dir -> do
    trace <- newIORef []
    seen <- newIORef []
    let path = dir </> "journal"
        prog = program trace $ \what -> entriesOf path >>= \es -> modifyIORef' seen ((what, es) :)
    _ <- session path prog (typed ["up a", "only b"])
    found <- reverse <$> readIORef seen
    assertEqual
        ""
        [ ("up a", [(True, ["a"])])
        , ("down a", [(False, ["a"]), (True, ["b"])])
        , ("up b", [(False, ["a"]), (True, ["b"])])
        ]
        (filter ((`elem` ["up a", "down a", "up b"]) . fst) (dedupe found))
    assertEqual "and gone once it is down" [(True, ["b"])] =<< entriesOf path
  where
    dedupe = foldr (\x acc -> if any ((== fst x) . fst) acc then acc else x : acc) []

teardownTakenUpAgain :: Assertion
teardownTakenUpAgain = withTempDir $ \dir -> do
    trace <- newIORef []
    let path = dir </> "journal"
        prog = program trace (const (pure ()))
    _ <- session path prog (typed ["supervise off", "up a", "up stuck", "down stuck"])
    assertEqual "" [(True, ["a"]), (False, ["stuck"])] =<< entriesOf path
    writeIORef trace []
    (_, reports) <- session path prog (typed ["supervise off", "status"])
    ran <- readIORef trace
    assertBool (show ran) ("down stuck" `elem` ran && "up stuck" `notElem` ran && "down a" `notElem` ran)
    assertEqual "" [(1, 1)] [(live, retiring) | Serve.JournalReplayed _ False live retiring False <- reports]
    assertEqual "" [(1, 1, 0)] [(statusLive s, statusRetiring s, statusUnrecorded s) | Serve.JournalReport s <- reports]

{- | A journal whose last line was cut has to be rewritten by the next change,
which needs its directory: taking that away makes the write fail.
-}
writeFailure :: Assertion
writeFailure = withTempDir $ \dir -> do
    trace <- newIORef []
    let home = dir </> "home"
        path = home </> "journal"
    createDirectory home
    _ <- session path (program trace (const (pure ()))) (typed ["up a"])
    ByteString.appendFile path "0123 {\"set\""
    let away = dir </> "away"
        prog = program trace $ \what -> when (what == "up b") (renameDirectory away home)
    (w, reports) <-
        sessionOf path prog [Producer $ \inbox -> renameDirectory home away >> atomically (mapM_ (writeTChan inbox) (Settle Stdin : typed ["supervise off", "autoconverge off", "up b", "status", "converge", "status"] <> [Eof Stdin]))]
    assertEqual "the cut line is said" [True] [cut | Serve.JournalReplayed _ _ _ _ cut <- reports]
    assertBool "the failure is said" (not (null [() | Serve.JournalFailed _ _ <- reports]))
    assertEqual "shown by status, and made up for" [(2, 1, True), (2, 0, False)] [(statusLive s, statusUnrecorded s, isJust (statusWhy s)) | Serve.JournalReport s <- reports]
    assertEqual "the loop went on" [["a"], ["b"]] (liveWords w)
    assertEqual "" [(True, ["a"]), (True, ["b"])] =<< entriesOf path

fullDownNotRecorded :: Assertion
fullDownNotRecorded = withTempDir $ \dir -> do
    trace <- newIORef []
    let path = dir </> "journal"
        prog = program trace (const (pure ()))
    _ <- sessionOf path prog [Producer $ \inbox -> atomically (mapM_ (writeTChan inbox) (Settle Stdin : typed ["up a", "up b", "down b"] <> [ShutdownFullDown (Origin "init") 10]))]
    ran <- readIORef trace
    assertBool (show ran) ("down a" `elem` ran)
    assertEqual "" [(True, ["a"])] =<< entriesOf path

-- | Encodes to something it does not read back as.
newtype OneWay = OneWay String

instance ToJSON OneWay where
    toJSON (OneWay s) = toJSON s

instance FromJSON OneWay where
    parseJSON _ = pure (OneWay "something else")

oneWayDirective :: Assertion
oneWayDirective = withTempDir $ \dir -> do
    let path = dir </> "journal"
        prog = Track $ \(OneWay s) -> op "one-way" nodeps $ \a -> a{ref = mkRef "one-way" s}
    j <- Serve.openJournaled path "me" >>= either (assertFailure . Text.unpack) pure
    (r, readReports) <- capture
    _ <-
        Serve.serveJournaled (Just j) Serve.UntilQuit Window.noWindows silent (const (pure ())) [] Nothing True (contramap Serve.attributed r) silent (Right . concat) (Configure (pure . OneWay)) prog Nothing [Producer $ \inbox -> atomically (mapM_ (writeTChan inbox) (typed ["up a", "status"] <> [Eof Stdin]))]
    Journal.closeJournal (Serve.journaledFile j)
    reports <- readReports
    assertEqual "" ["its directive does not read back as itself, so it cannot be recorded"] [why | Serve.JournalFailed _ why <- reports]
    assertEqual "" [(1, 1)] [(statusLive s, statusUnrecorded s) | Serve.JournalReport s <- reports]
    assertEqual "" [] =<< entriesOf path

nothingWithoutAJournal :: Assertion
nothingWithoutAJournal = do
    outcomes <- forM [False, True] $ \with -> do
        trace <- newIORef []
        (r, readReports) <- capture
        let extra = [Settle (Origin "x") | with]
            taken = [(Fetched (Serve.Provenance "r" "web" "d" "s"), Serve.DocumentTaken) | with]
            fetched ws = (Fetched (Serve.Provenance "r" "web" "d" "s"), Serve.Declare Serve.Add ws)
        w <- looped Nothing r Nothing (program trace (const (pure ()))) [Producer $ \inbox -> atomically (mapM_ (writeTChan inbox) (extra <> typed ["up a"] <> [Batch ([fetched ["b"]] <> taken)] <> extra <> typed ["status"] <> [Eof Stdin]))]
        reports <- readReports
        ran <- readIORef trace
        pure (shapeOf w, concatMap Serve.renderReport reports, ran)
    case outcomes of
        [a, b] -> assertEqual "" a b
        _ -> assertFailure "two runs"

-------------------------------------------------------------------------------
-- beside a followed registry

data Rig = Rig {rigDir :: FilePath, rigTrace :: Trace}

registry, cache :: Rig -> FilePath
registry rig = rigDir rig </> "reg"
cache rig = rigDir rig </> "cache"

withRig :: (Rig -> IO a) -> IO a
withRig act = withTempDir $ \dir -> do
    createDirectory (dir </> "reg")
    act . Rig dir =<< newIORef []

publish :: Rig -> Text -> Text -> [[String]] -> IO ()
publish rig lbl did seeds = replaceFile (Follow.documentPath (registry rig) (labelled lbl)) (encode (Follow.Document did (map SeedWords seeds) Nothing))

labelled :: Text -> Follow.Label
labelled = either (error . Text.unpack) id . Follow.mkLabel

{- | A process following these labels, through its first round and then the
lines given. What ran in it, oldest first.
-}
following :: Rig -> [Text] -> [String] -> IO (World Spec Spec, [Serve.Report], [String])
following rig labels ls = do
    writeIORef (rigTrace rig) []
    bracket (opened' (rigDir rig </> "journal")) (Journal.closeJournal . Serve.journaledFile) $ \j -> do
        known <- Serve.journaledLabels j
        (r, readReports) <- capture
        gate <- newEmptyMVar
        pk <- Scheduler.newPoke
        mode <- Follow.newMode
        applied <- Follow.newApplied
        let follow =
                Follow.Follow
                    { Follow.followRegistry = Follow.directoryRegistry (registry rig)
                    , Follow.followLabels = map labelled labels
                    , Follow.followSchedule = Scheduler.defaultConfig
                    , Follow.followCache = Just (cache rig)
                    , Follow.followRefuseOlder = False
                    , Follow.followVerify = Follow.noVerifier
                    , Follow.followElect = Nothing
                    }
            stdin' = Producer $ \inbox -> atomically (mapM_ (writeTChan inbox) (typed ls <> [Eof Stdin]))
        w <-
            looped (Just j) r (Just (Follow.followed pk mode applied)) (program (rigTrace rig) (const (pure ()))) $
                [Follow.followerJournaled (Just known) silent pk mode applied follow (putMVar gate ()), Follow.gated gate stdin']
        (,,) w <$> readReports <*> (reverse <$> readIORef (rigTrace rig))

liveWords :: World Spec Spec -> [[String]]
liveWords w = sort (map (specNames . epochDirective) (worldEpochs w))

retiredWhileDown :: Assertion
retiredWhileDown = withRig $ \rig -> do
    publish rig "web" "d1" [["a"], ["b"]]
    (w1, _, _) <- following rig ["web"] []
    assertEqual "" [["a"], ["b"]] (liveWords w1)
    publish rig "web" "d2" [["a"], ["c"]]
    (w2, reports, ran) <- following rig ["web"] []
    assertEqual "" [["a"], ["c"]] (liveWords w2)
    assertBool ("b went, and was not brought up first: " <> show ran) ("down b" `elem` ran && "up b" `notElem` ran && "down a" `notElem` ran)
    assertEqual "one pass" 1 (length [() | Serve.ConvergeStop _ _ <- reports])
    assertEqual "" [("web", 1, 0)] [(l, n, k) | Serve.JournalReconciled l n k <- reports]
    -- a document with nothing in it is one too
    publish rig "web" "d3" []
    (w3, _, _) <- following rig ["web"] []
    assertEqual "" [] (liveWords w3)

journalBeforeCache :: Assertion
journalBeforeCache = withRig $ \rig -> do
    publish rig "web" "d1" [["a"], ["b"]]
    _ <- following rig ["web"] []
    renameDirectory (cache rig) (rigDir rig </> "older")
    publish rig "web" "d2" [["b"], ["c"]]
    _ <- following rig ["web"] []
    -- the process died after it handled d2 and before the cache had it
    removeDirectoryRecursive (cache rig)
    renameDirectory (rigDir rig </> "older") (cache rig)
    renameDirectory (registry rig) (rigDir rig </> "gone")
    (w, reports, ran) <- following rig ["web"] ["status"]
    assertEqual "" [["b"], ["c"]] (liveWords w)
    assertBool ("nothing back, nothing down: " <> show ran) ("up a" `notElem` ran && null (filter ("down" `isInfixOf`) ran) && "up c" `elem` ran)
    assertEqual "" [Serve.Replay] [m | Serve.StatusReport m _ _ <- reports]
    -- and a label the journal does not know is replayed from the cache as ever
    removeFile (rigDir rig </> "journal")
    (w', _, _) <- following rig ["web"] []
    assertEqual "" [["a"], ["b"]] (liveWords w')

brokenDocumentRetiresNothing :: Assertion
brokenDocumentRetiresNothing = withRig $ \rig -> do
    publish rig "web" "d1" [["a"], ["b"]]
    _ <- following rig ["web"] []
    publish rig "web" "d2" [["a"], []]
    (w, reports, ran) <- following rig ["web"] []
    assertEqual "" [["a"], ["b"]] (liveWords w)
    assertBool (show ran) (null (filter ("down" `isInfixOf`) ran))
    assertEqual "" [("web", 0, 1)] [(l, n, k) | Serve.JournalReconciled l n k <- reports]
    -- once it can be read again, it is
    publish rig "web" "d3" [["a"]]
    (w', _, _) <- following rig ["web"] []
    assertEqual "" [["a"]] (liveWords w')

othersStay :: Assertion
othersStay = withRig $ \rig -> do
    publish rig "web" "w1" [["a"], ["b"], ["typed"], ["shared"]]
    publish rig "db" "d1" [["d"], ["shared"]]
    _ <- following rig ["web", "db"] ["up typed"]
    publish rig "web" "w2" [["a"]]
    -- db is not followed any more
    (w, _, ran) <- following rig ["web"] []
    assertEqual "" [["a"], ["d"], ["shared"], ["typed"]] (liveWords w)
    assertEqual "" ["down b"] (filter ("down" `isInfixOf`) ran)

sameDirectiveOtherWords :: Assertion
sameDirectiveOtherWords = withRig $ \rig -> do
    publish rig "web" "d1" [["a", "b"]]
    _ <- following rig ["web"] []
    publish rig "web" "d2" [["b", "a"]]
    (w, _, ran) <- following rig ["web"] []
    assertEqual "" [["a", "b"]] (liveWords w)
    assertBool (show ran) (null (filter ("down" `isInfixOf`) ran))

-------------------------------------------------------------------------------
-- a real process

data Fixture = Fixture {fixtureBin :: FilePath, fixtureDir :: FilePath}

withFixture :: (Fixture -> IO ()) -> Assertion
withFixture act = do
    found <- findExecutable "salmon-ops-serve-fixture"
    case found of
        Nothing -> hPutStrLn stderr "SKIPPED: salmon-ops-serve-fixture is not on PATH (cabal test puts it there)"
        Just bin -> withSocketDir (act . Fixture bin)

data Running = Running {rHandle :: ProcessHandle, rIn :: Handle, rLog :: FilePath}

start :: Fixture -> [String] -> IO Running
start fx args = do
    n <- length <$> listDirectory (fixtureDir fx)
    let logFile = fixtureDir fx </> ("log-" <> show n)
    out <- openFile logFile WriteMode
    (stdin', _, _, h) <- createProcess (proc (fixtureBin fx) (["run", "serve", "--journal", fixtureDir fx </> "journal"] <> args)){std_in = CreatePipe, std_out = UseHandle out, std_err = UseHandle out, close_fds = True}
    pure (Running h (maybe (error "no stdin") id stdin') logFile)

withServe :: Fixture -> [String] -> (Running -> IO a) -> IO a
withServe fx args = bracket (start fx args) $ \r -> do
    void (try (hClose (rIn r)) :: IO (Either IOException ()))
    terminateProcess (rHandle r)
    void (waitForProcess (rHandle r))

say :: Running -> String -> IO ()
say r l = hPutStrLn (rIn r) l >> hFlush (rIn r)

saidIn :: Running -> IO String
saidIn r = Char8.unpack <$> ByteString.readFile (rLog r)

eventually :: Running -> String -> IO Bool -> IO ()
eventually r what probe = do
    ok <- timeout 60000000 go
    when (isNothing ok) $ saidIn r >>= \s -> assertFailure ("never: " <> what <> "\n" <> s)
  where
    go = probe >>= \done -> unless done (threadDelay 100000 >> go)

says :: Running -> String -> IO ()
says r what = eventually r what ((what `isInfixOf`) <$> saidIn r)

exits :: Running -> IO (ExitCode, String)
exits r = do
    code <- timeout 60000000 (waitForProcess (rHandle r))
    out <- saidIn r
    maybe (assertFailure ("it goes on\n" <> out)) (\c -> pure (c, out)) code

kill9 :: Running -> IO ()
kill9 r = do
    getPid (rHandle r) >>= mapM_ (signalProcess sigKILL)
    void (waitForProcess (rHandle r))

bundle :: Fixture -> String -> [String] -> String
bundle fx name files = unwords (["--dir", fixtureDir fx </> "play", "--name", name] <> concat [["--file", f] | f <- files])

file :: Fixture -> String -> String -> FilePath
file fx name f = fixtureDir fx </> "play" </> name </> f

stoppedAndKilled :: Fixture -> IO ()
stoppedAndKilled fx = do
    withServe fx [] $ \r -> do
        says r "there was none; a new one, nothing declared"
        say r ("up " <> bundle fx "web" ["index"])
        say r ("up " <> bundle fx "api" ["spec"])
        eventually r "both are up" ((&&) <$> doesFileExist (file fx "web" "index") <*> doesFileExist (file fx "api" "spec"))
        say r "quit"
        (code, _) <- exits r
        assertEqual "" ExitSuccess code
    -- lost while nobody looked
    removeFile (file fx "web" "index")
    withServe fx [] $ \r -> do
        says r "2 declaration(s) from before"
        eventually r "converged again" (doesFileExist (file fx "web" "index"))
        say r ("down " <> bundle fx "api" ["spec"])
        eventually r "api is down" (not <$> doesFileExist (file fx "api" "spec"))
        says r "serve: converged (0 node(s) left )"
        say r ("up " <> bundle fx "db" ["schema"])
        eventually r "db is up" (doesFileExist (file fx "db" "schema"))
        kill9 r
    removeFile (file fx "db" "schema")
    removeFile (file fx "web" "index")
    withServe fx [] $ \r -> do
        says r "2 declaration(s) from before"
        eventually r "both converged again" ((&&) <$> doesFileExist (file fx "web" "index") <*> doesFileExist (file fx "db" "schema"))
        assertBool "api stays down" . not =<< doesFileExist (file fx "api" "spec")
        say r "status"
        says r (": 2 declaration(s)\n")
        say r "history"
        says r (bundle fx "db" ["schema"])

killedBeforeTheDown :: Fixture -> IO ()
killedBeforeTheDown fx = do
    let http = fixtureDir fx </> "http"
    withServe fx ["--no-autoconverge", "--http", http] $ \r -> do
        say r ("up " <> bundle fx "web" ["index"])
        say r ("up " <> bundle fx "api" ["spec"])
        say r "converge"
        eventually r "both are up" ((&&) <$> doesFileExist (file fx "web" "index") <*> doesFileExist (file fx "api" "spec"))
        say r ("down " <> bundle fx "web" ["index"])
        say r "status"
        says r "1 declaration(s), 1 being taken down"
        manager <- HTTP.newManager HTTP.defaultManagerSettings{HTTP.managerRawConnection = pure $ \_ _ _ -> do
            sock <- Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol
            Socket.withFdSocket sock Socket.setCloseOnExecIfNeeded
            Socket.connect sock (Socket.SockAddrUnix http)
            HTTP.makeConnection (SocketBytes.recv sock 4096) (SocketBytes.sendAll sock) (Socket.close sock)}
        body <- HTTP.responseBody <$> HTTP.httpLbs "http://localhost/status" manager
        let journalIn v = case v of
                Object o | Just (Object j) <- KeyMap.lookup "journal" o -> [KeyMap.lookup k j | k <- ["live", "retiring", "unrecorded", "waiting"]]
                _ -> []
        assertEqual "GET /status says it too" (Just [Just (Number 1), Just (Number 1), Just (Number 0), Just (Bool False)]) (journalIn <$> decode body)
        kill9 r
    assertBool "nothing took it down yet" =<< doesFileExist (file fx "web" "index")
    withServe fx [] $ \r -> do
        says r "1 declaration(s) from before, 1 still to be taken down"
        eventually r "the teardown is finished" (not <$> doesFileExist (file fx "web" "index"))
        assertBool "api stays" =<< doesFileExist (file fx "api" "spec")
        says r "serve: converged (0 node(s) left )"
        kill9 r
    withServe fx [] $ \r -> says r "journal: 1 declaration(s) from before\n"

{- | The service's shell is not this process's to stop after a SIGKILL, and
has every descriptor that is not close-on-exec, the lock's too.
-}
lockNotInherited :: Fixture -> IO ()
lockNotInherited fx = do
    let logged = fixtureDir fx </> "play" </> "web.log"
        pids = do
            there <- doesFileExist logged
            if there then map (read . Char8.unpack . Char8.takeWhile (/= ']') . Char8.drop 5) . Char8.lines <$> ByteString.readFile logged else pure []
        killAll = pids >>= mapM_ (\p -> try (signalProcess sigKILL (fromIntegral (p :: Int))) :: IO (Either IOException ())) . Set.toList . Set.fromList
    createDirectoryIfMissing True (fixtureDir fx </> "play")
    bracket (pure ()) (const killAll) $ \_ -> do
        withServe fx [] $ \r -> do
            say r ("up " <> bundle fx "web" [] <> " --daemon")
            eventually r "the service runs" (not . null <$> pids)
            kill9 r
        threadDelay 1500000
        -- its log goes through a pipe that ended with the loop, so ask for
        -- the shell itself
        alive <- pids >>= mapM (\p -> doesDirectoryExist ("/proc/" <> show p)) . Set.toList . Set.fromList
        assertBool "the service outlives it" (or alive)
        withServe fx [] $ \r -> says r "1 declaration(s) from before"

refusedStarts :: Fixture -> IO ()
refusedStarts fx = do
    withServe fx [] $ \r -> do
        say r ("up " <> bundle fx "web" ["index"])
        eventually r "up" (doesFileExist (file fx "web" "index"))
        withServe fx [] $ \r2 -> do
            (code, out) <- exits r2
            assertEqual out (ExitFailure 1) code
            assertBool out ("another process has it open" `isInfixOf` out)
        say r "status"
        says r ": 1 declaration(s)\n"
        assertBool "the first goes on" . isNothing =<< getProcessExitCode (rHandle r)
        kill9 r
    withServe fx ["--follow", fixtureDir fx, "--label", "web", "--follow-switch", fixtureDir fx </> "bin"] $ \r -> do
        (code, out) <- exits r
        assertEqual out (ExitFailure 1) code
        assertBool out ("--journal does not go with --follow-switch" `isInfixOf` out)
    let path = fixtureDir fx </> "journal"
    good <- ByteString.readFile path
    ByteString.writeFile path (Char8.map (\c -> if c == 'w' then 'v' else c) good)
    withServe fx [] $ \r -> do
        (code, out) <- exits r
        assertEqual out (ExitFailure 1) code
        assertBool out ("Not starting" `isInfixOf` out && "damaged" `isInfixOf` out)
    assertBool "nothing was taken down" =<< doesFileExist (file fx "web" "index")

documentChangedWhileDown :: Fixture -> IO ()
documentChangedWhileDown fx = do
    let reg = fixtureDir fx </> "reg"
        doc did seeds = LByteString.writeFile (reg </> "web.json") (encode (Follow.Document did (map (SeedWords . words) seeds) Nothing))
        flags = ["--follow", reg, "--label", "web"]
    createDirectory reg
    doc "d1" [bundle fx "web" ["index"], bundle fx "old" ["page"]]
    withServe fx flags $ \r -> do
        eventually r "both are up" ((&&) <$> doesFileExist (file fx "web" "index") <*> doesFileExist (file fx "old" "page"))
        kill9 r
    doc "d2" [bundle fx "web" ["index"]]
    withServe fx flags $ \r -> do
        eventually r "old is taken down" (not <$> doesFileExist (file fx "old" "page"))
        says r "1 declaration(s) of earlier documents for web retired"
        says r "serve: converged (0 node(s) left )"
        assertBool "web stays" =<< doesFileExist (file fx "web" "index")
        kill9 r
    renameDirectory reg (reg <> "-away")
    withServe fx flags $ \r -> do
        says r "1 declaration(s) from before"
        says r "serve: converged (0 node(s) left )"
        assertBool "the registry away takes nothing" =<< doesFileExist (file fx "web" "index")

documentMended :: Fixture -> IO ()
documentMended fx = do
    let reg = fixtureDir fx </> "reg"
        doc did seeds = replaceFile (reg </> "web.json") (encode (Follow.Document did (map (SeedWords . words) seeds) Nothing))
        flags = ["--follow", reg, "--label", "web", "--follow-debounce", "0"]
        (web, api, old) = (bundle fx "web" ["index"], bundle fx "api" ["spec"], bundle fx "old" ["page"])
    createDirectory reg
    doc "d1" [web, api, old]
    withServe fx flags $ \r -> do
        eventually r "all are up" (and <$> mapM doesFileExist [file fx "web" "index", file fx "api" "spec", file fx "old" "page"])
        kill9 r
    doc "d2" [web, api, "--no-such-option"]
    withServe fx flags $ \r -> do
        says r "1 declaration(s) of earlier documents for web stay"
        says r "serve: converged (0 node(s) left )"
        assertBool "nothing is taken down on the strength of half a document" =<< doesFileExist (file fx "old" "page")
        -- api goes by the diff of the two documents, old by the journal
        doc "d3" [web]
        say r "fetch"
        eventually r "old is taken down" (not <$> doesFileExist (file fx "old" "page"))
        eventually r "and api" (not <$> doesFileExist (file fx "api" "spec"))
        assertBool "web stays" =<< doesFileExist (file fx "web" "index")
        say r "status"
        says r ": 1 declaration(s)\n"
        kill9 r
