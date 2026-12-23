{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 and 1 for asking a person: "Salmon.Builtin.Question" (what a
question's state is decided from, what an answer must look like, storing it),
the waiting outcome in the one-shot drivers and under @serve@, the rendering
and parsing of "Salmon.Actions.Ask", and the Google consent screen built on
them.

A known secret is looked for, in clear and as the usual digests and encodings
of it, in everything these produce. The terminal prompts need a terminal and
are not covered here: @resources/module-notes.md@ says what was run by hand.
-}
module Test.QuestionSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently, withAsync)
import Control.Concurrent.STM
import Control.Exception (throwIO)
import Control.Monad (forM_, unless)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft, isRight, lefts, rights)
import Data.Foldable (toList)
import Data.Functor.Contravariant (contramap)
import Data.Functor.Identity (runIdentity)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Options.Applicative as Opt
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, listDirectory, removeFile)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import System.Timeout (timeout)
import Test.QuickCheck hiding (Failure, Success)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.Ask (AnswerArgs (..), AskWith (..), FormContext (..))
import qualified Salmon.Actions.Ask as Ask
import qualified Salmon.Actions.Concurrent as Concurrent
import qualified Salmon.Actions.Serve as Serve
import Salmon.Actions.UpDown (CheckResult (..), Report (..), Verdict (..))
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CommandLine
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.Nodes.Gcp.ConsentScreen
import qualified Salmon.Builtin.Nodes.Podman as Podman
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import Salmon.Builtin.Question
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (Ref, mkRef)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (Reporter, ReporterM (..), silent)
import Salmon.Reporter.Tagged (Tagged (..))
import qualified SreBox.SsoFront as Sso
import Test.Harness (capture, runDown, withTempDir)

tests :: TestTree
tests =
    testGroup
        "Questions for a person"
        [ testGroup
            "deciding"
            [ testProperty "a question with fields is settled only by a current answer whose secrets are fine and whose probe does not object" propSettled
            , testProperty "an answer never outranks a probe, and never claims one it does not have" propBasis
            , testCase "the table of the design" decideTable
            ]
        , testGroup
            "shapes"
            [ testProperty "a refused secret is not quoted" propRefusalQuotesNothing
            , testProperty "a public value of the wrong shape is not quoted" propValueQuotesNothing
            , testProperty "a value given for a secret field is refused, unquoted" propSecretAsValue
            , testCase "what a line may be" shapeTable
            , testCase "a question that cannot be asked" problemTable
            ]
        , testGroup
            "rendering"
            [ testProperty "every line shown is one line without a control character" propOneLine
            , testProperty "the markdown-eye form holds one block, whatever the texts" propForm
            , testProperty "a form's answer comes back as what was typed" propParseForm
            , testProperty "an unreadable form answer is refused in fixed words" propBadForm
            , testCase "a secret field has no default, and keeping is offered apart" formSecret
            , testProperty "NAME=VALUE splits at the first =" $ \v -> Ask.splitPair ("k=" <> Text.pack v) === Just ("k", Text.pack v)
            ]
        , testGroup
            "storing"
            [ testCase "up waits; answered, it skips; the secret is in its file and nowhere else" storedOnce
            , testCase "a refusal writes nothing and shows nothing" refusals
            , testCase "two people at once: one answer" twoAtOnce
            , testCase "a changed subject asks again, and the secret is kept only when said" staleKeeps
            , testCase "down removes the secret salmon installed, and no other" downRemoves
            , testCase "a lost or loosened secret reopens the question" lostSecret
            , testCase "an environment file from an answer" envFile
            , testCase "run answer: --secret-from, --keep, --value on a secret, an unknown name" answerArgs
            , testCase "a probe alone settles a question without fields" probeOnly
            ]
        , testGroup
            "drivers"
            [ testProperty "both one-shot drivers give the verdict and the waiting of a model" propDrivers
            , testCase "a question's dependants are blocked and its siblings run" waitingBlocks
            , testCase "serve: waiting is no failure, shown with its question, and an answer lets the rest up" underServe
            , testCase "run up --ask, --ask=markdown-eye, neither" askFlag
            ]
        , testGroup
            "Google consent screen"
            [ testCase "the values to copy, taken from the front" consentValues
            , testCase "what Google would refuse is refused first" consentRefused
            , testCase "a client id and its secret are not taken for one another" consentSwap
            , testCase "the front takes its client id from the answer's file" frontFromAnswer
            ]
        ]

-------------------------------------------------------------------------------
-- a secret, and looking for it

theSecret :: ByteString
theSecret = "pangolin-6f1e-quartz-91"

-- | The secret, and what somebody could test a guess of it against.
traces :: ByteString -> [ByteString]
traces s =
    [s, C8.reverse s, Base64.encode s, C8.dropWhileEnd (== '=') (Base64.encode s), Base16.encode s]
        <> concat [[h x, Base16.encode (h x), Base64.encode (h x)] | h <- [SHA256.hash], x <- [s, s <> "\n"]]

leaks :: ByteString -> Bool
leaks t = any (`ByteString.isInfixOf` t) (traces theSecret)

noLeak :: String -> ByteString -> Assertion
noLeak what t = assertBool (what <> " holds the secret or a trace of it") (not (leaks t))

noLeakIn :: (Show a) => String -> a -> Assertion
noLeakIn what = noLeak what . C8.pack . show

-- | Every file in the answer directory.
noLeakOnDisk :: Question -> Assertion
noLeakOnDisk q = do
    names <- listDirectory q.questionDir
    forM_ names $ \n -> ByteString.readFile (q.questionDir </> n) >>= noLeak n

-------------------------------------------------------------------------------

question :: FilePath -> Question
question root =
    Question
        { questionName = "key"
        , questionTitle = "An access key"
        , questionSteps = [Step "make a key" (Just "https://example.com/keys") [("Name", "web")]]
        , questionAbout = [("project", "demo")]
        , questionFields =
            [ Field "id" "Key id" "it starts anywhere and ends in .key" (TextField token{shapeSuffix = ".key"})
            , Field "secret" "Key secret" "one word" (SecretField (secretAt (root </> "secrets" </> "key")) token{shapeMin = 8, shapeNotSuffix = [".key"]})
            ]
        , questionProbe = Nothing
        , questionUndo = [step "delete the key"]
        , questionDir = root </> "answers"
        }

given :: ByteString -> Given
given s = Given (Map.singleton "id" "a.key") (Map.singleton "secret" (NewSecret (mkSecret s)))

keep :: Given
keep = Given (Map.singleton "id" "a.key") (Map.singleton "secret" KeepStored)

asker :: Asker
asker = Asker "alice" "a test" False

secretFile :: FilePath -> FilePath
secretFile root = root </> "secrets" </> "key"

prepare :: FilePath -> IO Question
prepare root = do
    createDirectory (root </> "answers")
    createDirectory (root </> "secrets")
    pure (question root)

-------------------------------------------------------------------------------
-- deciding

instance Arbitrary Evidence where
    arbitrary =
        Evidence
            <$> arbitrary
            <*> oneof [pure Nothing, Just <$> elements [Success, Completed, Skipped, Failure "no", Unknown, Immaterial]]
            <*> elements [NoAnswer, StaleAnswer, CurrentAnswer]
            <*> elements [[], ["missing: /x"]]

settled :: State -> Bool
settled (Settled _) = True
settled _ = False

propSettled :: Evidence -> Property
propSettled e =
    let objects = case e.evidenceProbe of
            Just (Failure _) -> True
            Just Unknown -> True
            Just Immaterial -> True
            _ -> False
     in e.evidenceHasFields ==>
            settled (decide e) === (e.evidenceAnswer == CurrentAnswer && null e.evidenceSecrets && not objects)

propBasis :: Evidence -> Property
propBasis e = case (decide e, e.evidenceProbe) of
    (Settled ByProbe, Nothing) -> counterexample "claims a probe" False
    (Settled ByAnswer, Just _) -> counterexample "hides a probe" False
    (Settled _, Just (Failure _)) -> counterexample "outranks the probe" False
    _ -> property True

decideTable :: Assertion
decideTable =
    forM_
        [ ("nobody answered", Evidence True Nothing NoAnswer [], Unanswered)
        , ("about something else", Evidence True Nothing StaleAnswer [], Stale)
        , ("answered, no probe", Evidence True Nothing CurrentAnswer [], Settled ByAnswer)
        , ("answered and seen", Evidence True (Just Success) CurrentAnswer [], Settled ByProbe)
        , ("answered, the probe disagrees", Evidence True (Just (Failure "no")) CurrentAnswer [], Contradicted "no")
        , ("answered, the probe cannot tell", Evidence True (Just Unknown) CurrentAnswer [], CouldNotTell)
        , ("no field, seen", Evidence False (Just Success) NoAnswer [], Settled ByProbe)
        , ("fields are asked for even when the effect is seen", Evidence True (Just Success) NoAnswer [], Unanswered)
        ]
        (\(name, e, want) -> assertEqual name want (decide e))

-------------------------------------------------------------------------------
-- shapes

newtype Word' = Word' Text deriving (Show)

-- | Long enough that finding it in a message is no accident.
instance Arbitrary Word' where
    arbitrary = Word' . Text.pack <$> (vectorOf 12 (elements (['a' .. 'z'] <> ['0' .. '9'])))

-- | Some way of being refused.
spoiled :: Text -> Gen Text
spoiled w = elements [w <> ".key", w <> " x", w <> "\nmore", w <> "\ESC", Text.replicate 400 w]

propRefusalQuotesNothing :: Word' -> Property
propRefusalQuotesNothing (Word' w) = forAll (spoiled w) $ \bad ->
    let why = checkSecret (last (question "/r").questionFields) (mkSecret (Text.encodeUtf8 bad))
     in counterexample (show why) (not (null why) && not (any (w `Text.isInfixOf`) why))

propValueQuotesNothing :: Word' -> Property
propValueQuotesNothing (Word' w) =
    let q = question "/r"
        why = checkGiven q (Given (Map.fromList [("id", w), (w <> " " <> w, "x")]) Map.empty)
     in counterexample (show why) (length why == 3 && not (any (w `Text.isInfixOf`) why))

propSecretAsValue :: Word' -> Property
propSecretAsValue (Word' w) =
    let why = checkValue (last (question "/r").questionFields) w
     in counterexample (show why) (length why == 1 && not (any (w `Text.isInfixOf`) why))

shapeTable :: Assertion
shapeTable = do
    let line = Field "l" "L" "" (TextField anyLine)
        ok = null . checkValue line
    assertBool "spaces are fine in a line" (ok "a b")
    assertBool "not only spaces" (not (ok "  "))
    assertBool "not empty" (not (ok ""))
    assertBool "4096 bytes" (ok (Text.replicate 4096 "x"))
    assertBool "not 4097" (not (ok (Text.replicate 4097 "x")))
    assertBool "bytes, not characters" (not (ok (Text.replicate 4000 "\233")))
    assertBool "a secret must be text" (not (null (checkSecret (last (question "/r").questionFields) (mkSecret "\255\254aaaaaaaaaa"))))
    assertBool "a choice" (null (checkValue (Field "c" "C" "" (Choice ["a"])) "a"))
    assertBool "not another" (not (null (checkValue (Field "c" "C" "" (Choice ["a"])) "b")))
    assertBool "a tick" (not (null (checkValue (Field "c" "C" "" Confirm) "no")))
    assertEqual "Show hides it" "<secret>" (show (mkSecret theSecret))

problemTable :: Assertion
problemTable = do
    let q = question "/r"
        bad = not . null . questionProblems
        open' = SecretPlace "/r/k" Nothing "0644"
    assertEqual "" [] (questionProblems q)
    assertBool "a name with a slash" (bad q{questionName = "../x"})
    assertBool "a relative directory" (bad q{questionDir = "answers"})
    assertBool "nothing to tell it is done" (bad q{questionFields = []})
    assertBool "two fields of one name" (bad q{questionFields = q.questionFields <> q.questionFields})
    assertBool "a secret others can read" (bad q{questionFields = [Field "s" "S" "" (SecretField open' token)]})
    assertBool "a link that is no https" (bad q{questionSteps = [Step "x" (Just "javascript:alert(1)") []]})

-------------------------------------------------------------------------------
-- rendering

anyText :: Gen Text
anyText = Text.pack <$> listOf (frequency [(5, arbitrary), (2, elements "`\n\r\ESC\"<>*[]")])

anyQuestion :: Gen Question
anyQuestion = do
    title <- anyText
    t <- anyText
    v <- anyText
    label <- anyText
    hint <- anyText
    os <- listOf1 anyText
    pure
        (question "/r")
            { questionTitle = title
            , questionSteps = [Step t (Just "https://example.com/") [(v, t)]]
            , questionAbout = [(t, v)]
            , questionFields =
                [ Field "c" label hint Confirm
                , Field "t" label hint (TextField anyLine)
                , Field "o" label hint (Choice os)
                , Field "s" label hint (SecretField (secretAt "/r/s") anyLine)
                ]
            }

propOneLine :: Property
propOneLine = forAllBlind anyQuestion $ \q ->
    let ls = Ask.renderOpen q Unanswered
     in counterexample (show ls) (all (Text.all (>= ' ')) ls)

propForm :: Property
propForm = forAllBlind anyQuestion $ \q ->
    let md = Ask.formMarkdown Ask.emptyForm q
        ls = Text.lines md
        fences = [l | l <- ls, "```" `Text.isPrefixOf` Text.stripStart l]
        body = take 1 (drop 1 (dropWhile (/= "```form") ls))
        types = case Aeson.decodeStrict' . Text.encodeUtf8 <$> body of
            [Just (Object o)] | Just (Array fs) <- KeyMap.lookup "fields" o -> [t | Object f <- toList fs, Just t <- [KeyMap.lookup "type" f]]
            _ -> []
     in counterexample (Text.unpack md) (fences === ["```form", "```"] .&&. types === ["question", "entry", "list", "password"])

propParseForm :: Word' -> Property
propParseForm (Word' w) =
    let q = question "/r"
        out = LByteString.toStrict (encode (object ["id" .= (" a.key " :: Text), "secret" .= w, "other" .= w]))
     in case Ask.parseForm q out of
            Right g | Just (NewSecret s) <- Map.lookup "secret" g.givenSecrets ->
                (g.givenValues, checkSecret (last q.questionFields) s, w `Text.isInfixOf` Text.pack (show g)) === (Map.singleton "id" "a.key", [], False)
            other -> counterexample (show other) False

propBadForm :: Word' -> Property
propBadForm (Word' w) = forAll (elements ["{\"secret\":\"" <> w, w, "{\"secret\":{\"a\":\"" <> w <> "\"}}", "[]", ""]) $ \bad ->
    case Ask.parseForm (question "/r") (Text.encodeUtf8 bad) of
        Left why -> why === ["the form's answer could not be read"]
        Right g -> counterexample (show g) False

formSecret :: Assertion
formSecret = do
    let q = question "/r"
        ctx = FormContext (Map.fromList [("id", "a.key"), ("secret", "never")]) (Set.singleton "secret") ["wrong"]
        md = Ask.formMarkdown ctx q
    assertBool "the public value is offered again" ("\"default\":\"a.key\"" `Text.isInfixOf` md)
    assertBool "the secret never is" (not ("never" `Text.isInfixOf` md))
    assertBool "keeping is a tick of its own" ("\"name\":\"keep:secret\"" `Text.isInfixOf` md)
    assertBool "and only when there is something to keep" (not ("keep:" `Text.isInfixOf` Ask.formMarkdown Ask.emptyForm q))
    case Ask.parseForm q "{\"id\":\"a.key\",\"keep:secret\":\"yes\",\"secret\":\"\"}" of
        Right g | Just KeepStored <- Map.lookup "secret" g.givenSecrets -> pure ()
        other -> assertFailure (show other)

-------------------------------------------------------------------------------
-- storing

storedOnce :: Assertion
storedOnce = withTempDir $ \root -> do
    let q = question root
        o = questionOp q
    (ok, reports) <- ran o
    assertBool "not up yet" (not ok)
    assertEqual "waiting, once" [("key", "waiting for an answer: An access key")] [(a.awaitingQuestion, a.awaitingReason) | Waiting _ a <- reports]
    assertEqual "nothing failed" 0 (length [() | Failed{} <- reports])
    stored <- storeAnswer asker q (given theSecret)
    assertBool "stored" (isRight stored)
    noLeakIn "the answer" stored
    ByteString.readFile (secretFile root) >>= assertEqual "exactly, no newline added" theSecret
    (ok', reports') <- ran o
    assertBool "up" ok'
    assertEqual "skipped" 1 (length [() | Skip a <- reports', a.extension.ref == ownRef o])
    view <- questionView q
    assertEqual "says what it rests on" (Just (Settled ByAnswer)) view.viewState
    noLeak "the view" (LByteString.toStrict (encode view))
    noLeak "help and notes" (Text.encodeUtf8 (Text.unlines (concat [a.extension.help : a.extension.notes | Skip a <- reports'])))
    noLeakOnDisk q
    again <- storeAnswer asker q (given "another-secret-1")
    either (\why -> assertBool "says who" (any ("already answered by alice" `Text.isPrefixOf`) why)) (const (assertFailure "overwrote an answer")) again
    ByteString.readFile (secretFile root) >>= assertEqual "untouched" theSecret
    replaced <- storeAnswer asker{askerReplace = True} q (given "another-secret-1")
    assertBool "replaced when said" (isRight replaced)

-- | One pass: its verdict as 'UpDown.upTree' gives it, and its reports.
ran :: Op -> IO (Bool, [Report Extension])
ran o = do
    (reporter, readBack) <- capture
    ok <- UpDown.upTree reporter (pure . runIdentity) o
    (,) ok <$> readBack

ownRef :: Op -> Ref
ownRef o = case o.node of
    Actions act -> act.extension.ref
    Actionless -> error "no actions"

refusals :: Assertion
refusals = withTempDir $ \root -> do
    q <- prepare root
    let attempt what g = do
            r <- storeAnswer asker q g
            assertBool what (isLeft r)
            noLeakIn what r
            there <- (||) <$> doesFileExist (answerPath q) <*> doesFileExist (secretFile root)
            assertBool (what <> ": something was written") (not there)
    attempt "a bad shape" (given (theSecret <> " x"))
    attempt "two lines" (given (theSecret <> "\nx"))
    attempt "the other field wrong" (given theSecret){givenValues = Map.singleton "id" "nope"}
    attempt "as a public value" (Given (Map.fromList [("id", "a.key"), ("secret", Text.decodeUtf8 theSecret)]) Map.empty)
    attempt "under a wrong name" (Given (Map.fromList [("id", "a.key"), (Text.decodeUtf8 theSecret, "x")]) Map.empty)
    attempt "nothing to keep" keep
    setFileMode (root </> "secrets") 0o777
    attempt "a directory others can write to" (given theSecret)
    setFileMode (root </> "secrets") 0o700
    -- a store that fails half-way
    createDirectory (secretFile root)
    r <- storeAnswer asker q (given theSecret)
    assertBool "the secret's path is a directory" (isLeft r)
    noLeakIn "a failed store" r
    noLeakOnDisk q
    state <- questionState q
    assertBool "still open" (not (settled state))

twoAtOnce :: Assertion
twoAtOnce = withTempDir $ \root -> do
    q <- prepare root
    rs <- mapConcurrently (\n -> storeAnswer asker{askerBy = "p" <> Text.pack (show n)} q (given ("secret-number-" <> C8.pack (show n)))) [1 .. 8 :: Int]
    assertEqual "one is stored" 1 (length (rights rs))
    assertBool "the others hear who" (all (any ("already answered by p" `Text.isPrefixOf`)) (lefts rs))
    let winner = head (rights rs)
    kept <- ByteString.readFile (secretFile root)
    assertEqual "with the winner's secret" ("secret-number-" <> Text.encodeUtf8 (Text.drop 1 winner.answerBy)) kept

staleKeeps :: Assertion
staleKeeps = withTempDir $ \root -> do
    q <- prepare root
    _ <- expect =<< storeAnswer asker q (given theSecret)
    questionState q{questionTitle = "Reworded", questionSteps = []} >>= assertEqual "a reworded question stands" (Settled ByAnswer)
    let q' = q{questionAbout = [("project", "other")]}
    questionState q' >>= assertEqual "another subject does not" Stale
    ByteString.readFile (secretFile root) >>= assertEqual "the file stays" theSecret
    none <- storeAnswer asker q' (given theSecret){givenSecrets = Map.empty}
    assertEqual "saying nothing keeps nothing" (Left ["Key secret: missing"]) none
    a <- expect =<< storeAnswer asker q' keep
    assertBool "still the file salmon installed" (all (\s -> s.storedFile /= Nothing) a.answerSecrets)
    questionState q' >>= assertEqual "" (Settled ByAnswer)
    logged <- ByteString.readFile (answerLogPath q')
    assertBool "the log says kept" ("\"secret\":\"kept\"" `ByteString.isInfixOf` logged)
    noLeakOnDisk q'

downRemoves :: Assertion
downRemoves = do
    withTempDir $ \root -> do
        q <- prepare root
        _ <- expect =<< storeAnswer asker q (given theSecret)
        down q >>= assertEqual "the installed secret and the answer go" (False, False) . both root q
        runDown (questionOp q) >>= assertBool "down again" . (== True)
    withTempDir $ \root -> do
        q <- prepare root
        _ <- expect =<< storeAnswer asker q (given theSecret)
        removeFile (secretFile root)
        writeSecret root "someone-else-put-this"
        down q >>= assertEqual "another file at its path stays" (True, False) . both root q
    withTempDir $ \root -> do
        q <- prepare root
        writeSecret root theSecret
        _ <- expect =<< storeAnswer asker q keep
        down q >>= assertEqual "a provisioned secret that was only kept stays" (True, False) . both root q
  where
    down q = do
        ok <- runDown (questionOp q)
        assertBool "down" ok
        (,) <$> doesFileExist (head [p.secretPath | SecretField p _ <- map fieldKind q.questionFields]) <*> doesFileExist (answerPath q)
    both _ _ = id
    writeSecret root bytes = ByteString.writeFile (secretFile root) bytes >> setFileMode (secretFile root) 0o600

lostSecret :: Assertion
lostSecret = withTempDir $ \root -> do
    q <- prepare root
    _ <- expect =<< storeAnswer asker q (given theSecret)
    setFileMode (secretFile root) 0o644
    questionState q >>= \s -> assertBool (show s) (isContradicted s)
    setFileMode (secretFile root) 0o600
    questionState q >>= assertEqual "put right" (Settled ByAnswer)
    removeFile (secretFile root)
    questionState q >>= \s -> assertBool (show s) (isContradicted s)
    -- an answer that no longer stands is replaced without a word
    assertBool "answered again" . isRight =<< storeAnswer asker q (given theSecret)
  where
    isContradicted (Contradicted _) = True
    isContradicted _ = False

envFile :: Assertion
envFile = withTempDir $ \root -> do
    q <- prepare root
    let path = root </> "etc" </> "front.env"
        o = answerEnvFile q "id" "KEY_ID" path
    (ok, reports) <- ran o
    assertBool "waits" (not ok)
    assertEqual "blocked by the question, not failed" (0, 1) (length [() | Failed{} <- reports], length [() | Blocked a <- reports, a.extension.ref == ownRef o])
    _ <- expect =<< storeAnswer asker q (given theSecret)
    (ok', _) <- ran o
    assertBool "up" ok'
    ByteString.readFile path >>= assertEqual "" "KEY_ID=a.key\n"

answerArgs :: Assertion
answerArgs = withTempDir $ \root -> do
    q <- prepare root
    ByteString.writeFile (root </> "in") (theSecret <> "\n")
    let args = AnswerArgs "key" ["id=a.key"] [] [] [] [] False
        from = args{answerSecretFrom = ["secret=" <> Text.pack (root </> "in")]}
        refused what a = do
            r <- Ask.answerWith a [q]
            noLeakIn what (either id (map questionName . pure) r)
            assertBool what (isLeft r)
            doesFileExist (answerPath q) >>= assertBool (what <> ": stored") . not
    refused "an unknown name" from{answerName = "nope"}
    refused "the secret as a value" args{answerValue = ["id=a.key", "secret=" <> Text.decodeUtf8 theSecret]}
    refused "not a pair" from{answerValue = [Text.decodeUtf8 theSecret]}
    refused "a field twice" from{answerKeep = ["secret"]}
    refused "no such file" args{answerSecretFrom = ["secret=" <> Text.pack (root </> "none")]}
    assertBool "stored" . isRight . fmap questionName =<< Ask.answerWith from [q]
    ByteString.readFile (secretFile root) >>= assertEqual "one line end dropped" theSecret
    assertBool "stands" . isLeft . fmap questionName =<< Ask.answerWith args{answerKeep = ["secret"]} [q]
    assertBool "--keep --replace" . isRight . fmap questionName =<< Ask.answerWith args{answerKeep = ["secret"], answerReplace = True} [q]

probeOnly :: Assertion
probeOnly = withTempDir $ \root -> do
    let done = root </> "done"
        q =
            (question root)
                { questionFields = []
                , questionProbe = Just ((\there -> if there then Success else Failure "not done") <$> doesFileExist done)
                }
    (ok, _) <- ran (questionOp q)
    assertBool "waits" (not ok)
    ByteString.writeFile done ""
    (ok', _) <- ran (questionOp q)
    assertBool "found in place, whoever did it" ok'

expect :: Either [Text] a -> IO a
expect = either (assertFailure . Text.unpack . Text.unlines) pure

-------------------------------------------------------------------------------
-- drivers

data Kind = Good | Bad | Asking deriving (Show, Eq)

-- | Node @i@ stands on some of the nodes before it.
newtype Shape' = Shape' [(Kind, [Int])] deriving (Show)

instance Arbitrary Shape' where
    arbitrary = do
        n <- choose (1, 9)
        Shape' <$> mapM (\i -> (,) <$> frequency [(4, pure Good), (1, pure Bad), (2, pure Asking)] <*> sublistOf [0 .. i - 1]) [0 .. n - 1]
    shrink (Shape' ns) = [Shape' (init ns) | length ns > 1]

shapeOp :: Shape' -> Op
shapeOp (Shape' ns) = op "root" (deps nodes) $ \a -> a{ref = refAt (length ns)}
  where
    nodes = [node i | i <- [0 .. length ns - 1]]
    node i =
        let (kind, below) = ns !! i
         in op ("n" <> Text.pack (show i)) (deps (map node below)) $ \a ->
                a
                    { ref = refAt i
                    , up = case kind of
                        Good -> pure ()
                        Bad -> ioError (userError "broken")
                        Asking -> throwIO (AwaitingAnswer "q" "waiting")
                    }

refAt :: Int -> Ref
refAt i = mkRef "question-spec" i

propDrivers :: Shape' -> Property
propDrivers s@(Shape' ns) = ioProperty $ do
    dag <- UpDown.expandDag silent (pure . runIdentity) (shapeOp s)
    one <- UpDown.upDagOutcome UpDown.alwaysRequired silent dag
    other <- Concurrent.upDagConcurrentOutcome UpDown.alwaysRequired silent Map.empty Nothing dag
    let -- for each node: does a failure hold it up, and which questions
        causes = foldl (\acc (i, (k, below)) -> acc <> [own acc i k below]) [] (zip [0 ..] ns)
        own acc i k below =
            let (fs, qs) = unzip (map (acc !!) below)
             in if or fs || not (Set.null (Set.unions qs))
                    then (or fs, Set.unions qs)
                    else (k == Bad, if k == Asking then Set.singleton (refAt i) else Set.empty)
        root = (any fst causes, Set.unions (map snd causes))
        met = Set.fromList [refAt i | (i, ((_, qs), (Asking, _))) <- zip [0 ..] (zip causes ns), qs == Set.singleton (refAt i)]
        waits = Map.fromList [(refAt i, qs) | (i, (False, qs)) <- zip [0 ..] (causes <> [root]), not (Set.null qs), refAt i `Set.notMember` met]
        verdict
            | fst root = PassFailed
            | Set.null (snd root) = PassConverged
            | otherwise = PassWaiting
        facts o = (UpDown.outcomeVerdict o, UpDown.outcomeWaiting o, UpDown.outcomeWaitsFor o)
    pure (facts one === (verdict, met, waits) .&&. facts other === (verdict, met, waits))

waitingBlocks :: Assertion
waitingBlocks = do
    let s = Shape' [(Asking, []), (Good, [0]), (Good, [])]
    (ok, reports) <- ran (shapeOp s)
    assertBool "the old answer is still a plain no" (not ok)
    assertEqual "waiting" [refAt 0] [a.extension.ref | Waiting a _ <- reports]
    assertEqual "its dependant and the root are blocked" (sort [refAt 1, refAt 3]) (sort [a.extension.ref | Blocked a <- reports])
    assertEqual "its sibling ran" [refAt 2] [a.extension.ref | Done a <- reports]

underServe :: Assertion
underServe = withTempDir $ \root -> do
    let q = question root
        made = root </> "made"
        prog = Track $ \() ->
            op "root" (deps [answerEnvFile q "id" "KEY_ID" (root </> "etc" </> "k.env"), FS.filecontents (FS.FileContents made ("x" :: Text))]) $ \a -> a{ref = mkRef "question-spec" ("root" :: Text)}
    serveTrace <- newTVarIO []
    nodeTrace <- newTVarIO []
    input <- newTChanIO
    let rec' :: TVar [a] -> Reporter a
        rec' var = ReporterM (\r -> atomically (modifyTVar' var (r :)))
        producer = Serve.Producer $ \inbox ->
            let go = atomically (readTChan input) >>= \case
                    Just l -> atomically (writeTChan inbox (Serve.Line Serve.Stdin l)) >> go
                    Nothing -> atomically (writeTChan inbox (Serve.Eof Serve.Stdin))
             in go
        say = atomically . writeTChan input . Just
        stops = (\rs -> [r | r@(Serve.ConvergeStop _ _) <- rs]) <$> readTVarIO serveTrace
        await what n = do
            r <- timeout 20000000 (let go = stops >>= \s -> unless (length s >= n) (threadDelay 20000 >> go) in go)
            maybe (assertFailure ("timed out: " <> what)) pure r
        loop =
            Serve.serveObserved (const (pure ())) [] Nothing True (contramap Serve.attributed (rec' serveTrace)) (contramap Serve.attributed (rec' nodeTrace)) (const (Right ())) (Configure pure) prog Nothing [producer]
    withAsync loop $ \_ -> do
        say "up x"
        await "the first pass" 1
        seen <- readTVarIO serveTrace
        assertEqual "not a failure" [(True, 3)] [(a, b) | Serve.ConvergeStop a b <- seen]
        assertEqual "one question, three nodes on its account" [(1, 3)] [(a, b) | Serve.AwaitingAnswers a b <- seen]
        say "status"
        threadDelay 300000
        nodes <- statusNodes <$> readTVarIO serveTrace
        let asked = [n | n <- nodes, Just (Object o) <- [KeyMap.lookup "question" n], KeyMap.lookup "state" o == Just "unanswered"]
        assertEqual "the question's node is waiting" [Just "waiting"] (map (KeyMap.lookup "convergence") asked)
        assertEqual "the two above say what they wait for" [Just "blocked", Just "blocked"] [KeyMap.lookup "convergence" n | n <- nodes, KeyMap.member "waits_for" n]
        doesFileExist made >>= assertBool "the sibling is up"
        _ <- expect =<< storeAnswer asker q (given theSecret)
        say "converge"
        await "the second pass" 2
        after <- readTVarIO serveTrace
        assertEqual "converged" [(True, 0)] (take 1 [(a, b) | Serve.ConvergeStop a b <- after])
        say "status"
        threadDelay 300000
        nodes' <- statusNodes <$> readTVarIO serveTrace
        assertEqual "nothing waits" 0 (length (filter (KeyMap.member "waits_for") nodes'))
        everything <- (,) <$> (map (toJSON . FromServe) <$> readTVarIO serveTrace) <*> (map (toJSON . FromUpDown) <$> readTVarIO nodeTrace)
        noLeak "the reports" (LByteString.toStrict (encode everything))
        say "quit"
  where
    -- the newest first
    statusNodes rs = case [toJSON (FromServe r) | r@Serve.StatusReport{} <- rs] of
        Object o : _ | Just (Array ns) <- KeyMap.lookup "nodes" o -> [n | Object n <- toList ns]
        _ -> []

askFlag :: Assertion
askFlag = do
    let asking args = case Opt.execParserPure Opt.defaultPrefs (Opt.info CommandLine.runCommandParser mempty) args of
            Opt.Success (CommandLine.RunUp _ _ _ _ _ _ a) -> Just a
            _ -> Nothing
    assertEqual "asks nobody by default" (Just Nothing) (asking ["up"])
    assertEqual "" (Just (Just AskTerminal)) (asking ["up", "--ask"])
    assertEqual "" (Just (Just AskTerminal)) (asking ["up", "--ask", "--json"])
    assertEqual "" (Just (Just AskMarkdownEye)) (asking ["up", "--ask=markdown-eye"])
    assertEqual "" Nothing (asking ["up", "--ask=web"])

-------------------------------------------------------------------------------
-- the consent screen

front :: Sso.SsoFront
front =
    Sso.sso
        (Podman.ContainerName "serve-sso")
        "quay.io/oauth2-proxy/oauth2-proxy:v7.15.0"
        Sso.Google
        (Sso.AllowEmails ["alice@example.com"])
        ""
        "/srv/sso/client-secret"
        "/srv/sso/cookie-secret"
        "https://ops.example.com"
        "/run/salmon/serve.sock"
        (Sso.ListenTls "443" "/etc/tls/ops.pem" "/etc/tls/ops.key")

screen :: ConsentScreen
screen = Sso.googleConsent front "demo-project" "ops@example.com" (External ["alice@example.com"]) ["example.com"] "/var/answers" (secretAt "/srv/sso/client-secret")

consentValues :: Assertion
consentValues = do
    assertEqual "" [] (consentProblems screen)
    let q = consentQuestion screen
        copies = concatMap stepCopy q.questionSteps
    assertEqual "" [] (questionProblems q)
    assertEqual "the front's own redirect" (Just (Sso.redirectUrl front)) (lookup "Authorized redirect URI" copies)
    forM_ [("User support email", "ops@example.com"), ("Authorized domain", "example.com"), ("User type", "External"), ("Test user", "alice@example.com"), ("Application type", "Web application")] $ \(k, v) ->
        assertEqual (Text.unpack k) (Just v) (lookup k copies)
    assertEqual "" ["openid", ".../auth/userinfo.email", ".../auth/userinfo.profile"] [v | ("Scope", v) <- copies]
    assertBool "links name the project" (all (Text.isSuffixOf "?project=demo-project") [l | s <- q.questionSteps, Just l <- [s.stepLink]])
    assertBool "a new redirect URI asks again" (q.questionAbout /= (consentQuestion screen{consentRedirectUris = ["https://new.example.com/oauth2/callback"]}).questionAbout)

consentRefused :: Assertion
consentRefused = do
    let bad = not . null . consentProblems
        uri u = screen{consentRedirectUris = [u]}
    forM_
        [ "http://ops.example.com/cb"
        , "https://203.0.113.7/cb"
        , "https://ops/cb"
        , "https://*.example.com/cb"
        , "https://ops.example.com/cb#x"
        , "https://a@ops.example.com/cb"
        , "https://ops.example.com/../cb"
        , "https://ops.example.org/cb"
        , "https://notexample.com/cb"
        , "ops.example.com/cb"
        , ""
        ]
        $ \u -> assertBool (Text.unpack u) (bad (uri u))
    assertEqual "localhost over http" [] (consentProblems (uri "http://localhost:4180/oauth2/callback"))
    assertBool "no redirect" (bad screen{consentRedirectUris = []})
    assertBool "a project name and not its id" (bad screen{consentProject = "Demo Project"})
    assertBool "no address" (bad screen{consentSupportEmail = "ops"})
    withTempDir $ \root -> do
        (ok, reports) <- ran (consentScreen (uri "http://ops.example.com/cb"){consentAnswers = root </> "a", consentSecret = secretAt (root </> "s" </> "k")})
        assertBool "fails" (not ok)
        assertEqual "as a failure, nobody is asked" (1, 0) (length [() | Failed{} <- reports], length [() | Waiting{} <- reports])

consentSwap :: Assertion
consentSwap = do
    let q = consentQuestion screen
        cid = "123-abc.apps.googleusercontent.com"
        try' v s = checkGiven q (Given (Map.singleton clientIdField v) (Map.singleton clientSecretField (NewSecret (mkSecret s))))
    assertEqual "" [] (try' cid "a-client-secret-of-no-note")
    assertBool "the secret as the id" (not (null (try' "a-client-secret-of-no-note" "a-client-secret-of-no-note")))
    assertBool "the id as the secret" (not (null (try' cid (Text.encodeUtf8 cid))))

frontFromAnswer :: Assertion
frontFromAnswer = do
    let f = front{Sso.ssoClientIdEnvFile = Just "/etc/sso/client-id.env"}
        c = Sso.frontContainer f
        unit = Quadlet.renderContainer c
    assertEqual "" [] (Sso.frontProblems f)
    assertEqual "" [] (Quadlet.containerProblems c)
    assertBool "no client id in the argv" (not ("--client-id" `Text.isInfixOf` unit))
    assertBool "the file is given" ("EnvironmentFile=/etc/sso/client-id.env" `Text.isInfixOf` unit)
    assertBool "and watched" ("/etc/sso/client-id.env" `elem` Quadlet.watchedFiles c)
    assertBool "both is refused" (not (null (Sso.frontProblems f{Sso.ssoClientId = "x"})))
    assertBool "neither is refused" (not (null (Sso.frontProblems front)))
