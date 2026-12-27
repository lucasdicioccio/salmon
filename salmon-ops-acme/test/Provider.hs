{- | The provider without an authority: its pure parts, its files, and what it
does around an issuer that is told to fail, to be slow, or to sign.
-}
module Provider (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.Bits ((.&.))
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Clock (UTCTime (..), addUTCTime)
import Data.Time.Calendar (fromGregorian)
import qualified Data.X509 as X509
import qualified Network.TLS as TLS
import System.Directory (getDirectoryContents, removeFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, setFileCreationMask, setFileMode)
import System.Process (readProcess)
import Test.QuickCheck (Gen, Property, choose, conjoin, counterexample, elements, forAll, listOf, listOf1, (===), (==>))
import Test.Tasty (DependencyType (AllFinish), TestTree, dependentTestGroup, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Acme.NotAJoke.Warp.CertificateManager (Event (..), Issuer, ManagerSettings (..), Validity (..))
import Salmon.Actions.Serve.Acme
import Salmon.Actions.Serve.Certificate (CertificateStatus (..), Certificates (..), Challenge (..), Wanted (..))
import qualified Salmon.Actions.Serve.Certificate as Certificate

tests :: TestTree
tests =
    testGroup
        "the provider"
        [ testGroup
            "pure"
            [ testProperty "a renewal is due after two thirds of the life, whatever its length" dueInTime
            , testProperty "a certificate that has not ended stays in the status through orders and failures" keptWhileGood
            , testProperty "what an authority says is one line of a bounded length" oneLine
            , testProperty "two authorities never share a directory, and its name is one segment" foldersApart
            , testProperty "every file is under the state directory, and names do not share one" filesApart
            ]
        , -- the umask is the process's: one at a time
          dependentTestGroup
            "the files"
            AllFinish
            [ testCase "a secret is 0600 whatever the umask, and one that is there is left alone" secretFiles
            , testCase "directories are 0700; loose ones and keys others can read are refused, by path and without content" preparing
            ]
        , dependentTestGroup
            "around an issuer"
            AllFinish
            [ testCase "first certificate, restart without an order, renewal on the same key" (lifeOf (Http01 "127.0.0.1" 0))
            , testCase "the same with tls-alpn-01's hooks in front" (lifeOf TlsAlpn01)
            , testCase "a renewal that fails or hangs leaves the old certificate in use, and holds up no other name" renewalTrouble
            , testCase "a key that went away is made again, 0600" keyLost
            ]
        ]

-------------------------------------------------------------------------------
-- pure

someTime :: Gen UTCTime
someTime = (\d s -> UTCTime (fromGregorian 2026 1 d) (fromIntegral (s :: Int))) <$> choose (1, 31) <*> choose (0, 86399)

dueInTime :: Property
dueInTime = forAll someTime $ \from -> forAll (choose (3, 400 * 86400 :: Int)) $ \life ->
    let end = addUTCTime (fromIntegral life) from
        due = renewalTime from end
     in conjoin [counterexample "after the start" (due > from), counterexample "before the end" (due < end), addUTCTime (2 * fromIntegral life / 3) from === due]

blank :: CertificateStatus
blank = CertificateStatus "a.example.org" Certificate.CertificateWaiting Nothing Nothing Nothing

keptWhileGood :: Property
keptWhileGood = forAll someTime $ \now -> forAll someTime $ \end -> forAll (listOf (elements [CertificateRequested "a", CertificateFailed "a" "no" (addUTCTime 60 now)])) $ \events ->
    let before = blank{certificateUntil = Just end}
        after = foldl (flip (advance now)) before events
     in not (null events) ==> certificateUntil after === (if end > now then Just end else Nothing)

oneLine :: Property
oneLine = forAll (listOf (elements "ab \n\r\t\ESC\DEL\128é\"")) $ \s -> forAll someTime $ \now ->
    case certificateWhy (advance now (CertificateFailed "a" (concat (replicate 40 s)) now) blank) of
        Nothing -> counterexample "no reason" False
        Just why -> counterexample (show why) (Text.length why <= 603 && Text.all (>= ' ') why && Text.all (`notElem` ("\DEL\128" :: String)) why)

urls :: Gen Text
urls = (\h p -> "https://" <> Text.pack h <> Text.pack p) <$> listOf1 (elements "ab.-:9") <*> listOf (elements "/ab.-%_~?=:")

foldersApart :: Property
foldersApart = forAll urls $ \a -> forAll urls $ \b ->
    conjoin [(authorityFolder a == authorityFolder b) === (a == b), counterexample (authorityFolder a) (segment (authorityFolder a))]
  where
    segment n = n `notElem` ["", ".", ".."] && '/' `notElem` n

filesApart :: Property
filesApart = forAll urls $ \u -> forAll (elements names) $ \a -> forAll (elements names) $ \b ->
    let p = placesFor "/state" u
        files n = [keyFile p n, certificateFile p n]
     in conjoin
            [ (files a == files b) === (a == b)
            , counterexample (show p) (all (("/state/" <> authorityFolder u <> "/") `isInfixOf`) (p.placeAccount : files a))
            , counterexample "the account's key is nobody's directory" (p.placeAccount `notElem` map takeDirectory (files a))
            ]
  where
    names = ["a.example.org", "b.example.org", "account.jwk", "certificates.org"] :: [Text]

-------------------------------------------------------------------------------
-- the files

modeOf :: FilePath -> IO Int
modeOf p = (\st -> fromIntegral (fileMode st .&. 0o777)) <$> getFileStatus p

withUmask :: Int -> IO a -> IO a
withUmask m act = bracket (setFileCreationMask (fromIntegral m)) setFileCreationMask (const act)

secretFiles :: Assertion
secretFiles = withSystemTempDirectory "salmon-acme" $ \dir -> withUmask 0 $ do
    let path = dir </> "key.pem"
    -- left by a run that was cut short, and readable by all
    ByteString.writeFile (path <> ".new") "old"
    setFileMode (path <> ".new") 0o644
    writeSecret path (pure "one")
    assertEqual "mode" 0o600 =<< modeOf path
    assertEqual "nothing left beside it" ["key.pem"] . filter (`notElem` [".", ".."]) =<< getDirectoryContents dir
    writeSecret path (assertFailure "a key that is there was made again")
    assertEqual "content" "one" =<< ByteString.readFile path

preparing :: Assertion
preparing = withSystemTempDirectory "salmon-acme" $ \dir -> withUmask 0 $ do
    let state = dir </> "state"
        places = placesFor state "https://acme.example.org/dir"
        name = "a.example.org"
        key = keyFile places name
    assertEqual "made" (Right ()) =<< prepare places [name]
    forM_ [state, places.placeAuthority, places.placeCertificates, takeDirectory key] $ \d -> assertEqual d 0o700 =<< modeOf d
    assertEqual "again" (Right ()) =<< prepare places [name]
    -- what systemd's StateDirectory= gives
    setFileMode state 0o755
    assertEqual "others may list the state directory" (Right ()) =<< prepare places [name]
    setFileMode state 0o775
    refused "a directory others can write to" state =<< prepare places [name]
    setFileMode state 0o700
    ByteString.writeFile key "PRIVATE-BYTES"
    setFileMode key 0o640
    refused "a key others can read" key =<< prepare places [name]
    setFileMode key 0o600
    assertEqual "tight again" (Right ()) =<< prepare places [name]
    refused "no parent to make it in" "nowhere" =<< prepare (placesFor (dir </> "nowhere" </> "state") "https://a/") [name]
    ByteString.writeFile (dir </> "file") ""
    refused "a file in its place" "file" =<< prepare (placesFor (dir </> "file") "https://a/") [name]
  where
    refused what path r = case r of
        Left why -> do
            assertBool (what <> ": " <> Text.unpack why) (takeFileName path `isInfixOf` Text.unpack why)
            assertBool "no content in the refusal" (not ("PRIVATE-BYTES" `Text.isInfixOf` why))
        Right () -> assertFailure (what <> " was accepted")

-------------------------------------------------------------------------------
-- around an issuer

{- | Signs with @openssl@: a self-signed certificate on the key it is given,
valid for so many days.
-}
selfSigned :: FilePath -> Int -> Issuer
selfSigned keyPath days name _ = do
    pem <- readProcess "openssl" ["req", "-x509", "-key", keyPath, "-subj", "/CN=" <> Text.unpack name, "-days", show days] ""
    pure (Right (Char8.pack pem))

wantedIn :: FilePath -> Challenge -> [Text] -> Wanted
wantedIn dir challenge names = Wanted ("a.example.org" :| names) [] "https://acme.example.org/dir" dir challenge

serial :: Certificates -> Text -> IO (Maybe Integer)
serial c name = do
    TLS.Credentials creds <- TLS.onServerNameIndication (certificateHooks c TLS.defaultParamsServer.serverHooks) (Just (Text.unpack name))
    pure $ case creds of
        ((X509.CertificateChain (leaf : _), _) : _) -> Just (X509.certSerial (X509.getCertificate leaf))
        _ -> Nothing

-- | The provider running, with everything it says.
running :: Certificates -> (IO [CertificateStatus] -> IO a) -> IO a
running c act = do
    said <- newIORef []
    bracket
        (forkIO (certificateRun c (\st -> atomicModifyIORef' said (\xs -> (st : xs, ())))))
        killThread
        (const (act (reverse <$> readIORef said)))

eventually :: String -> IO Bool -> IO ()
eventually what ok = go (600 :: Int)
  where
    go 0 = assertFailure ("not within 60s: " <> what)
    go n = do
        yes <- ok
        unless yes (threadDelay 100000 >> go (n - 1))

made :: Either Text Certificates -> IO Certificates
made = either (assertFailure . Text.unpack) pure

lifeOf :: Challenge -> Assertion
lifeOf challenge = withSystemTempDirectory "salmon-acme" $ \dir -> do
    orders <- newIORef (0 :: Int)
    let wanted = wantedIn (dir </> "state") challenge []
        name = "a.example.org"
        issuer _ places _ n key = do
            atomicModifyIORef' orders (\k -> (k + 1, ()))
            selfSigned (keyFile places n) 30 n key
        places' = placesFor wanted.wantedStateDir wanted.wantedDirectory
    first <- made =<< acmeCertificatesWith id issuer wanted
    assertEqual "nothing yet" Nothing =<< serial first name
    assertEqual "and nothing was ordered by setting up" 0 =<< readIORef orders
    one <- running first $ \said -> do
        eventually "a certificate" (isJust <$> serial first name)
        eventually "serving" ((== [Certificate.CertificateOrdering, Certificate.CertificateServing]) . map certificateState <$> said)
        assertEqual "an unknown name gets the first one" True . isJust =<< serial first "other.example.org"
        assertEqual "whatever the case" True . isJust =<< serial first "A.Example.ORG"
        serial first name
    forM_ [places'.placeAccount, keyFile places' name] $ \f -> assertEqual f 0o600 =<< modeOf f
    key <- ByteString.readFile (keyFile places' name)

    again <- made =<< acmeCertificatesWith id issuer wanted
    statuses <- certificateStatuses again
    assertBool "known before the first look" (all (isJust . certificateUntil) statuses)
    running again $ \_ -> do
        eventually "the stored one" ((== one) <$> serial again name)
        eventually "serving" (all ((== Certificate.CertificateServing) . certificateState) <$> certificateStatuses again)
    assertEqual "a restart orders nothing" 1 =<< readIORef orders

    -- the clock 21 of the 30 days later
    let later s = s{getTime = addUTCTime (21 * 86400) <$> getTime s}
    third <- made =<< acmeCertificatesWith later issuer wanted
    running third $ \_ -> eventually "a new one" ((\s -> isJust s && s /= one) <$> serial third name)
    assertEqual "one order more" 2 =<< readIORef orders
    assertEqual "on the same key" key =<< ByteString.readFile (keyFile places' name)

renewalTrouble :: Assertion
renewalTrouble = withSystemTempDirectory "salmon-acme" $ \dir -> do
    let state = dir </> "state"
        names = ["b.example.org"]
        wanted = wantedIn state TlsAlpn01 names
        sign days _ places _ n = selfSigned (keyFile places n) days n
    before <- made =<< acmeCertificatesWith id (sign 30) wanted
    (oldA, oldB) <- running before $ \_ -> do
        eventually "both" (and <$> mapM (fmap isJust . serial before) ["a.example.org", "b.example.org"])
        (,) <$> serial before "a.example.org" <*> serial before "b.example.org"
    -- due: one order hangs, the other fails twice and then works
    tries <- newIORef (0 :: Int)
    let later s = s{getTime = addUTCTime (21 * 86400) <$> getTime s, retryDelay = const 1, renewAt = \v -> addUTCTime (-86400 * 15) v.notAfter}
        trouble w places st n key
            | n == "a.example.org" = threadDelay maxBound >> pure (Left "never")
            | otherwise = do
                k <- atomicModifyIORef' tries (\k -> (k + 1, k))
                if k < 2 then ioError (userError "the network\nis down") else sign 60 w places st n key
    c <- made =<< acmeCertificatesWith later trouble wanted
    running c $ \said -> do
        eventually "b renewed, a's order hanging" ((\s -> isJust s && s /= oldB) <$> serial c "b.example.org")
        assertEqual "a's old one is in use" oldA =<< serial c "a.example.org"
        states <- certificateStatuses c
        assertEqual "a is being ordered, its old one known" [(Certificate.CertificateOrdering, True)] [(certificateState s, isJust (certificateUntil s)) | s <- states, certificateName s == "a.example.org"]
        failures <- filter ((== Certificate.CertificateFailed) . certificateState) <$> said
        assertEqual "each failure is said" 2 (length failures)
        forM_ failures $ \f -> do
            assertBool "with the reason, on one line" (maybe False ("the network is down" `Text.isInfixOf`) (certificateWhy f))
            assertBool "the old one still in use, and when it is tried again" (isJust (certificateUntil f) && isJust (certificateNext f))
        eventually "and the reason goes away with the success" (any (\s -> certificateName s == "b.example.org" && isNothing (certificateWhy s)) <$> certificateStatuses c)

keyLost :: Assertion
keyLost = withSystemTempDirectory "salmon-acme" $ \dir -> do
    let wanted = wantedIn (dir </> "state") TlsAlpn01 []
        places' = placesFor wanted.wantedStateDir wanted.wantedDirectory
        key = keyFile places' "a.example.org"
        issuer _ places _ n = selfSigned (keyFile places n) 30 n
    first <- made =<< acmeCertificatesWith id issuer wanted
    running first $ \_ -> eventually "a certificate" (isJust <$> serial first "a.example.org")
    removeFile key
    again <- made =<< acmeCertificatesWith id issuer wanted
    running again $ \_ -> eventually "a certificate on a new key" (isJust <$> serial again "a.example.org")
    assertEqual "mode" 0o600 =<< modeOf key
