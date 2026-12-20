{- | Certificate issuance and rotation against a machine's own clock
("SreBox.CertClock", "Salmon.Builtin.Nodes.Certificates").

* 'tests': Layer 0 (the graph's shape, what it renders, the reading of
  @openssl x509 -dates@, the check's model, with QuickCheck properties) and
  Layer 1 (the graph run on the host, by the host's clock, twice; the
  builtins' check on a real certificate against an injected clock; a
  certificate dated in the future, as one issued under a clock that was
  ahead, re-issued by the next pass).
* 'vmTests': Layer 3. Boots the smoke guest ('smokeRootfs', as
  "Test.QemuSmokeSpec" does, whose packages include @openssl@:
  'Debootstrap.smokeGuestPackages'), copies @salmon-cert-clock-fixture@
  (built static, see that fixture's haddock) into the guest's @\/tmp@, and
  runs one pass after another, each after setting
  the __guest's__ clock with @date -s@ (the host's clock is never touched):
  now, now again, +9.5 days, +29.5 days, +89.5 days, then back to now. At
  each pass it reads every certificate's serial and dates before and after,
  and checks that

  - exactly the certificates 'CertClock.expectedRenewals' says are due at
    the guest's time are re-issued, and each pass's set is also the one
    written in the scenario (so the model cannot drift silently);
  - a re-issued certificate's @notBefore@ is the guest's clock at the pass,
    not the host's;
  - the host's own expiry check (@-checkend@ with the builtins' day,
    'Certificates.checkCertNotExpiringWithin', run here on a copy of the
    certificate the guest replaced) said "not due": the decision was the
    guest's. (The builtins' full check also fails a certificate whose
    @notBefore@ is after the host's clock, which every certificate the guest
    issued ahead of it is, so it would not tell the two apart);
  - the CA-signed leaf verifies against the CA by the guest's clock after
    every rotation;
  - after the clock goes back, every certificate issued ahead of it (here
    all three) is not yet valid and is re-issued, and the leaf verifies
    again (feature @f193c1c4@; before it they were kept, and the leaf failed
    verification until the clock caught up).

@openssl@ and its @\/etc\/ssl\/openssl.cnf@ are the guest's own, from its
tree (nothing is copied from the host or an image). A smoke tree without
them (one built before @openssl@ was added to
'Debootstrap.smokeGuestPackages': the debootstrap node skips a tree that is
already there) skips loudly, naming the rebuild, as it does without the opt-in (@SALMON_TEST_VMS=1@), the
privileges, qemu, the rootfs or the fixture.

Nothing is written into the shared 9p tree beyond what 'withVm' writes: the
state is under the guest's @\/tmp@ (a tmpfs). Before moving the clock the
test stops the guest's timers and moves journald to @\/run@ (so no timer
fires on the jump and no journal entry from the future lands in the tree),
and it puts the guest's clock back to the host's before the guest is shut
down, whatever happened.
-}
module Test.CertClockVmSpec (tests, vmTests) where

import Control.Exception (finally)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.List (isInfixOf)
import Data.Foldable (toList)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Text as Text
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, defaultTimeLocale, diffUTCTime, formatTime, fromGregorian, getCurrentTime, secondsToDiffTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.QuickCheck (Gen, chooseInt, chooseInteger, elements, forAll, listOf1, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..), upTree)
import qualified Salmon.Builtin.Nodes.Certificates as Certificates
import Salmon.Builtin.Extension (Extension (..), evalDeps)
import Data.Functor.Identity (runIdentity)
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Builtin.Nodes.Debian.Package (Package (..))
import qualified Salmon.Builtin.Nodes.Debian.Debootstrap as Debootstrap
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import qualified SreBox.CertClock as CertClock
import SreBox.CertClock (CertFacts (..), Which (..))
import qualified SreBox.GuestFixtures as GuestFixtures
import Test.Harness

tests :: TestTree
tests =
    testGroup
        "SreBox.CertClock"
        [ testGroup "Layer 0" layer0
        , testCase "Layer 1: issued once by the host's clock, a second pass re-issues nothing" hostPasses
        , testCase "Layer 1: the builtins' check against an injected clock (not yet valid, then valid)" hostInjectedClock
        , testCase "Layer 1: a certificate dated in the future is re-issued by the next pass" hostFutureCertificate
        ]

-------------------------------------------------------------------------------
-- Layer 0

root0 :: FilePath
root0 = "/tmp/salmon-cert-clock/state"

layer0 :: [TestTree]
layer0 =
    [ testCase "the graph: a CA, a leaf it signs after it, a self-signed certificate; no conflict" $ do
        let dag = Dag.foldDag Dag.sameRepresentative (evalDeps (CertClock.certClock silent root0))
            caRef = mkRef "openssl-ca" (root0 </> "ca/ca.pem")
            leafRef = mkRef "openssl-ca-sign" (root0 </> "leaf/leaf.pem")
            selfRef = mkRef "openssl-selfsign" (root0 </> "self/self.pem")
            rootRef = mkRef "cert-clock" root0
        assertEqual "conflicts" 0 (length dag.dagConflicts)
        forM_ [caRef, leafRef, selfRef, rootRef] $ \r ->
            assertBool ("missing node " <> show r) (Map.member r dag.dagNodes)
        let depsOf r = Map.findWithDefault [] r dag.dagDependencies
        assertBool "the leaf waits for its CA" (caRef `elem` depsOf leafRef)
        assertBool "the root waits for the leaf and the self-signed one" (all (`elem` depsOf rootRef) [leafRef, selfRef])
    , testCase "the root node's help and notes, pinned" $ do
        let xs = toList (CertClock.certClock silent root0).node :: [Extension]
        assertEqual "help" ["certificates renewed by the local clock"] [x.help | x <- xs]
        assertEqual "notes" [["a CA (90 days), a leaf it signs (30 days), a self-signed certificate (10 days)"]] [x.notes | x <- xs]
    , testCase "the certificate paths, the lifetimes and the window" $ do
        assertEqual "paths" [root0 </> "ca/ca.pem", root0 </> "leaf/leaf.pem", root0 </> "self/self.pem"] (map (CertClock.certPath root0) CertClock.allWhich)
        assertEqual "days" [90, 30, 10] (map CertClock.validityDays CertClock.allWhich)
        assertEqual "the builtins' window" (Certificates.checkendArgv CertClock.renewalWindowSeconds "p") ["x509", "-checkend", "86400", "-noout", "-in", "p"]
    , testCase "reads openssl's output, a space-padded day included" $ do
        let out = "serial=0A1B2C\nnotBefore=Jan  7 03:04:05 2027 GMT\nnotAfter=Feb 16 03:04:05 2027 GMT\n"
        assertEqual
            ""
            (Right (CertFacts "0A1B2C" (utc 2027 1 7 3 4 5) (utc 2027 2 16 3 4 5)))
            (CertClock.parseCertFacts out)
        assertBool "a missing field is refused" (either (const True) (const False) (CertClock.parseCertFacts "serial=01\nnotBefore=Jan  7 03:04:05 2027 GMT\n"))
    , testCase "sets the clock with date -s, whole seconds" $
        assertEqual "" ["date", "-u", "-s", "@1797563045"] (CertClock.setClockArgv (addUTCTime 0.75 (utc 2026 12 18 3 4 5)))
    , testProperty "openssl's date round-trips (whole seconds)" $
        forAll genTime $ \t -> CertClock.parseOpensslTime (CertClock.renderOpensslTime t) === Just t
    , testProperty "the facts round-trip" $
        forAll genFacts $ \f -> CertClock.parseCertFacts (CertClock.renderCertFacts f) === Right f
    , testProperty "the facts argv names the certificate, never a key" $
        forAll genRoot $ \r ->
            forAll (elements CertClock.allWhich) $ \w ->
                let argv = CertClock.factsArgv (CertClock.certPath r w)
                 in last argv == CertClock.certPath r w && not (any (".key" `isInfixOf`) argv)
    , testProperty "a certificate just issued is not due; it is due a day before it ends, and from then on" $
        forAll genTime $ \t ->
            forAll (elements CertClock.allWhich) $ \w ->
                forAll (chooseInteger (0, 400 * 86400)) $ \later ->
                    let f = issued t w
                        ends = addUTCTime (days (CertClock.validityDays w)) t
                        dueFrom = addUTCTime (negate 86400) ends
                     in not (CertClock.dueAt t (Just f))
                            && CertClock.dueAt (addUTCTime (fromInteger later) dueFrom) (Just f)
    , testProperty "from notBefore on, due is monotone in the clock: a clock going back to no earlier than notBefore never makes a certificate due" $
        forAll genFacts $ \f ->
            forAll (chooseInteger (0, 400 * 86400)) $ \since ->
                forAll (chooseInteger (0, 400 * 86400)) $ \later ->
                    let a = addUTCTime (fromInteger since) f.factNotBefore
                        b = addUTCTime (fromInteger later) a
                     in not (CertClock.dueAt a (Just f)) || CertClock.dueAt b (Just f)
    , testProperty "a certificate from the future (notBefore after the clock) is due" $
        forAll genFacts $ \f ->
            forAll (chooseInteger (1, 400 * 86400)) $ \ahead ->
                CertClock.dueAt (addUTCTime (negate (fromInteger ahead)) f.factNotBefore) (Just f)
    , testProperty "a notBefore at or before the clock plays no part" $
        forAll genFacts $ \f ->
            forAll genTime $ \now ->
                forAll genTime $ \nb ->
                    let early = min nb now
                     in CertClock.dueAt now (Just f{factNotBefore = min f.factNotBefore now}) === CertClock.dueAt now (Just f{factNotBefore = early})
    , testCase "reads the notBefore line of openssl -startdate" $ do
        assertEqual "argv" ["x509", "-noout", "-startdate", "-in", "p"] (Certificates.startdateArgv "p")
        assertEqual "parsed" (Just (utc 2027 1 7 3 4 5)) (Certificates.parseStartdate "notBefore=Jan  7 03:04:05 2027 GMT\n")
        assertEqual "no line" Nothing (Certificates.parseStartdate "notAfter=Jan  7 03:04:05 2027 GMT\n")
        assertBool "a second ahead is not yet valid" (Certificates.notYetValidAt (utc 2027 1 7 3 4 4) (utc 2027 1 7 3 4 5))
        assertBool "the same second is valid" (not (Certificates.notYetValidAt (utc 2027 1 7 3 4 5) (utc 2027 1 7 3 4 5)))
    , testProperty "a missing certificate is always due" $
        forAll genTime $ \now -> CertClock.dueAt now Nothing
    , testCase "the smoke guest's tree has openssl (the Layer 3 case runs the guest's own)" $
        assertEqual "packages" (Debootstrap.vmEssentials <> [Package "openssl"]) Debootstrap.smokeGuestPackages
    , testCase "the scenario's expected renewals follow the model" $ do
        -- the Layer 3 scenario, simulated: issue times by the guest's clock
        let t0 = utc 2027 1 1 0 0 0
            at d = addUTCTime (days' d) t0
            steps = [(0, [CA, Leaf, Self]), (0, []), (9.5, [Self]), (29.5, [Leaf, Self]), (89.5, [CA, Leaf, Self]), (0, [CA, Leaf, Self]), (0, [])]
            go _ [] = pure ()
            go st ((d, want) : rest) = do
                let now = at d
                    got = CertClock.expectedRenewals now [(w, lookup w st) | w <- CertClock.allWhich]
                assertEqual ("at +" <> show d <> " days") want got
                go ([(w, issued now w) | w <- got] <> [(w, f) | (w, f) <- st, w `notElem` got]) rest
        go [] steps
    ]

utc :: Integer -> Int -> Int -> Int -> Int -> Int -> UTCTime
utc y mo d h mi sec = UTCTime (fromGregorian y mo d) (secondsToDiffTime (fromIntegral (h * 3600 + mi * 60 + sec)))

days :: Int -> NominalDiffTime
days n = fromIntegral n * 86400

days' :: Double -> NominalDiffTime
days' d = realToFrac (d * 86400)

issued :: UTCTime -> Which -> CertFacts
issued t w = CertFacts "01" t (addUTCTime (days (CertClock.validityDays w)) t)

-- | Whole seconds, 2000 to 2100.
genTime :: Gen UTCTime
genTime = posixSecondsToUTCTime . fromInteger <$> chooseInteger (946684800, 4102444800)

genFacts :: Gen CertFacts
genFacts = do
    serial <- Text.pack <$> listOf1 (elements "0123456789ABCDEF")
    a <- genTime
    b <- genTime
    pure (CertFacts serial (min a b) (max a b))

genRoot :: Gen FilePath
genRoot = do
    n <- chooseInt (1, 4)
    segs <- vectorOf n (listOf1 (elements "abcxyz-_.0189"))
    pure ("/" <> foldr1 (</>) segs)

-------------------------------------------------------------------------------
-- Layer 1

hostPasses :: IO ()
hostPasses = requireExecutable "openssl" $
    withSystemTempDirectory "salmon-cert-clock" $ \tmp -> do
        let root = tmp </> "state"
        ok1 <- upTree silent (pure . runIdentity) (CertClock.certClock silent root)
        assertBool "first pass" ok1
        first <- forM CertClock.allWhich (hostFacts . CertClock.certPath root)
        now <- getCurrentTime
        assertEqual "nothing due right after" [] (CertClock.expectedRenewals now (zip CertClock.allWhich (map Just first)))
        ok2 <- upTree silent (pure . runIdentity) (CertClock.certClock silent root)
        assertBool "second pass" ok2
        second <- forM CertClock.allWhich (hostFacts . CertClock.certPath root)
        assertEqual "no serial changed" (map factSerial first) (map factSerial second)
        (code, _, err) <- readProcessWithExitCode "openssl" ["verify", "-CAfile", CertClock.certPath root CA, CertClock.certPath root Leaf] ""
        assertEqual ("the leaf verifies: " <> err) ExitSuccess code

{- | The builtins' check ('Certificates.checkCertValidNotExpiringWithinAt',
which 'Certificates.checkCertNotExpiringSoon' runs with the real clock) on
a certificate issued by the graph, with the clock injected: a second before
its notBefore it is not yet valid; at its notBefore, and by the real clock,
it is in place. The host's clock is never touched.
-}
hostInjectedClock :: IO ()
hostInjectedClock = requireExecutable "openssl" $
    withSystemTempDirectory "salmon-cert-clock" $ \tmp -> do
        let root = tmp </> "state"
            path = CertClock.certPath root Leaf
        ok <- upTree silent (pure . runIdentity) (CertClock.certClock silent root)
        assertBool "first pass" ok
        f <- hostFacts path
        early <- Certificates.checkCertValidNotExpiringWithinAt (pure (addUTCTime (-1) f.factNotBefore)) CertClock.renewalWindowSeconds path
        case early of
            Failure msg -> assertBool ("the failure says why: " <> Text.unpack msg) ("not yet valid" `Text.isInfixOf` msg && Text.pack path `Text.isInfixOf` msg)
            other -> assertFailure ("a second before notBefore: " <> show other)
        atStart <- Certificates.checkCertValidNotExpiringWithinAt (pure f.factNotBefore) CertClock.renewalWindowSeconds path
        assertEqual "at notBefore" Success atStart
        real <- Certificates.checkCertNotExpiringSoon path
        assertEqual "by the real clock" Success real

{- | What a machine sees after its clock, ahead when it issued, is set back:
the graph issues once, then the self-signed certificate is replaced (same
key and request) by one valid from tomorrow ('futureArgv'). The next pass
re-issues that one only, by the host's clock, and the one after re-issues
nothing. Skips loudly if this @openssl@ has no @-not_before@ (before 3.4).
-}
hostFutureCertificate :: IO ()
hostFutureCertificate = requireExecutable "openssl" $
    withSystemTempDirectory "salmon-cert-clock" $ \tmp -> do
        let root = tmp </> "state"
            pass label = do
                ok <- upTree silent (pure . runIdentity) (CertClock.certClock silent root)
                assertBool label ok
                forM CertClock.allWhich (hostFacts . CertClock.certPath root)
        first <- pass "first pass"
        now <- getCurrentTime
        let self = CertClock.selfSigned root
            from = addUTCTime 86400 now
        (code, _, err) <-
            readProcessWithExitCode
                "openssl"
                (futureArgv (Certificates.csrPath self.selfSignedRequest) (Certificates.keyPath self.selfSignedRequest.certKey) self.selfSignedPEMPath from (addUTCTime (days CertClock.selfValidityDays) from))
                ""
        if code /= ExitSuccess
            then skip ("this openssl cannot date a certificate in the future (-not_before, OpenSSL 3.4+): " <> err)
            else do
                planted <- hostFacts self.selfSignedPEMPath
                assertBool "the planted certificate is from the future" (planted.factNotBefore > now)
                verdict <- Certificates.checkCertNotExpiringSoon self.selfSignedPEMPath
                case verdict of
                    Failure msg -> assertBool ("not yet valid: " <> Text.unpack msg) ("not yet valid" `Text.isInfixOf` msg)
                    other -> assertFailure ("the planted certificate's check: " <> show other)
                second <- pass "the pass after the clock went back"
                after <- getCurrentTime
                let changed = [w | (w, a, b) <- zip3 CertClock.allWhich first second, a /= b]
                assertEqual "re-issued" [Self] changed
                let renewed = second !! fromEnum Self
                assertBool ("the new one is valid now: notBefore " <> show renewed.factNotBefore) (renewed.factNotBefore <= after)
                assertBool "a new serial" (renewed.factSerial /= planted.factSerial)
                third <- pass "the next pass"
                assertEqual "nothing re-issued" (map factSerial second) (map factSerial third)
                (vcode, _, verr) <- readProcessWithExitCode "openssl" ["verify", "-CAfile", CertClock.certPath root Self, CertClock.certPath root Self] ""
                assertEqual ("the self-signed certificate verifies: " <> verr) ExitSuccess vcode

{- | The argv (after @openssl@) signing @csr@ with @key@ into @out@, valid
from @from@ to @to@: what an issuance under a clock that was ahead leaves.
The key is named by path only and never read here.
-}
futureArgv :: FilePath -> FilePath -> FilePath -> UTCTime -> UTCTime -> [String]
futureArgv csr key out from to =
    ["x509", "-req", "-in", csr, "-key", key, "-out", out, "-not_before", asn1 from, "-not_after", asn1 to]
  where
    asn1 = formatTime defaultTimeLocale "%Y%m%d%H%M%SZ"

hostFacts :: FilePath -> IO CertFacts
hostFacts path = do
    (code, out, err) <- readProcessWithExitCode "openssl" (CertClock.factsArgv path) ""
    unless (code == ExitSuccess) (assertFailure ("openssl x509 " <> path <> ": " <> err))
    either (\e -> assertFailure (path <> ": " <> e) >> undefined) pure (CertClock.parseCertFacts (Text.pack out))

-------------------------------------------------------------------------------
-- Layer 3

vmTests :: TestTree
vmTests =
    testGroup
        "SreBox.CertClock (Layer 3, the guest's own clock)"
        [testCase "issuance and rotation follow the guest's clock, not the host's" guestClock]

-- | The guest's tree: the smoke one ('Debootstrap.smokeGuestPackages'), under @SALMON_TEST_VMS_ROOT@.
smokeRootfs :: FilePath
smokeRootfs = vmRootfs "smoke"

-- | What the test needs of the tree beyond what boots: @openssl req@ refuses to run without its configuration.
opensslInTree :: [FilePath]
opensslInTree = ["usr/bin/openssl", "etc/ssl/openssl.cnf"]

fixtureName :: String
fixtureName = "salmon-cert-clock-fixture"

guestDir, guestBin, guestRoot :: FilePath
guestDir = "/tmp/salmon-cert-clock"
guestBin = guestDir </> "bin"
guestRoot = guestDir </> "state"

-- | One pass of the scenario: the guest's clock, as days from the host's.
data Step = Step {stepLabel :: String, stepOffsetDays :: Double, stepRenews :: [Which]}

scenario :: [Step]
scenario =
    [ Step "first pass, the guest at the host's time" 0 [CA, Leaf, Self]
    , Step "second pass, nothing due" 0 []
    , Step "the guest 9.5 days ahead: the 10-day certificate is due" 9.5 [Self]
    , Step "the guest 29.5 days ahead: the 30-day leaf and the self-signed one" 29.5 [Leaf, Self]
    , Step "the guest 89.5 days ahead: the 90-day CA and everything under it" 89.5 [CA, Leaf, Self]
    , Step "the guest back at the host's time: the certificates issued ahead of it are not yet valid, all re-issued" 0 [CA, Leaf, Self]
    , Step "the guest at the host's time again: nothing due" 0 []
    ]

guestClock :: IO ()
guestClock = requireCertClockVm $ \fixture ->
    withVm smokeRootfs $ \access -> do
        let sh = guestSh access
        (mcode, _, merr) <- sh ("mkdir -p " <> guestBin)
        assertEqual ("mkdir on the guest: " <> merr) ExitSuccess mcode
        scpToVm access fixture (guestBin </> fixtureName)
        (ccode, _, cerr) <- sh ("chmod 0755 " <> guestBin </> fixtureName)
        assertEqual ("chmod on the guest: " <> cerr) ExitSuccess ccode
        (vcode, vout, verr) <- sh "openssl version"
        unless (vcode == ExitSuccess) $
            assertFailure ("the guest's openssl does not run: " <> vout <> verr)
        hPutStrLn stderr ("NOTE: openssl on the guest: " <> takeWhile (/= '\n') vout)
        -- no timer fires on the jump, no journal entry from the future in the shared tree
        (qcode, qout, qerr) <- sh "systemctl stop '*.timer'; journalctl --relinquish-var"
        unless (qcode == ExitSuccess) (hPutStrLn stderr ("NOTE: quiescing the guest said " <> show qcode <> ": " <> qout <> qerr))
        (forM_ scenario (runStep access)) `finally` resetClock access

runStep :: VmAccess -> Step -> IO ()
runStep access step = do
    let sh = guestSh access
        ctx = step.stepLabel <> ": "
    hostNow <- getCurrentTime
    let target = addUTCTime (days' step.stepOffsetDays) hostNow
    (scode, _, serr) <- sh (unwords (CertClock.setClockArgv target))
    assertEqual (ctx <> "setting the guest's clock: " <> serr) ExitSuccess scode
    guestBefore <- guestTime access
    assertBool (ctx <> "the guest's clock is " <> show guestBefore <> ", wanted " <> show target) (abs (diffUTCTime guestBefore target) < 5)
    before <- forM CertClock.allWhich (guestFacts access)
    -- the certificates about to be replaced, as the host's own check sees them
    hostVerdicts <- forM (zip CertClock.allWhich before) $ \(w, f) ->
        if isJust f && w `elem` step.stepRenews then (,) w . Just <$> hostCheck access w else pure (w, Nothing)
    let model = CertClock.expectedRenewals guestBefore (zip CertClock.allWhich before)
    assertEqual (ctx <> "the model, at the guest's time, agrees with the scenario") step.stepRenews model
    (code, out, err) <- sh (guestBin </> fixtureName <> " up " <> guestRoot)
    assertEqual (ctx <> "run up\nstdout: " <> out <> "\nstderr: " <> err) ExitSuccess code
    guestAfter <- guestTime access
    after <- forM CertClock.allWhich (guestFacts access)
    let renewed = [w | (w, b, Just a) <- zip3 CertClock.allWhich before after, fmap factSerial b /= Just a.factSerial || fmap factNotBefore b /= Just a.factNotBefore]
    assertEqual (ctx <> "re-issued") step.stepRenews renewed
    forM_ [(w, a) | (w, Just a) <- zip CertClock.allWhich after, w `elem` renewed] $ \(w, a) -> do
        -- notBefore is the guest's clock at issuance (openssl does not backdate)
        assertBool
            (ctx <> show w <> " notBefore " <> show a.factNotBefore <> " not within the guest's pass [" <> show guestBefore <> ", " <> show guestAfter <> "]")
            (a.factNotBefore >= addUTCTime (-2) guestBefore && a.factNotBefore <= addUTCTime 2 guestAfter)
        when (step.stepOffsetDays > 1) $
            assertBool (ctx <> show w <> " was issued by the host's clock") (diffUTCTime a.factNotBefore hostNow > days' (step.stepOffsetDays - 1))
    forM_ hostVerdicts $ \(w, v) -> case v of
        Nothing -> pure ()
        Just verdict ->
            -- every replaced certificate was not due by the host's clock
            assertEqual (ctx <> "the host's check of the " <> show w <> " certificate the guest replaced") Success verdict
    (vcode, vout, verr) <- sh ("openssl verify -CAfile " <> CertClock.certPath guestRoot CA <> " " <> CertClock.certPath guestRoot Leaf)
    assertEqual (ctx <> "the leaf verifies against the CA by the guest's clock: " <> vout <> verr) ExitSuccess vcode
    hPutStrLn stderr ("NOTE: " <> ctx <> "renewed " <> show renewed <> " at guest time " <> show guestBefore)

-- | The guest's clock back to the host's, whatever happened.
resetClock :: VmAccess -> IO ()
resetClock access = do
    now <- getCurrentTime
    (code, _, err) <- guestSh access (unwords (CertClock.setClockArgv now))
    unless (code == ExitSuccess) (hPutStrLn stderr ("WARNING: could not reset the guest's clock: " <> err))

-- | A shell command on the guest, with the copied fixture on @PATH@.
guestSh :: VmAccess -> String -> IO (ExitCode, String, String)
guestSh access script =
    sshToVm
        access
        ["sh", "-c", quoteForRemoteShell ("PATH=" <> guestBin <> ":$PATH; export PATH; " <> script)]

guestTime :: VmAccess -> IO UTCTime
guestTime access = do
    (code, out, err) <- guestSh access "date -u +%s"
    unless (code == ExitSuccess) (assertFailure ("date on the guest: " <> err))
    case reads out of
        [(n, _)] -> pure (posixSecondsToUTCTime (fromInteger n))
        _ -> assertFailure ("date on the guest printed " <> out) >> undefined

-- | A certificate's public facts on the guest; 'Nothing' if it is not there.
guestFacts :: VmAccess -> Which -> IO (Maybe CertFacts)
guestFacts access w = do
    let p = CertClock.certPath guestRoot w
    (code, out, err) <- guestSh access ("if [ -f " <> p <> " ]; then openssl " <> unwords (CertClock.factsArgv p) <> "; else echo missing; fi")
    unless (code == ExitSuccess) (assertFailure ("reading " <> p <> " on the guest: " <> err))
    if lines out == ["missing"]
        then pure Nothing
        else either (\e -> assertFailure (p <> ": " <> e) >> undefined) (pure . Just) (CertClock.parseCertFacts (Text.pack out))

{- | The host's own expiry check (@-checkend@ with the builtins' day,
'Certificates.checkCertNotExpiringWithin') of the guest's certificate: the
PEM (public) is copied to a host temp file first. Not the builtins' full
check: a certificate the guest issued ahead of the host is not yet valid by
the host's clock, and the point here is that the host would not have
renewed it /for expiry/.
-}
hostCheck :: VmAccess -> Which -> IO CheckResult
hostCheck access w = withSystemTempDirectory "salmon-cert-clock-host" $ \tmp -> do
    let p = CertClock.certPath guestRoot w
    (code, out, err) <- guestSh access ("cat " <> p)
    unless (code == ExitSuccess && "BEGIN CERTIFICATE" `isInfixOf` out) (assertFailure ("reading " <> p <> " on the guest: " <> err))
    writeFile (tmp </> "cert.pem") out
    Certificates.checkCertNotExpiringWithin CertClock.renewalWindowSeconds (tmp </> "cert.pem")

-- | Every reason the test cannot run here, each skipped loudly.
requireCertClockVm :: (FilePath -> IO ()) -> IO ()
requireCertClockVm act = do
    optedIn <- vmTierOptedIn
    privileged <- hasVmPrivileges
    hasQemu <- isJust <$> findExecutable "qemu-system-x86_64"
    hasRootfs <- doesFileExist (smokeRootfs </> "etc/issue")
    missingOpenssl <- filterM (fmap not . doesFileExist . (smokeRootfs </>)) opensslInTree
    fixture <- GuestFixtures.lookupGuestBinary fixtureName
    let build = "salmon-qemu-smoke-rootfs-fixture \"$USER\" " <> smokeRootfs <> " (as root, or under salmon-qemu-rootless-rootfs build, see Test.QemuSmokeSpec)"
    case () of
        _
            | not optedIn -> skip vmTierOptInSkip
            | not privileged -> skip "needs root, or ip/qemu-system-x86_64 setcap'd (see Test.Harness.hasVmPrivileges)"
            | not hasQemu -> skip "qemu-system-x86_64 not found on PATH"
            | not hasRootfs -> skip ("no VM rootfs at " <> smokeRootfs <> ": " <> build)
            | not (null missingOpenssl) -> skip ("the tree at " <> smokeRootfs <> " has no " <> unwords missingOpenssl <> " (built before openssl was one of its packages?): move it aside and rebuild it with " <> build)
            | otherwise -> case fixture of
                Nothing -> skip ("no container build of " <> fixtureName <> " (salmon-guest-fixtures config build --static --target " <> fixtureName <> " | salmon-guest-fixtures run up)")
                Just bin -> do
                    hPutStrLn stderr ("NOTE: guest binary " <> fixtureName <> ": " <> bin)
                    act bin

skip :: String -> IO ()
skip msg = hPutStrLn stderr ("SKIPPED: " <> msg)
