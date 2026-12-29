{- | Layer 0 for "Salmon.Builtin.Nodes.Scaleway": against "Test.ScalewayFake",
a stand-in with a state, and for the client itself against a small HTTP server
on this machine. __Nothing here asks Scaleway anything.__

The properties run whole histories: passes of @up@, @check@ and @down@, each
request of which may be lost, answered with an error, or be the last thing
salmon does. "without the record" is a control: the same history, with a
record that forgets, does order twice, so the property can fail.
-}
module Test.ScalewaySpec (tests) where

import Control.Concurrent (forkIO, killThread)
import Control.Exception (SomeException, bracket, finally, throwIO, try)
import Control.Monad (forM, forM_, replicateM_, void, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef
import Data.List (isInfixOf, nub)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.HTTP.Types as HTTP
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as Socket
import qualified Network.Wai as Wai
import qualified Network.Wai.Handler.Warp as Warp
import System.Directory (doesFileExist, listDirectory, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.QuickCheck hiding (Discard, Failure, Success)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension (Extension (..), Op)
import Salmon.Builtin.Nodes.Scaleway.CloudInit (CloudInit (..))
import qualified Salmon.Builtin.Nodes.Scaleway.CloudInit as CloudInit
import Salmon.Builtin.Nodes.Scaleway.Core
import Salmon.Builtin.Nodes.Scaleway.ElasticMetal
import Salmon.Builtin.Nodes.Scaleway.Guard
import Salmon.Op.Actions (Act (..), Actions (..))
import Salmon.Op.OpGraph (OpGraph (..))
import Salmon.Reporter (ReporterM (..), silent)

import Test.ScalewayFake

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Scaleway (Layer 0, against a stand-in)"
        [ testGroup
            "ordering"
            [ testCase "an order, its body, and a second pass that sends nothing" orderOnce
            , testCase "a first install and its cloud-init go with the order" orderWithInstall
            , testCase "a lost answer: the next pass finds the server" orderAnswerLost
            , testCase "a lost answer and a list that is behind: a person is asked" orderListBehind
            , testCase "refused: nothing is left behind, and the next pass may order" orderRefused
            , testCase "never beside a namesake, a second mark or another order's record" orderDoubtful
            , testCase "a server whose mark was taken off is not replaced" orderMarkTakenOff
            , testCase "an offer that is not there, or an image that does not fit" orderPreflight
            , testCase "an offer that takes no cloud-init: refused before it is sent, by that offer only" orderOfferWithoutCloudInit
            , testProperty "a document is ordered only with an offer that takes it, and a refusal leaves no question" propOfferCloudInit
            , testCase "a record that cannot be kept: nothing is sent" orderWithoutDirectory
            , testCase "a slow delivery ends the pass, not the order" orderSlow
            , testCase "billed otherwise: reported; another machine: failed" orderDrift
            , testProperty "any history of passes orders at most one server" propOrdersOnce
            , testProperty "control: without the record, some history orders two" propForgetfulOrdersTwice
            , testProperty "up and down, any history: never two at a time, and nobody else's touched" propUpDown
            ]
        , testGroup
            "deleting"
            [ testCase "what the order made, and its record" deleteOwn
            , testCase "never a server rented by hand, of that name or not" deleteNotOthers
            , testCase "never one whose mark was taken off" deleteUnmarked
            , testCase "never one that is protected, committed or of another order" deleteHeld
            , testCase "one that stays is not reported as gone" deleteStays
            ]
        , testGroup
            "installing"
            [ testCase "nothing without the permission, for this server and what is on it" installPermission
            , testCase "once: the permission is spent" installSpent
            , testCase "a server that answers ping, or is in rescue mode, has something on it" installUnlisted
            , testCase "preflight: image, key, document" installPreflight
            , testCase "the document is handed over first, and an unknown one is not run" installCloudInitFirst
            , testCase "a changed document, hostname or key is reported, and nothing is sent" installChanged
            , testProperty "any history of passes installs at most once, and never over what is not named" propInstallsOnce
            , testProperty "whatever changed around an installed system, nothing is sent" propNothingReinstalls
            , testProperty "judgeInstall: MayInstall only as permitted" propMayInstall
            ]
        , testGroup
            "a server that is there"
            [ testCase "check by state" existingCheck
            , testCase "its address, IPv4 first" existingAddress
            , testCase "up waits, and does not make one" existingUp
            ]
        , testGroup
            "the client"
            [ testCase "the key goes in the header, from the file, and nowhere else" clientSends
            , testCase "a request is sent once, whatever happens to the connection" clientSendsOnce
            , testCase "nobody there: nothing was sent" clientNotSent
            , testCase "a key that is not one, an address that is not https" clientRefusesItself
            , testCase "statuses" clientStatuses
            , testProperty "an error never quotes the key or the document" propWithheld
            , testProperty "a list is whole or no list" propPages
            ]
        , testGroup
            "cloud-init and declarations"
            [ testCase "a user and keys, as JSON under #cloud-config" cloudInitRenders
            , testProperty "whatever is not a user name or a public key is refused, unquoted" propCloudInitRefuses
            , testCase "the longest document" cloudInitLength
            , testCase "ids and zones that would change the URL are refused before anything is sent" badIds
            , testCase "notes: billing, erasing, no secret, no document" notesSay
            ]
        ]

-------------------------------------------------------------------------------
-- Helpers

ext :: Op -> Extension
ext o = case o.node of
    Actions a -> a.extension
    Actionless -> error "a node without actions"

noWait :: Pace
noWait = Pace 12 0 (const (pure ()))

orderOf :: FilePath -> ServerOrder
orderOf dir =
    ServerOrder
        { orderKey = "web-1"
        , orderProject = project
        , orderZone = zone
        , orderOffer = offerName
        , orderBilling = Hourly
        , orderServerName = "web"
        , orderFirstInstall = Nothing
        , orderRecordFile = dir </> "web-1.json"
        , orderPace = noWait
        }

osOf :: Text -> OsInstall
osOf os = OsInstall{installOs = Os os, installHostname = "web", installSshKeys = [sshKey], installUser = Nothing, installCloudInit = Nothing}

installOf :: FilePath -> Text -> Maybe Erase -> ServerInstall
installOf dir os erase = ServerInstall{installServer = ServerRef project zone (ServerId (ident 100)), installWhat = osOf os, installErase = erase, installRecordFile = dir </> "install.json", installPace = noWait}

on100 :: Discard -> Maybe Erase
on100 = Just . Erase (ServerId (ident 100))

ourMark :: Text
ourMark = "salmon-order:web-1"

withWorld :: World -> (FilePath -> IORef World -> Api -> IO a) -> IO a
withWorld w act = withSystemTempDirectory "salmon-scaleway" $ \dir -> do
    ref <- newIORef w
    act dir ref (fakeApi ref)

attempt :: IO a -> IO (Either String a)
attempt act = either (\e -> Left (show (e :: SomeException))) Right <$> try act

succeeds :: IO a -> IO a
succeeds act = attempt act >>= either (assertFailure . ("failed: " <>)) pure

failsWith :: String -> IO a -> Assertion
failsWith part act =
    attempt act >>= \r -> case r of
        Left why | part `isInfixOf` why -> pure ()
        Left why -> assertFailure ("failed with " <> why <> ", not with " <> part)
        Right _ -> assertFailure ("did not fail; expected " <> part)

orders, installs, deletes :: World -> Int
orders w = length [() | SentOrder _ <- sent w]
installs w = length [() | SentInstall _ _ <- sent w]
deletes w = length [() | SentDelete _ <- sent w]

collecting :: (ReporterM IO Report -> IO a) -> IO ([Report], a)
collecting act = do
    seen <- newIORef []
    a <- act (ReporterM (\r -> modifyIORef' seen (r :)))
    rs <- readIORef seen
    pure (reverse rs, a)

installedMachine :: Text -> Machine
installedMachine os = (machine 100 "by-hand" []){mInstall = Just (os, "web", [sshKey], "completed"), mPing = "ping_status_up"}

-------------------------------------------------------------------------------
-- Ordering

orderOnce :: Assertion
orderOnce = withWorld (fresh [machine 100 "by-hand" ["prod"]]) $ \dir ref api -> do
    (reports, ()) <- collecting $ \r -> do
        let n = ext (orderedServer r api (orderOf dir))
        assertEqual "nothing there" (Failure "not ordered") =<< n.check
        n.up
        assertEqual "delivered" Success =<< n.check
        n.up
    w <- readIORef ref
    assertEqual "one order" 1 (orders w)
    assertEqual "its body" [object ["offer_id" .= offerId, "project_id" .= project.projectId, "name" .= ("web" :: Text), "description" .= ("ordered by salmon" :: Text), "tags" .= [ourMark], "option_ids" .= ([] :: [Text]), "protected" .= False]] [b | SentOrder b <- sent w]
    assertEqual "the price, once" [OrderingAt offerName "hourly" "0.077 EUR"] [x | x@OrderingAt{} <- reports]
    record <- ByteString.readFile (dir </> "web-1.json")
    assertEqual "the record" (Just (object ["for" .= (ourMark <> " in aa-test-1 of " <> project.projectId), "id" .= ident 1001])) (Aeson.decodeStrict record)
    assertEqual "nothing else in the directory" ["web-1.json"] =<< listDirectory dir

orderWithInstall :: Assertion
orderWithInstall = withWorld (fresh []) $ \dir ref api -> do
    let first = (osOf ubuntu){installCloudInit = Just (Reachable "salmon" ["ssh-ed25519 AAAA test"])}
        d = (orderOf dir){orderFirstInstall = Just first}
        n = ext (orderedServer silent api d)
    succeeds n.up
    assertEqual "" Success =<< n.check
    w <- readIORef ref
    let Right document = CloudInit.renderReachable "salmon" ["ssh-ed25519 AAAA test"]
        [Object body] = [b | SentOrder b <- sent w]
    assertEqual "the install" (Just (object ["os_id" .= ubuntu, "hostname" .= ("web" :: Text), "ssh_key_ids" .= [sshKey]])) (KeyMap.lookup "install" body)
    assertEqual "the document, in base64" (Just (String (Text.decodeUtf8 (Base64.encode document)))) (KeyMap.lookup "user_data" body)
    assertEqual "no other install" 0 (installs w)
    -- declared otherwise later: reported, and nothing happens
    (reports, _) <- collecting $ \r -> do
        let changed = ext (orderedServer r api d{orderFirstInstall = Just (osOf debian)})
        assertEqual "" Success =<< changed.check
        changed.up
    assertBool "reported" (not (null [() | LeftAlone _ _ <- reports]))
    w' <- readIORef ref
    assertEqual "nothing sent" (sent w) (sent w')

orderAnswerLost :: Assertion
orderAnswerLost = forM_ [LostAnswer, Fails, DiesAfter] $ \way ->
    withWorld (fresh []) $ \dir ref api -> do
        let n = ext (orderedServer silent api (orderOf dir))
        -- list, offers, list again, the order
        modifyIORef' ref (\w -> w{ways = [Fine, Fine, Fine, way]})
        r <- attempt n.up
        assertBool "the pass fails" (either (const True) (const False) r)
        succeeds n.up
        w <- readIORef ref
        assertEqual (show way) 1 (orders w)

orderListBehind :: Assertion
orderListBehind = withWorld (fresh []){behind = 5} $ \dir ref api -> do
    let n = ext (orderedServer silent api (orderOf dir))
    modifyIORef' ref (\w -> w{ways = [Fine, Fine, Fine, LostAnswer]})
    failsWith "may have been carried out" n.up
    failsWith "nobody knows what came of it" n.up
    n.check >>= \c -> case c of
        Failure why -> assertBool "the file is named" (Text.pack (dir </> "web-1.json") `Text.isInfixOf` why)
        other -> assertFailure (show other)
    failsWith "nothing is deleted" n.down
    replicateM_ 6 (attempt n.up)
    succeeds n.up
    w <- readIORef ref
    assertEqual "one order" 1 (orders w)

orderRefused :: Assertion
orderRefused = withWorld (fresh []){refuses = Just "quota"} $ \dir ref api -> do
    let n = ext (orderedServer silent api (orderOf dir))
    failsWith "nothing was ordered: Scaleway refuses: status 400, \"quota\"" n.up
    assertEqual "no record" False =<< doesFileExist (dir </> "web-1.json")
    modifyIORef' ref (\w -> w{refuses = Nothing, ways = [Fine, Fine, Fine, Offline]})
    failsWith "nothing was ordered: nothing was sent" n.up
    assertEqual "no record" False =<< doesFileExist (dir </> "web-1.json")
    succeeds n.up
    assertEqual "" 1 . orders =<< readIORef ref

orderDoubtful :: Assertion
orderDoubtful = do
    let doubtful what ms before = withWorld (fresh ms) $ \dir ref api -> do
            before dir
            let n = ext (orderedServer silent api (orderOf dir))
            failsWith what n.up
            assertEqual "no order" 0 . orders =<< readIORef ref
    doubtful "without this order's mark" [machine 100 "web" []] (const (pure ()))
    doubtful "without this order's mark" [machine 100 "web" ["salmon-order:web-10"]] (const (pure ()))
    doubtful "2 servers carry the mark" [machine 100 "a" [ourMark], machine 101 "b" [ourMark]] (const (pure ()))
    doubtful "record of another order" [] $ \dir -> writeFile (dir </> "web-1.json") "{\"for\":\"salmon-order:web-1 in zz-1 of somewhere\",\"id\":null}"
    doubtful "is not a record" [] $ \dir -> writeFile (dir </> "web-1.json") ""
    doubtful "is being deleted" [(machine 100 "web" [ourMark]){mStatus = "deleting"}] (const (pure ()))

orderMarkTakenOff :: Assertion
orderMarkTakenOff = withWorld (fresh []) $ \dir ref api -> do
    let n = ext (orderedServer silent api (orderOf dir))
    succeeds n.up
    modifyIORef' ref (\w -> w{machines = [m{mTags = [], mName = "renamed"} | m <- machines w]})
    failsWith "its mark was taken off" n.up
    failsWith "no longer carries its mark" n.down
    -- deleted by hand: not replaced either, until a person says so
    modifyIORef' ref (\w -> w{machines = []})
    failsWith "To order another one" n.up
    assertEqual "" 1 . orders =<< readIORef ref
    removeFile (dir </> "web-1.json")
    succeeds n.up
    assertEqual "" 2 . orders =<< readIORef ref

orderPreflight :: Assertion
orderPreflight = do
    let refused what change = withWorld (fresh []) $ \dir ref api -> do
            failsWith what (ext (orderedServer silent api (change (orderOf dir)))).up
            w <- readIORef ref
            assertEqual "no order" 0 (orders w)
            assertEqual "no record" [] =<< listDirectory dir
        with os d = d{orderFirstInstall = Just os}
    refused "no hourly offer named EM-NONE" $ \d -> d{orderOffer = "EM-NONE"}
    refused "billed apart" (with (osOf paidOs))
    refused "does not run on" $ \d -> with (osOf debian) d{orderBilling = Monthly}
    refused "does not know cloud-init" (with (osOf oldOs){installCloudInit = Just (Reachable "salmon" ["ssh-ed25519 AAAA"])})
    refused "is disabled" (with (osOf ubuntu){installSshKeys = [disabledKey]})
    refused "nobody could log in" (with (osOf ubuntu){installSshKeys = []})
    refused "lowercase letters" $ \d -> d{orderKey = "Web 1"}

-- | The one answer of this kind on record is a 503, after which a person
-- would have had to look.
orderOfferWithoutCloudInit :: Assertion
orderOfferWithoutCloudInit = withWorld (fresh []){offerTags = ["install-system-v2"]} $ \dir ref api -> do
    let with doc = (orderOf dir){orderFirstInstall = Just (osOf ubuntu){installCloudInit = doc}}
    failsWith "EM-TEST takes no cloud-init document in aa-test-1" (ext (orderedServer silent api (with (Just (Reachable "salmon" ["ssh-ed25519 AAAA"]))))).up
    assertEqual "no order" [] . sent =<< readIORef ref
    assertEqual "no record" [] =<< listDirectory dir
    succeeds (ext (orderedServer silent api (with Nothing))).up
    assertEqual "" 1 . orders =<< readIORef ref

propOfferCloudInit :: Property
propOfferCloudInit = withMaxSuccess 1000 $
    forAll (sublistOf ["new", "install-system-v2", "cloud-init", "riscv"]) $ \tags ->
        forAll arbitrary $ \withDocument ->
            ioProperty . withWorld (fresh []){offerTags = tags} $ \dir ref api -> do
                let doc = if withDocument then Just (Reachable "salmon" ["ssh-ed25519 AAAA"]) else Nothing
                    d = (orderOf dir){orderFirstInstall = Just (osOf ubuntu){installCloudInit = doc}}
                    taken = not withDocument || "cloud-init" `elem` tags
                result <- attempt (ext (orderedServer silent api d)).up
                w <- readIORef ref
                left <- listDirectory dir
                pure . classify taken "taken" $
                    conjoin
                        [ either (const False) (const True) result === taken
                        , orders w === (if taken then 1 else 0)
                        , left === ["web-1.json" | taken]
                        ]

orderWithoutDirectory :: Assertion
orderWithoutDirectory = withWorld (fresh []) $ \dir ref api -> do
    failsWith "is not there" (ext (orderedServer silent api (orderOf (dir </> "absent")))).up
    assertEqual "" 0 . orders =<< readIORef ref

orderSlow :: Assertion
orderSlow = withWorld (fresh []){stays = True} $ \dir ref api -> do
    let n = ext (orderedServer silent api (orderOf dir))
    failsWith "still busy (ordered)" n.up
    assertEqual "" Unknown =<< n.check
    modifyIORef' ref (\w -> w{stays = False})
    succeeds n.up
    assertEqual "" 1 . orders =<< readIORef ref

orderDrift :: Assertion
orderDrift = withWorld (fresh [(machine 100 "web" [ourMark]){mOffer = (monthlyOfferId, offerName)}]) $ \dir ref api -> do
    (reports, result) <- collecting (\r -> (ext (orderedServer r api (orderOf dir))).check)
    assertEqual "" (Success, [LeftAlone (ident 100) ["billed monthly"]]) (result, reports)
    modifyIORef' ref (\w -> w{machines = [m{mOffer = (offerId, "EM-OTHER")} | m <- machines w]})
    failsWith "not a EM-TEST" (ext (orderedServer silent api (orderOf dir))).up
    assertEqual "" 0 . orders =<< readIORef ref

-- | Mostly fine, so that histories get somewhere.
genWay :: Gen Way
genWay = frequency [(6, pure Fine), (4, elements [minBound .. maxBound])]

data Step = Up | Check | Down deriving (Eq, Show)

genPasses :: [Step] -> Gen [(Step, [Way])]
genPasses steps = do
    n <- choose (1, 8)
    vectorOf n ((,) <$> elements steps <*> (choose (0, 12) >>= \k -> vectorOf k genWay))

-- | The record of a file, that a process may also die around.
dying :: IORef World -> Records -> Records
dying ref r = r{recordClaim = around . recordClaim r, recordSettle = around . recordSettle r, recordClear = around (recordClear r)}
  where
    around act = do
        way <- nextWay ref
        when (way == DiesBefore) (throwIO Crash)
        act
        when (way == DiesAfter) (throwIO Crash)

runHistory :: (Records -> Records) -> FilePath -> IORef World -> Api -> [(Step, [Way])] -> IO [World]
runHistory change dir ref api passes = forM passes $ \(step, w) -> do
    modifyIORef' ref (\x -> x{ways = w})
    let base = serverOrder silent api (orderOf dir)
        order = base{orderRecords = change (dying ref base.orderRecords)}
        goods = serverGoods api project zone
    void . attempt $ case step of
        Up -> void (ensureOrdered goods order)
        Check -> void (standing goods order)
        Down -> void (ensureDeleted noWait goods order)
    readIORef ref

propOrdersOnce :: Property
propOrdersOnce = withMaxSuccess 1000 $
    forAll (genPasses [Up, Up, Up, Check]) $ \passes ->
        forAll (choose (0, 9)) $ \lag ->
            forAll (elements ["web", "by-hand"]) $ \name ->
                ioProperty . withWorld (fresh [machine 100 name ["prod"]]){behind = lag} $ \dir ref api -> do
                    worlds <- runHistory id dir ref api passes
                    let w = last worlds
                    pure . counterexample (show (sent w)) $
                        classify (orders w == 1) "ordered" $
                            orders w <= 1 && deletes w == 0 && machine 100 name ["prod"] `elem` [m{mHidden = 0} | m <- machines w]

propForgetfulOrdersTwice :: Property
propForgetfulOrdersTwice = once . ioProperty $ do
    found <- newIORef False
    forM_ [1 .. 300 :: Int] $ \_ -> do
        passes <- generate (genPasses [Up])
        withWorld (fresh []){behind = 9} $ \dir ref api -> do
            worlds <- runHistory (const forgetful) dir ref api passes
            when (orders (last worlds) > 1) (writeIORef found True)
    readIORef found
  where
    forgetful = Records "nowhere" (pure (Right Nothing)) (const (pure ())) (const (pure ())) (pure ())

propUpDown :: Property
propUpDown = withMaxSuccess 1000 $
    forAll (genPasses [Up, Up, Down, Check]) $ \passes ->
        forAll (choose (0, 4)) $ \lag ->
            ioProperty . withWorld (fresh [machine 100 "by-hand" ["prod"], machine 101 "other" ["salmon-order:web-10"]]){behind = lag} $ \dir ref api -> do
                worlds <- runHistory id dir ref api passes
                let w = last worlds
                    ours x = length [() | m <- machines x, ourMark `elem` mTags m]
                pure . counterexample (show (reverse (sent w))) $
                    classify (deletes w > 0) "deleted" $
                        conjoin
                            [ counterexample "two at a time" (all ((<= 1) . ours) worlds)
                            , counterexample "another's was deleted" (null [() | SentDelete i <- sent w, i `elem` [ident 100, ident 101]])
                            , counterexample "another's is gone" (length [() | m <- machines w, mId m `elem` [ident 100, ident 101]] == 2)
                            ]

-------------------------------------------------------------------------------
-- Deleting

deleteOwn :: Assertion
deleteOwn = withWorld (fresh [machine 100 "by-hand" []]) $ \dir ref api -> do
    let n = ext (orderedServer silent api (orderOf dir))
    succeeds n.up
    succeeds n.down
    w <- readIORef ref
    assertEqual "" [SentDelete (ident 1001)] [x | x@(SentDelete _) <- sent w]
    assertEqual "the other one stays" [ident 100] (map mId (machines w))
    assertEqual "no record" [] =<< listDirectory dir
    succeeds n.down
    assertEqual "nothing more" 1 . deletes =<< readIORef ref

deleteNotOthers :: Assertion
deleteNotOthers = forM_ ["web", "by-hand"] $ \name -> withWorld (fresh [machine 100 name ["prod"]]) $ \dir ref api -> do
    succeeds (ext (orderedServer silent api (orderOf dir))).down
    assertEqual "" 0 . deletes =<< readIORef ref

-- | Marked in the list, and not any more when it is read by itself.
deleteUnmarked :: Assertion
deleteUnmarked = withWorld (fresh []) $ \dir ref api -> do
    let goods = (serverGoods api project zone){goodsList = pure (Answered [listed])}
        listed = head [s | Just s <- [parsedMachine (machine 100 "web" [ourMark])]]
    modifyIORef' ref (\w -> w{machines = [machine 100 "web" []]})
    failsWith "does not carry this order's mark" (ensureDeleted noWait goods (serverOrder silent api (orderOf dir)))
    assertEqual "" 0 . deletes =<< readIORef ref

parsedMachine :: Machine -> Maybe Server
parsedMachine m = case parsed "a server" parseServer (Answered (rendered m)) of
    Answered s -> Just s
    _ -> Nothing

deleteHeld :: Assertion
deleteHeld = do
    let held what m before = withWorld (fresh [m]) $ \dir ref api -> do
            before dir
            failsWith what (ext (orderedServer silent api (orderOf dir))).down
            assertEqual "" 0 . deletes =<< readIORef ref
        ours = machine 100 "web" [ourMark]
    held "is protected" ours{mProtected = True} (const (pure ()))
    held "commitment" ours{mCommitment = object ["period" .= ("one_year" :: Text)]} (const (pure ()))
    held "scheduled" ours{mLeaving = True} (const (pure ()))
    held "says that" ours $ \dir -> writeFile (dir </> "web-1.json") (Text.unpack ("{\"for\":\"" <> ourMark <> " in aa-test-1 of " <> project.projectId <> "\",\"id\":\"" <> ident 7 <> "\"}"))

deleteStays :: Assertion
deleteStays = withWorld (fresh [machine 100 "web" [ourMark]]){stays = True} $ \dir ref api -> do
    let n = ext (orderedServer silent api (orderOf dir))
    failsWith "is still there" n.down
    failsWith "is still there" n.down
    assertEqual "asked once" 1 . deletes =<< readIORef ref
    modifyIORef' ref (\w -> w{stays = False})
    succeeds n.down

-------------------------------------------------------------------------------
-- Installing

installPermission :: Assertion
installPermission = do
    let refused what m erase = withWorld (fresh [m]) $ \dir ref api -> do
            let n = ext (installedServer silent api (installOf dir ubuntu erase))
            failsWith what n.up
            n.check >>= \c -> case c of
                Failure _ -> pure ()
                other -> assertFailure (show other)
            assertEqual "nothing sent" [] . sent =<< readIORef ref
        bare = machine 100 "by-hand" []
        failed = (installedMachine ubuntu){mInstall = Just (ubuntu, "web", [sshKey], "error")}
    refused "nothing in the declaration allows" bare Nothing
    refused "nothing in the declaration allows" (installedMachine debian) Nothing
    refused "is for the server" bare (Just (Erase (ServerId (ident 7)) NoListedOs))
    refused "not what the declaration allows" (installedMachine debian) (on100 NoListedOs)
    refused "not what the declaration allows" (installedMachine debian) (on100 (ListedOs (Os oldOs)))
    refused "not what the declaration allows" (installedMachine debian) (on100 (ListedOs (Os ubuntu)))
    refused "not what the declaration allows" (installedMachine debian) (on100 UnlistedOs)
    refused "whose install failed" failed Nothing
    refused "is locked" bare{mStatus = "locked"} (on100 NoListedOs)
    refused "is stopped" bare{mStatus = "stopped"} (on100 NoListedOs)
    refused "another Project" bare{mProject = otherProject.projectId} (on100 NoListedOs)
    let allowed m erase = withWorld (fresh [m]) $ \dir ref api -> do
            let n = ext (installedServer silent api (installOf dir ubuntu erase))
            assertEqual "" (Failure "not installed") =<< n.check
            succeeds n.up
            assertEqual "" Success =<< n.check
            succeeds n.up
            assertEqual "" [SentInstall (ident 100) ubuntu] . sent =<< readIORef ref
    allowed bare (on100 NoListedOs)
    allowed (installedMachine debian) (on100 (ListedOs (Os debian)))
    allowed failed (on100 (ListedOs (Os ubuntu)))

installSpent :: Assertion
installSpent = withWorld (fresh [installedMachine debian]) $ \dir ref api -> do
    let n = ext (installedServer silent api (installOf dir ubuntu (on100 (ListedOs (Os debian)))))
    succeeds n.up
    -- somebody puts the old system back by hand
    modifyIORef' ref (\w -> w{machines = [installedMachine debian]})
    failsWith "was sent once already" n.up
    assertEqual "" 1 . installs =<< readIORef ref
    -- another install after that one has its own turn
    let next = ext (installedServer silent api (installOf dir oldOs (on100 (ListedOs (Os debian)))))
    succeeds next.up
    assertEqual "" 2 . installs =<< readIORef ref

installUnlisted :: Assertion
installUnlisted = forM_ [(machine 100 "x" []){mPing = "ping_status_up"}, (machine 100 "x" []){mBoot = "rescue"}] $ \m ->
    withWorld (fresh [m]) $ \dir ref api -> do
        failsWith "something that answers" (ext (installedServer silent api (installOf dir ubuntu (on100 NoListedOs)))).up
        assertEqual "" 0 . installs =<< readIORef ref
        void (attempt (ext (installedServer silent api (installOf dir ubuntu (on100 UnlistedOs)))).up)
        assertEqual "" 1 . installs =<< readIORef ref

installPreflight :: Assertion
installPreflight = do
    let refused what change = withWorld (fresh [machine 100 "x" []]) $ \dir ref api -> do
            let d = installOf dir ubuntu (on100 NoListedOs)
            failsWith what (ext (installedServer silent api d{installWhat = change d.installWhat})).up
            assertEqual "" [] . sent =<< readIORef ref
            assertEqual "no record" [] =<< listDirectory dir
    refused "there is no such thing" $ \w -> w{installOs = Os (ident 999)}
    refused "is disabled" $ \w -> w{installSshKeys = [disabledKey]}
    refused "there is no such thing" $ \w -> w{installSshKeys = [ident 33]}
    refused "does not let one choose the user" $ \w -> w{installUser = Just "salmon"}
    refused "cannot be read" $ \w -> w{installCloudInit = Just (Document "/nonexistent/user-data")}
    refused "does not know cloud-init" $ \w -> w{installOs = Os oldOs, installCloudInit = Just (Reachable "salmon" ["ssh-ed25519 AAAA"])}

installCloudInitFirst :: Assertion
installCloudInitFirst = do
    withWorld (fresh [machine 100 "x" []]) $ \dir ref api -> do
        writeFile (dir </> "user-data") "#cloud-config\nruncmd: [hello]\n"
        let d = installOf dir ubuntu (on100 NoListedOs)
        succeeds (ext (installedServer silent api d{installWhat = d.installWhat{installCloudInit = Just (Document (dir </> "user-data"))}})).up
        assertEqual "" [SentPatch (ident 100), SentInstall (ident 100) ubuntu] . reverse . sent =<< readIORef ref
    withWorld (fresh [(machine 100 "x" []){mUserData = String "aGVsbG8="}]) $ \dir ref api -> do
        failsWith "does not know of" (ext (installedServer silent api (installOf dir ubuntu (on100 NoListedOs)))).up
        assertEqual "" [] . sent =<< readIORef ref

installChanged :: Assertion
installChanged = withWorld (fresh [(installedMachine ubuntu){mUserData = String "aGVsbG8="}]) $ \dir ref api -> do
    let d = installOf dir ubuntu (on100 (ListedOs (Os ubuntu)))
        w' = (osOf ubuntu){installHostname = "other", installSshKeys = [disabledKey], installCloudInit = Just (Reachable "salmon" ["ssh-ed25519 AAAA"])}
    (reports, ()) <- collecting $ \r -> do
        let n = ext (installedServer r api d{installWhat = w'})
        assertEqual "" Success =<< n.check
        n.up
    assertEqual "three things, twice" [3, 3] [length xs | LeftAlone _ xs <- reports]
    assertEqual "" [] . sent =<< readIORef ref

propInstallsOnce :: Property
propInstallsOnce = withMaxSuccess 1000 $
    forAll (genPasses [Up, Up, Up, Check]) $ \passes ->
        forAll (elements [Nothing, Just debian, Just ubuntu, Just oldOs]) $ \before ->
            forAll (elements [NoListedOs, ListedOs (Os debian), UnlistedOs]) $ \discard ->
                forAll arbitrary $ \withDocument ->
                    ioProperty . withWorld (fresh [maybe (machine 100 "x" []) installedMachine before, installedMachine debian `named` 101]) $ \dir ref api -> do
                        let d = installOf dir ubuntu (on100 discard)
                            what = d.installWhat{installCloudInit = if withDocument then Just (Reachable "salmon" ["ssh-ed25519 AAAA"]) else Nothing}
                            n = ext (installedServer silent api d{installWhat = what})
                        forM_ passes $ \(step, ws) -> do
                            modifyIORef' ref (\w -> w{ways = ws})
                            attempt (if step == Up then n.up else void n.check)
                        w <- readIORef ref
                        let allowed = maybe NoListedOs (ListedOs . Os) before == discard
                        pure . counterexample (show (reverse (sent w))) $
                            classify (installs w == 1) "installed" $
                                conjoin
                                    [ counterexample "installs" (installs w <= (if allowed then 1 else 0))
                                    , [() | SentInstall i _ <- sent w, i /= ident 100] === []
                                    , [m | m <- machines w, mId m == ident 101] === [installedMachine debian `named` 101]
                                    , counterexample "ordered or deleted" (orders w + deletes w == 0)
                                    ]
  where
    named m n = m{mId = ident n}

propNothingReinstalls :: Property
propNothingReinstalls =
    forAll (listOf1 (elements ['a' .. 'z'])) $ \host ->
        forAll (sublistOf [sshKey, disabledKey]) $ \keys ->
            forAll (elements [Nothing, Just (Reachable "salmon" ["ssh-ed25519 AAAA"]), Just (Document "/nonexistent")]) $ \doc ->
                forAll (elements [NoListedOs, UnlistedOs, ListedOs (Os ubuntu), ListedOs (Os debian)]) $ \discard ->
                    ioProperty . withWorld (fresh [installedMachine ubuntu]) $ \dir ref api -> do
                        let d = installOf dir ubuntu (on100 discard)
                            what = (osOf ubuntu){installHostname = Text.pack host, installSshKeys = keys, installCloudInit = doc}
                            n = ext (installedServer silent api d{installWhat = what})
                        void (attempt n.check)
                        void (attempt n.up)
                        w <- readIORef ref
                        pure (sent w === [])

propMayInstall :: Property
propMayInstall = withMaxSuccess 1000 $
    forAll genMachine $ \m ->
        forAll genErase $ \erase ->
            forAll (elements [Right Nothing, Left "unreadable", Right (Just (installRecord base)), Right (Just (Record "installing another" Nothing)), Right (Just (Record "installing another" (Just "x")))]) $ \record ->
                case parsedMachine m of
                    Nothing -> counterexample "not parsed" False
                    Just s ->
                        let verdict = judgeInstall base{installErase = erase} record Nothing s
                            onDisk = case mInstall m of
                                Just (o, _, _, _) -> ListedOs (Os o)
                                Nothing | mPing m == "ping_status_up" || mBoot m == "rescue" -> UnlistedOs
                                Nothing -> NoListedOs
                            finished = maybe True (\(_, _, _, st) -> st `elem` ["completed", "error"]) (mInstall m)
                            permitted = erase == Just (Erase (ServerId (mId m)) onDisk)
                            unspent = record `elem` [Right Nothing, Right (Just (Record "installing another" (Just "x")))]
                         in classify (verdict == MayInstall) "may install" $
                                (verdict /= MayInstall) || (mStatus m == "ready" && not (mLeaving m) && finished && permitted && unspent)
  where
    base = installOf "/nowhere" ubuntu Nothing
    genErase = frequency [(1, pure Nothing), (6, fmap Just (Erase . ServerId <$> elements [ident 100, ident 100, ident 7] <*> genDiscard))]
    genDiscard = elements [NoListedOs, UnlistedOs, ListedOs (Os debian), ListedOs (Os ubuntu)]
    genMachine = do
        status <- frequency [(5, pure "ready"), (1, elements ["stopped", "deleting", "ordered", "resetting", "new-status"])]
        inst <- frequency [(1, pure Nothing), (2, fmap Just ((,,,) <$> elements [debian, ubuntu] <*> pure "web" <*> pure [sshKey] <*> elements ["completed", "completed", "error", "installing", "unknown"]))]
        ping <- elements ["ping_status_up", "ping_status_down", "ping_status_unknown"]
        boot <- frequency [(4, pure "normal"), (1, pure "rescue")]
        leaving <- frequency [(5, pure False), (1, pure True)]
        pure (machine 100 "x" []){mStatus = status, mInstall = inst, mPing = ping, mBoot = boot, mLeaving = leaving}

-------------------------------------------------------------------------------
-- A server that is there

existing :: Text
existing = ident 100

existingCheck :: Assertion
existingCheck = do
    let checked m ways' = withWorld (fresh m){ways = ways'} $ \_ _ api -> (ext (server silent api noWait (ServerRef project zone (ServerId existing)))).check
        is expected m = checked [m] [] >>= \c -> assertEqual (show (mStatus m, mInstall m)) expected (kind c)
        bare = machine 100 "x" []
    is "success" bare
    is "success" (installedMachine ubuntu)
    forM_ ["ordered", "delivering", "starting", "stopping", "resetting", "migrating", "unknown", "something-new"] $ \s -> is "unknown" bare{mStatus = s}
    forM_ ["to_install", "installing", "unknown"] $ \s -> is "unknown" bare{mInstall = Just (ubuntu, "", [], s)}
    forM_ ["stopped", "error", "locked", "out_of_stock", "deleting"] $ \s -> is "failure" bare{mStatus = s}
    is "failure" bare{mBoot = "rescue"}
    is "failure" bare{mProject = otherProject.projectId}
    assertEqual "gone" "failure" . kind =<< checked [] []
    forM_ [LostAnswer, LostRequest, Offline, Fails] $ \w -> assertEqual (show w) "unknown" . kind =<< checked [bare] [w]
  where
    kind :: CheckResult -> String
    kind c = case c of
        Success -> "success"
        Unknown -> "unknown"
        Failure _ -> "failure"
        _ -> "other"

existingAddress :: Assertion
existingAddress = withWorld (fresh [machine 100 "web" [ourMark]]) $ \dir ref api -> do
    let r = ServerRef project zone (ServerId existing)
    assertEqual "" (Just "192.0.2.10") =<< serverAddress api r
    assertEqual "" (Just "192.0.2.10") =<< orderedServerAddress api (orderOf dir)
    modifyIORef' ref (\w -> w{ways = [LostAnswer]})
    failsWith "no clear answer" (serverAddress api r)
    -- ordered, and not delivered: it has none yet
    modifyIORef' ref (\w -> w{machines = [m{mStatus = "ordered"} | m <- machines w]})
    assertEqual "" Nothing =<< orderedServerAddress api (orderOf dir)
    modifyIORef' ref (\w -> w{machines = []})
    assertEqual "" Nothing =<< serverAddress api r
    assertEqual "" Nothing =<< orderedServerAddress api (orderOf dir)

existingUp :: Assertion
existingUp = withWorld (fresh [(machine 100 "x" []){mStatus = "ordered"}]) $ \_ ref api -> do
    let n = ext (server silent api noWait (ServerRef project zone (ServerId existing)))
    succeeds n.up
    succeeds n.down
    modifyIORef' ref (\w -> w{machines = []})
    failsWith "there is no such thing" n.up
    assertEqual "" [] . sent =<< readIORef ref

-------------------------------------------------------------------------------
-- The client

theKey :: ByteString.ByteString
theKey = "11111111-aaaa-4bbb-8ccc-222222222222"

withKey :: (FilePath -> IO a) -> IO a
withKey act = withSystemTempDirectory "salmon-scaleway-key" $ \dir -> do
    ByteString.writeFile (dir </> "key") (theKey <> "\n")
    act (dir </> "key")

at :: Int -> Text
at port = "http://127.0.0.1:" <> Text.pack (show port)

clientSends :: Assertion
clientSends = withKey $ \key -> do
    seen <- newIORef []
    let app req respond = do
            body <- Wai.strictRequestBody req
            modifyIORef' seen ((Wai.requestMethod req, Wai.rawPathInfo req, Wai.rawQueryString req, lookup "X-Auth-Token" (Wai.requestHeaders req), body) :)
            -- quotes all it was given, as a bad day would have it
            respond (Wai.responseLBS HTTP.status400 [("Content-Type", "application/json")] (Aeson.encode (object ["message" .= ("bad token " <> Text.decodeUtf8 theKey)])))
    Warp.testWithApplication (pure app) $ \port -> do
        let api = scalewayAt (at port) key
        a <- api.apiSend (call GET ["servers", "a b/c"]){callQuery = [("project_id", "x&y")]}
        b <- api.apiSend (call POST ["servers"]){callBody = Just (object ["a" .= True])}
        assertEqual "" [Refused "status 400", Refused "status 400"] [a, b]
        got <- readIORef seen
        assertEqual "" [("GET", "/servers/a%20b%2Fc", "?project_id=x%26y", Just theKey, ""), ("POST", "/servers", "", Just theKey, "{\"a\":true}")] (reverse got)

-- | A server that takes the request and hangs up: one request, one arrival.
clientSendsOnce :: Assertion
clientSendsOnce = withKey $ \key -> do
    arrivals <- newIORef (0 :: Int)
    bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \s -> do
        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
        Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
        Socket.listen s 5
        port <- Socket.socketPort s
        let serve n = do
                (c, _) <- Socket.accept s
                Socket.withFdSocket c Socket.setCloseOnExecIfNeeded
                void (Socket.recv c 65536)
                modifyIORef' arrivals (+ 1)
                -- the first is answered, and its connection could be kept
                when (n == (0 :: Int)) $ Socket.sendAll c "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n{}"
                -- a request on the kept connection counts, and is hung up on
                when (n == 0) $ do
                    more <- Socket.recv c 65536
                    when (not (ByteString.null more)) (modifyIORef' arrivals (+ 1))
                Socket.close c
                serve (n + 1)
        t <- forkIO (serve 0)
        (`finally` killThread t) $ do
            let api = scalewayAt (at (fromIntegral port)) key
            first <- api.apiSend (call GET ["servers"])
            assertEqual "" (Answered (object [])) first
            r <- api.apiSend (call POST ["servers"]){callBody = Just (object [])}
            assertEqual "" (Unclear "the exchange with the API broke off") r
            assertEqual "" 2 =<< readIORef arrivals

clientNotSent :: Assertion
clientNotSent = withKey $ \key -> do
    port <- bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \s -> do
        Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
        Socket.socketPort s
    r <- (scalewayAt (at (fromIntegral port)) key).apiSend (call POST ["servers"])
    assertEqual "" (NotSent "cannot connect to the API") r

clientRefusesItself :: Assertion
clientRefusesItself = withSystemTempDirectory "salmon-scaleway-key" $ \dir -> do
    let file = dir </> "key"
        ask base = (scalewayAt base file).apiSend (call GET ["servers"])
    r <- ask "http://127.0.0.1:1"
    assertBool (show r) (case r of NotSent why -> "cannot be read" `Text.isInfixOf` why; _ -> False)
    forM_ ["", "SCW_SECRET_KEY = s3cret", "s3cret\r\nX-Other: 1"] $ \content -> do
        ByteString.writeFile file content
        x <- ask "http://127.0.0.1:1"
        assertBool (show x) (case x of NotSent why -> "does not hold a secret key" `Text.isInfixOf` why && not ("s3cret" `Text.isInfixOf` why); _ -> False)
    ByteString.writeFile file theKey
    y <- ask "http://192.0.2.10"
    assertEqual "" (NotSent "the API's address is not https://") y

clientStatuses :: Assertion
clientStatuses = do
    let is what code body = assertEqual (show (code, body)) what (kind (interpret [] code body))
    is "answered" 200 "{}"
    is "answered" 204 ""
    is "unclear" 200 "<html>"
    is "missing" 404 "{\"message\":\"Not Found\"}"
    is "missing" 404 "{\"type\":\"not_found\",\"resource\":\"server\"}"
    is "unclear" 404 "<html>not found</html>"
    is "unclear" 404 "{}"
    is "refused" 400 "{\"message\":\"Server is not delivered\"}"
    is "refused" 403 "{\"type\":\"permissions_denied\",\"message\":\"x\"}"
    is "refused" 409 "{\"type\":\"out_of_stock\"}"
    is "unclear" 409 "{\"message\":\"conflict\"}"
    is "unclear" 408 "{\"message\":\"timeout\"}"
    is "unclear" 400 "bad gateway"
    -- on record, and a refusal; not to be told from an accident
    is "unclear" 503 "{\"message\":\"cloud-init is not supported on this offer\"}"
    is "unclear" 500 "{\"type\":\"not_found\"}"
    is "unclear" 302 ""
  where
    kind a = case a of
        Answered _ -> "answered" :: String
        Missing -> "missing"
        Refused _ -> "refused"
        NotSent _ -> "not sent"
        Unclear _ -> "unclear"

propWithheld :: Property
propWithheld =
    forAll (elements [400, 401, 403, 404, 409, 422, 429, 500, 503]) $ \code ->
        forAll (vectorOf 12 (elements ['a' .. 'z'])) $ \secret ->
            forAll arbitrary $ \(before, after) ->
                let s = Text.pack secret
                    body = LByteString.toStrict (Aeson.encode (object ["message" .= (Text.pack before <> s <> Text.pack after), "type" .= s]))
                    shown = whyNot (interpret [s] code body)
                 in counterexample (show shown) (not (s `Text.isInfixOf` shown))

propPages :: Property
propPages =
    forAll (choose (0, 30)) $ \n ->
        forAll (choose (1, 12)) $ \size ->
            forAll (elements [0, 0, 1]) $ \wrong ->
                forAll arbitrary $ \twice -> ioProperty $ do
                    asked <- newIORef (0 :: Int)
                    let items = map (ident . (+ 100)) [1 .. n]
                        all' = if twice && n > 1 then take (n - 1) items <> take 1 items else items
                        api = Api "" $ \c -> do
                            modifyIORef' asked (+ 1)
                            let page = maybe 1 (read . Text.unpack) (lookup "page" c.callQuery) :: Int
                            pure (Answered (object ["total_count" .= (n + wrong), "xs" .= take size (drop ((page - 1) * size) all')]))
                    r <- listAll api (call GET ["xs"]) "xs" (Aeson.withText "x" pure) id
                    pure $
                        if wrong == 0 && nub all' == all'
                            then r === Answered all'
                            else counterexample (show r) (case r of Unclear _ -> True; _ -> False)

-------------------------------------------------------------------------------
-- Cloud-init and declarations

cloudInitRenders :: Assertion
cloudInitRenders = do
    let Right bytes = CloudInit.renderReachable "salmon" ["ssh-ed25519 AAAA it's: me"]
        (first, rest) = C8.break (== '\n') bytes
    assertEqual "" "#cloud-config" first
    case Aeson.decodeStrict rest of
        Just (Object o) | Just (Array us) <- KeyMap.lookup "users" o, [String "default", Object u] <- toList us -> do
            assertEqual "" (Just (String "salmon")) (KeyMap.lookup "name" u)
            assertEqual "" (Just (Aeson.toJSON ["ssh-ed25519 AAAA it's: me" :: Text])) (KeyMap.lookup "ssh_authorized_keys" u)
        _ -> assertFailure (show rest)

propCloudInitRefuses :: Property
propCloudInitRefuses =
    forAll (elements ["-----BEGIN OPENSSH PRIVATE KEY-----", "ssh-ed25519", "ssh-ed25519 AAAA\nrunchmd: x", ""]) $ \key ->
        forAll (elements ["salmon", "Salmon", "a b", "", "-x", "a:"]) $ \user ->
            case (CloudInit.renderReachable user [key], CloudInit.renderReachable user ["ssh-ed25519 AAAA"]) of
                (Left why, good) -> not (Text.length key > 11 && key `Text.isInfixOf` why) && (either (const False) (const True) good == (user == "salmon"))
                _ -> False

cloudInitLength :: Assertion
cloudInitLength = withSystemTempDirectory "salmon-scaleway-ci" $ \dir -> do
    let file = dir </> "user-data"
        size n = ByteString.writeFile file (C8.replicate n 'x') >> CloudInit.document (Document file)
    assertBool "" . either (const False) (const True) =<< size CloudInit.maxBytes
    assertBool "" . either ("longer" `Text.isInfixOf`) (const False) =<< size (CloudInit.maxBytes + 1)
    assertBool "" . either ("empty" `Text.isInfixOf`) (const False) =<< size 0

badIds :: Assertion
badIds = withWorld (fresh [machine 100 "x" []]) $ \dir ref api -> do
    forM_ ["", "..", ident 100 <> "/install", "web"] $ \i -> do
        let r = ServerRef project zone (ServerId i)
        failsWith "is not an id" (ext (server silent api noWait r)).up
        failsWith "is not an id" (ext (installedServer silent api (installOf dir ubuntu (on100 NoListedOs)){installServer = r})).up
    failsWith "the zone is not" (ext (orderedServer silent api (orderOf dir){orderZone = Zone "a/../b"})).down
    assertEqual "nothing was asked" 0 . length . calls =<< readIORef ref

notesSay :: Assertion
notesSay = withWorld (fresh []) $ \dir _ api -> do
    writeFile (dir </> "user-data") "do-not-show-me"
    let order b = ext (orderedServer silent api (orderOf dir){orderBilling = b, orderFirstInstall = Just (osOf ubuntu){installCloudInit = Just (Document (dir </> "user-data"))}})
        said :: Extension -> Text
        said n = Text.unlines (n.help : n.notes)
        install = ext (installedServer silent api (installOf dir ubuntu (on100 (ListedOs (Os debian)))))
    forM_ ["ORDERS", "billed by the hour", "down DELETES", ourMark, "must hold no secret", Text.pack (dir </> "user-data")] $ \t ->
        assertBool (Text.unpack t) (t `Text.isInfixOf` said (order Hourly))
    assertBool "" ("one-time fee" `Text.isInfixOf` said (order Monthly))
    assertBool "" (not ("do-not-show-me" `Text.isInfixOf` said (order Hourly)))
    assertBool "" (("ERASES the disks of " <> ident 100) `Text.isInfixOf` said install)
