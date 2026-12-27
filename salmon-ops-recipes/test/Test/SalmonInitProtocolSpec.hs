{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 coverage for "Salmon.Builtin.Nodes.SalmonInit.Protocol": the
shared fixture @rs\/fixtures\/init-protocol.json@ (the Rust PID 1's tests read
the same file), the renderings that must not drift, frames, 'spawnAs', and
QuickCheck round trips. Pure: nothing here opens a socket or talks to a PID 1.
-}
module Test.SalmonInitProtocolSpec (tests) where

import Data.Aeson (Value (..), eitherDecodeFileStrict, encode, fromJSON, object, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Directory (doesFileExist)
import System.IO (hPutStrLn, stderr)
import Test.QuickCheck (Arbitrary (..), Gen, Property, chooseInt, counterexample, elements, forAll, listOf, listOf1, oneof, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Nodes.RunAs (Mechanism (..), RunAs (..))
import Salmon.Builtin.Nodes.SalmonInit.Protocol
import Salmon.Builtin.Nodes.User (Group (..), User (..))

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.SalmonInit.Protocol"
        [ testCase "rs/fixtures/init-protocol.json: every entry decodes and encodes back" sharedFixture
        , testGroup
            "renderings"
            [ testCase "a bare spawn renders only slot and argv" $
                assertEqual
                    "json"
                    (object ["id" .= (1 :: Int), "op" .= ("spawn" :: Text), "slot" .= ("web" :: Text), "argv" .= ["/usr/bin/web" :: Text]])
                    (toJSON (Request 1 (OpSpawn (spawn "web" ["/usr/bin/web"]))))
            , testCase "a query of every slot has no slot field" $
                assertEqual "json" (object ["id" .= (2 :: Int), "op" .= ("query" :: Text)]) (toJSON (Request 2 (OpQuery Nothing)))
            , testCase "a frame is a 4-byte big-endian length and the bytes" $
                assertEqual "bytes" (ByteString.pack [0, 0, 1, 2] <> ByteString.replicate 258 0x20) (encodeFrame (ByteString.replicate 258 0x20))
            , testCase "a deferred answer decodes with both times" $
                assertEqual
                    "message"
                    (Right (MsgReply (Reply (Just 2) (AnswerReport (Deferred 93250 3200)))))
                    (decodeMessage (frame "{\"reply\":2,\"state\":\"deferred\",\"until_ms\":93250,\"in_ms\":3200}"))
            , testCase "an error without an id" $
                assertEqual
                    "message"
                    (Right (MsgReply (Reply Nothing (AnswerError "bad JSON"))))
                    (decodeMessage (frame "{\"reply\":null,\"error\":\"bad JSON\"}"))
            , testCase "an exit by signal is an event" $
                assertEqual
                    "message"
                    (Right (MsgEvent (EventExited "web" 413 (Signaled 9))))
                    (decodeMessage (frame "{\"event\":\"exited\",\"slot\":\"web\",\"pid\":413,\"signaled\":9}"))
            ]
        , testGroup
            "frames"
            [ testCase "a record whose prefix does not match is refused" $ do
                assertBool "a byte past" (isLeft (decodeFrame (encodeFrame "{}" <> " ")))
                assertBool "a byte short" (isLeft (decodeFrame (ByteString.take 5 (encodeFrame "{}"))))
                assertBool "no prefix" (isLeft (decodeFrame "{}"))
                assertBool "too long" (isLeft (decodeFrame (encodeFrame (ByteString.replicate maxFrame 0x20))))
            , testCase "encodeRequest refuses what PID 1 would" $ do
                assertBool "relative argv[0]" (isLeft (encodeRequest (Request 1 (OpSpawn (spawn "web" ["web"])))))
                assertBool "bad slot" (isLeft (encodeRequest (Request 1 (OpSpawn (spawn "Web" ["/bin/web"])))))
                assertBool "group without user" (isLeft (encodeRequest (Request 1 (OpSpawn (spawn "web" ["/bin/web"]){spawn_group = Just (Group "g")}))))
                assertBool "signal 0" (isLeft (encodeRequest (Request 1 (OpSignal "web" 0))))
                assertBool "negative id" (isLeft (encodeRequest (Request (-1) (OpQuery Nothing))))
            , testProperty "a request survives encodeRequest and the Rust-side frame check" propRequestFrame
            ]
        , testGroup
            "spawnAs"
            [ testCase "RunAsSelf names nobody" $
                assertEqual "who" (Nothing, Nothing) (who (spawnAs RunAsSelf withSomeone))
            , testCase "runuser and sudo carry the user only" $ do
                assertEqual "runuser" (Just "postgres", Nothing) (who (spawnAs (RunAsUser ViaRunuser (User "postgres")) bare))
                assertEqual "sudo" (Just "postgres", Nothing) (who (spawnAs (RunAsUser ViaSudo (User "postgres")) withSomeone))
            , testCase "setpriv carries its group" $
                assertEqual "who" (Just "postgres", Just "ssl-cert") (who (spawnAs (RunAsUser (ViaSetpriv (Group "ssl-cert")) (User "postgres")) bare))
            , testProperty "spawnAs touches only user and group" propSpawnAsOnlyIdentity
            ]
        , testGroup
            "round trips"
            [ testProperty "Request" propRequestRoundTrip
            , testProperty "Message" propMessageRoundTrip
            , testProperty "frames" $ \(bytes :: [Int]) ->
                let b = ByteString.pack (fmap fromIntegral bytes)
                 in decodeFrame (encodeFrame b) === Right b
            ]
        ]
  where
    bare = spawn "pg" ["/usr/bin/postgres"]
    withSomeone = bare{spawn_user = Just (User "x"), spawn_group = Just (Group "y")}
    who :: Spawn -> (Maybe Text, Maybe Text)
    who s = ((.userName) <$> s.spawn_user, (.groupName) <$> s.spawn_group)

frame :: LByteString.ByteString -> ByteString.ByteString
frame = encodeFrame . LByteString.toStrict

{- | Each side decodes every entry of the shared file and renders it back:
a change to a wire shape on either side fails here or in
@rs\/salmon-init\/tests\/protocol.rs@ until the file is brought along.
-}
sharedFixture :: IO ()
sharedFixture = do
    let path = "../rs/fixtures/init-protocol.json"
    there <- doesFileExist path
    if not there
        then hPutStrLn stderr "SKIPPED: rs/fixtures/init-protocol.json is not next to the test suite; the comparison needs the source tree"
        else do
            fixture <- either (assertFailure . ("the fixture is not JSON: " <>)) pure =<< eitherDecodeFileStrict path
            let entries k = case fixture of
                    Object o
                        | Just v <- KeyMap.lookup k o
                        , Aeson.Success (a :: [Value]) <- fromJSON v ->
                            pure a
                    _ -> assertFailure ("no array " <> show k)
            reqs <- entries "requests"
            mapM_ (roundTrip (fromJSON :: Value -> Aeson.Result Request)) reqs
            replies <- entries "replies"
            mapM_ (roundTrip (fromJSON :: Value -> Aeson.Result Message)) replies
            events <- entries "events"
            mapM_ (roundTrip (fromJSON :: Value -> Aeson.Result Message)) events
            refused <- entries "refused"
            mapM_
                ( \v -> case fromJSON v :: Aeson.Result Request of
                    Aeson.Success r -> assertFailure ("accepted " <> show v <> " as " <> show r)
                    Aeson.Error _ -> pure ()
                )
                refused
            -- the decoded values mean what the Rust side says they mean
            case fmap fromJSON reqs of
                _ : Aeson.Success r : _ ->
                    assertEqual
                        "the second request"
                        ( Request
                            2
                            ( OpSpawn
                                (spawn "pg" ["/usr/lib/postgresql/17/bin/postgres", "-D", "/var/lib/postgresql/17/main"])
                                    { spawn_env = Just ["LANG=C.UTF-8", "PGTZ=UTC"]
                                    , spawn_cwd = Just "/var/lib/postgresql"
                                    , spawn_user = Just (User "postgres")
                                    , spawn_group = Just (Group "postgres")
                                    , spawn_umask = Just 0o077
                                    }
                            )
                        )
                        r
                other -> assertFailure ("the second request: " <> show (take 2 other))
  where
    roundTrip :: (Aeson.ToJSON a, Show a) => (Value -> Aeson.Result a) -> Value -> IO ()
    roundTrip dec v = case dec v of
        Aeson.Success a -> assertEqual ("re-encoded " <> show a) v (toJSON a)
        Aeson.Error e -> assertFailure ("cannot decode " <> show v <> ": " <> e)

-------------------------------------------------------------------------------
-- generators

genSlot :: Gen Text
genSlot = Text.pack <$> (chooseInt (1, 32) >>= \n -> vectorOf n (elements ("abcz09_-" :: String)))

genText :: Gen Text
genText = Text.pack . filter (/= '\0') <$> listOf arbitrary

genName :: Gen Text
genName = Text.pack . filter (/= '\0') <$> listOf1 (elements "abcdefgh-_.é")

genSpawn :: Gen Spawn
genSpawn = do
    slot <- genSlot
    prog <- ("/" <>) <$> genText
    args <- listOf genText
    env <- oneof [pure Nothing, Just <$> listOf ((\k v -> k <> "=" <> v) <$> genName <*> genText)]
    cwd <- oneof [pure Nothing, Just . ("/" <>) <$> genText]
    user <- oneof [pure Nothing, Just . User <$> genName]
    group <- case user of
        Nothing -> pure Nothing
        Just _ -> oneof [pure Nothing, Just . Group <$> genName]
    umask <- oneof [pure Nothing, Just <$> chooseInt (0, 0o777)]
    pure (Spawn slot (prog : args) env cwd user group umask)

genRequest :: Gen Request
genRequest =
    Request
        <$> chooseInt (0, maxBound)
        <*> oneof
            [ OpSpawn <$> genSpawn
            , OpAttach <$> genSlot
            , OpSignal <$> genSlot <*> chooseInt (1, 64)
            , OpQuery <$> oneof [pure Nothing, Just <$> genSlot]
            , OpShutdown <$> elements [minBound ..]
            ]

genReport :: Gen SlotReport
genReport =
    oneof
        [ Running <$> chooseInt (2, maxBound)
        , Deferred <$> (fromIntegral <$> chooseInt (0, maxBound)) <*> (fromIntegral <$> chooseInt (0, maxBound))
        , pure Idle
        ]

genMessage :: Gen Message
genMessage =
    oneof
        [ fmap MsgReply $
            Reply
                <$> oneof [pure Nothing, Just <$> chooseInt (0, maxBound)]
                <*> oneof
                    [ AnswerStarted <$> chooseInt (2, maxBound)
                    , AnswerReport <$> genReport
                    , AnswerSignalled <$> chooseInt (2, maxBound)
                    , pure AnswerWithdrawn
                    , AnswerSlots <$> listOf ((,) <$> genSlot <*> genReport)
                    , pure AnswerShuttingDown
                    , AnswerError <$> genText
                    ]
        , fmap MsgEvent $
            oneof
                [ EventStarted <$> genSlot <*> chooseInt (2, maxBound)
                , EventSpawnFailed <$> genSlot <*> genText
                , EventExited
                    <$> genSlot
                    <*> chooseInt (2, maxBound)
                    <*> oneof [Exited <$> chooseInt (0, 255), Signaled <$> chooseInt (1, 64), WaitStatus <$> arbitrary]
                ]
        ]

propRequestRoundTrip :: Property
propRequestRoundTrip = forAll genRequest $ \r ->
    Aeson.eitherDecode (encode r) === Right r

propMessageRoundTrip :: Property
propMessageRoundTrip = forAll genMessage $ \m ->
    decodeMessage (frame (encode m)) === Right m

propRequestFrame :: Property
propRequestFrame = forAll genRequest $ \r ->
    case encodeRequest r of
        Left e -> counterexample (Text.unpack e) ((ByteString.length (LByteString.toStrict (encode r)) + 4 > maxFrame) === True)
        Right rec -> (decodeFrame rec >>= either (Left . Text.pack) Right . Aeson.eitherDecodeStrict) === Right r

propSpawnAsOnlyIdentity :: Property
propSpawnAsOnlyIdentity = forAll genSpawn $ \s -> forAll genRunAs $ \r ->
    let s' = spawnAs r s
     in s'{spawn_user = s.spawn_user, spawn_group = s.spawn_group} === s
  where
    genRunAs =
        oneof
            [ pure RunAsSelf
            , RunAsUser <$> oneof [pure ViaSudo, pure ViaRunuser, ViaSetpriv . Group <$> genName] <*> (User <$> genName)
            ]
