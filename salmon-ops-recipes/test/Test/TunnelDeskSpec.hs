{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.TunnelDesk" and a session's port in "SreBox.Experiments": the
pure parts (Layer 0). The life of a page, with podman, the user's systemd and
the binary itself, is @Test.DeskSpec@ in @salmon-apps@.
-}
module Test.TunnelDeskSpec (tests) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Either (isLeft, isRight)
import Data.Functor.Identity (runIdentity)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (Gen, Property, arbitrary, chooseInt, conjoin, counterexample, elements, forAll, listOf, listOf1, oneof, property, resize, suchThat, testProperty, vectorOf, (===), (==>))

import Salmon.Builtin.Extension
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Eval (expand)
import Salmon.Reporter (silent)

import SreBox.Experiments
import SreBox.Experiments.Names
import SreBox.TunnelDesk
import SreBox.TunnelJoin (JoinDoc (..))

laptop :: Laptop
laptop =
    Laptop
        { laptop_name = "anna"
        , laptop_domain = "proj.lab.example.org"
        , laptop_join = JoinDoc "192.0.2.1:51820" (Text.replicate 43 "A" <> "=") "10.99.0.2" "10.99.0.0/24" 25 [(8080, 8080)]
        , laptop_gateway_image = "docker.io/library/nginx:1.31.9-alpine"
        , laptop_kit_image = "localhost/salmon-tunnel-kit:1"
        , laptop_state_dir = "/home/anna/state"
        , laptop_quadlet_dir = "/home/anna/quadlets"
        , laptop_systemd_dir = "/home/anna/units"
        , laptop_prefix = "exp"
        , laptop_networks = "10.231.0.0/16"
        }

desk :: Desk
desk = Desk "/run/agents.sock" "/home/anna/laptop.json" 2 4 24

noon :: UTCTime
noon = UTCTime (fromGregorian 2027 1 1) 43200

session1, session2 :: Text
session1 = "4f95227e-0000-4000-8000-000000000001"
session2 = "4f95227e-0000-4000-8000-000000000002"

port1 :: SessionPort
port1 = SessionPort session1 (Text.replicate 64 "a") "/run/user/1000/netns/netns-1" 8000 (addUTCTime 3600 noon)

page :: Text -> SessionPort -> Int -> Experiment
page name = Experiment name SignedIn . FromSession

box1 :: Box
box1 = Box port1.session_container "agents-1" "running" (Map.fromList [("agents-exe.session", session1)]) "pasta" port1.session_network

tests :: TestTree
tests =
    testGroup
        "SreBox.TunnelDesk"
        [ testGroup
            "settings"
            [ testCase "only the socket is asked for; the rest is what was decided" $ do
                assertEqual "" (Right (Desk "/a.sock" "/home/anna/.config/salmon-publish/laptop.json" 2 4 24)) (deskFromFile "/home/anna" "{\"agents_socket\": \"/a.sock\"}")
                forM_ ["{}", "{\"agents_socket\": \"a.sock\"}", "{\"agents_socket\": \"/a\", \"public\": true}", "{\"agents_socket\": \"/a\", \"pages\": 0}", "{\"agents_socket\": \"/a\", \"hours\": 0}"] $ \t ->
                    assertBool (show t) (isLeft (deskFromFile "/home/anna" t))
            , testProperty "a file can lower the limits and never raise them" $
                forAll (chooseInt (-3, 9)) $ \n -> forAll (hoursBetween (-5) 60) $ \h -> forAll (hoursBetween (-5) 60) $ \most ->
                    case deskFromFile "/home/anna" (Aeson.encode (object ["agents_socket" .= ("/a" :: Text), "pages" .= n, "hours" .= h, "most_hours" .= most])) of
                        Right d -> conjoin [property (d.desk_pages `elem` [1, 2]), property (0 < d.desk_hours && d.desk_hours <= d.desk_most_hours && d.desk_most_hours <= 24)]
                        Left _ -> property (not (n `elem` [1, 2] && 0 < h && h <= most && most <= 24))
            ]
        , testGroup
            "a request"
            [ testCase "the words of section 1" $ do
                assertEqual "" (Right (Request 8000 "sales" 14400)) (readRequest desk laptop "8000" "sales" Nothing)
                assertEqual "left empty" (Right (Request 8000 "sales" 14400)) (readRequest desk laptop "8000" "sales" (Just " "))
                assertEqual "" (Right (Request 1 "a-b" 1800)) (readRequest desk laptop " 1 " "a-b" (Just "0.5"))
                assertEqual "" (Right (Request 65535 "a" 86400)) (readRequest desk laptop "65535" "a" (Just "24"))
            , testCase "refused, with a sentence for each thing that is wrong" $ do
                forM_ ["", "0", "65536", "-1", "8000 ", "8e3", "http", "080000", "99999999999999999999", "\1640"] $ \p ->
                    assertEqual (show p) (p == "8000 ") (isRight (readRequest desk laptop p "sales" Nothing))
                forM_ ["0", "-1", "24.01", "25", "1e1", "NaN", "Infinity", ".", "1.2.3", "99999999999999999"] $ \h ->
                    assertBool (show h) (isLeft (readRequest desk laptop "8000" "sales" (Just h)))
                forM_ ["", "-x", "x-", "Sales", "a.b", "a b", "xn--a", "a/b", "a\nb", Text.replicate 60 "a"] $ \n ->
                    assertBool (show n) (isLeft (readRequest desk laptop "8000" n Nothing))
                case readRequest desk laptop "x" "Y" (Just "z") of
                    Left why -> assertEqual (show why) 3 (length (Text.splitOn "; " why))
                    Right q -> assertFailure (show q)
            , testProperty "whatever a model writes: a sentence, or a request within the limits whose page can be declared" $
                forAll hostile $ \p -> forAll (oneof [hostile, goodName]) $ \n -> forAll (oneof [pure Nothing, Just <$> hostile]) $ \h ->
                    case readRequest desk laptop p n h of
                        Left why -> property (not (Text.null why))
                        Right q -> withinLimits q
            , testProperty "any port, good name and hours up to the most are accepted" $
                forAll (chooseInt (1, 65535)) $ \p -> forAll goodName $ \n -> forAll (chooseInt (1, 240)) $ \tenths ->
                    let h = Text.pack (show (fromIntegral tenths / 10 :: Double))
                     in counterexample (show h) $ case readRequest desk laptop (tshow p) n (Just h) of
                            Right q -> conjoin [(q.request_port, q.request_name) === (p, n), withinLimits q, property (abs (q.request_seconds - tenths * 360) <= 1)]
                            Left why -> counterexample (show why) False
            ]
        , testGroup
            "the address"
            [ testProperty "the same for the same session and name, and for no other" $
                forAll key $ \k -> forAll sessionName $ \a -> forAll sessionName $ \b -> forAll goodName $ \n -> forAll goodName $ \m ->
                    (addressName k a n == addressName k b m) === ((a, n) == (b, m))
            , testProperty "another key, another address; the name asked for, and eight letters or digits" $
                forAll key $ \k -> forAll key $ \k' -> forAll sessionName $ \s -> forAll goodName $ \n ->
                    k /= k' ==>
                        let whole = addressName k s n
                         in conjoin
                                [ property (whole /= addressName k' s n)
                                , Text.dropEnd 9 whole === n
                                , property (Text.all (\c -> c `elem` (['a' .. 'z'] <> ['2' .. '9'])) (Text.takeEnd 8 whole))
                                , experimentNameProblems "anna" whole === []
                                ]
            , testCase "pinned: a page keeps its address over an upgrade" $
                assertEqual "" "sales-iywkz4t3" (addressName "key" session1 "sales")
            ]
        , testGroup
            "the limits"
            [ testCase "one per session, two per machine" $ do
                let other = page "b" port1{session_id = session2} 1
                assertEqual "" (Right ()) (admit desk laptop session1 [])
                assertEqual "" (Right ()) (admit desk laptop session1 [other])
                forM_ [[page "a" port1 0], [page "a" port1 0, other]] $ \there ->
                    assertBool "says which page" (either ("https://a-anna.proj.lab.example.org" `Text.isInfixOf`) (const False) (admit desk laptop session1 there))
                assertBool "" (isLeft (admit desk laptop session1 [other, page "c" port1{session_id = "x"} 2]))
                assertBool "the operator's lower limit" (isLeft (admit desk{desk_pages = 1} laptop session1 [other]))
            , testProperty "never more than the limit, whoever asks in whatever order" $
                forAll (chooseInt (1, 2)) $ \most -> forAll (listOf (elements ["a", "b", "c", "d" :: Text])) $ \asking ->
                    let add pages s = either (const pages) (const (page s port1{session_id = s} 0 : pages)) (admit desk{desk_pages = most} laptop s pages)
                        there = foldl add [] asking
                     in conjoin [property (length there <= most), length there === min most (length (nub asking)), nub (map (.exp_name) there) === map (.exp_name) there]
            ]
        , testGroup
            "whose container"
            [ testCase "agents-exe's answer" $ do
                assertEqual "" (Right (Sandbox "agents-1" session1)) (sandboxFromAnswer (answer (object ["backend" .= ("podman" :: Text), "host" .= ("h" :: Text), "name" .= ("agents-1" :: Text)])))
                forM_ [Null, object ["backend" .= ("docker" :: Text), "name" .= ("agents-1" :: Text)], object ["backend" .= ("podman" :: Text), "name" .= ("--all" :: Text)], object ["backend" .= ("podman" :: Text), "name" .= ("" :: Text)], object ["backend" .= ("podman" :: Text), "name" .= ("a b" :: Text)]] $ \i ->
                    assertBool (show i) (isLeft (sandboxFromAnswer (answer i)))
                forM_ ["", "{}", "[]", "null"] $ \t -> assertBool (show t) (isLeft (sandboxFromAnswer t))
            , testCase "podman's: the one of that name, labelled, running, with a network of its own" $ do
                let sandbox = Sandbox "agents-1" session1
                assertEqual "" (Right box1) (boxOf sandbox [box1])
                forM_
                    [ ("none", [])
                    , ("found by its id", [box1{box_name = "other"}])
                    , ("without the label", [box1{box_labels = Map.empty}])
                    , ("another session's", [box1{box_labels = Map.fromList [("agents-exe.session", session2)]}])
                    , ("stopped", [box1{box_status = "exited", box_network = ""}])
                    , ("the machine's network", [box1{box_network_mode = "host"}])
                    , ("no network to join", [box1{box_network = ""}])
                    ]
                    $ \(what, boxes) -> assertBool what (isLeft (boxOf sandbox boxes))
            , testCase "podman's words are read" $ do
                let text = "[{\"Id\":\"abc\",\"Name\":\"agents-1\",\"State\":{\"Status\":\"running\"},\"Config\":{\"Labels\":{\"k\":\"v\"}},\"HostConfig\":{\"NetworkMode\":\"pasta\"},\"NetworkSettings\":{\"SandboxKey\":\"/n\"}}]"
                assertEqual "" (Just [Box "abc" "agents-1" "running" (Map.fromList [("k", "v")]) "pasta" "/n"]) (boxesFromInspect text)
                assertEqual "" (Just []) (boxesFromInspect "[]\n")
                assertEqual "" Nothing (boxesFromInspect "")
            ]
        , testGroup
            "the end of a page"
            [ testCase "each reason" $ do
                let fine = Looked True (Just (Just box1)) (Just (Just box1{box_name = "h"}))
                    at looked = ending noon port1 looked
                assertEqual "" Nothing (at fine)
                assertEqual "over" (Just TimeOver) (ending port1.session_until port1 fine)
                assertEqual "removed" (Just TakenAway) (at fine{looked_ours = False})
                assertEqual "gone" (Just ContainerGone) (at fine{looked_container = Just Nothing})
                assertEqual "its helper" (Just HelperGone) (at fine{looked_helper = Just Nothing})
                assertEqual "its helper ended" (Just HelperGone) (at fine{looked_helper = Just (Just box1{box_status = "exited"})})
                assertEqual "being saved" Nothing (at fine{looked_container = Just (Just box1{box_status = "paused"})})
                forM_ [box1{box_status = "exited"}, box1{box_id = "b"}, box1{box_network = "/run/user/1000/netns/netns-2"}] $ \b ->
                    assertEqual (show b) (Just ContainerGone) (at fine{looked_container = Just (Just b)})
            , testProperty "a podman that does not answer ends nothing before the time, and the time ends everything" $
                forAll (chooseInt (-7200, 7200)) $ \s -> forAll arbitrary $ \ours ->
                    let now = addUTCTime (fromIntegral s) port1.session_until
                     in ending now port1 (Looked ours Nothing Nothing) === (if s >= 0 then Just TimeOver else if ours then Nothing else Just TakenAway)
            , testCase "every end has its own words" $
                assertEqual "" 5 (length (nub (map endingText [minBound .. maxBound])))
            ]
        , testGroup
            "a session's port as an experiment"
            [ testProperty "its record survives the round trip" $
                forAll (chooseInt (1, 65535)) $ \p -> forAll (chooseInt (0, 100000000)) $ \ms ->
                    let e = page "sales-abcdefgh" port1{session_port = p, session_until = addUTCTime (fromIntegral ms / 1000) noon} 3
                     in Aeson.decode (Aeson.encode e) === Just e
            , testCase "one source, not two" $ do
                let whole = Aeson.toJSON (page "a" port1 0)
                    two = case whole of Object o -> Object (KeyMap.insert "local_port" (Number 1) o); v -> v
                assertBool "" (isJust (Aeson.decode (Aeson.encode whole) :: Maybe Experiment))
                assertEqual "" Nothing (Aeson.decode (Aeson.encode two) :: Maybe Experiment)
            , testCase "never without the sign-in, and only for podman's own words" $ do
                assertEqual "" [] (experimentProblems laptop (page "a" port1 0))
                forM_
                    [ (page "a" port1 0){exp_access = Public}
                    , page "a" port1{session_port = 0} 0
                    , page "a" port1{session_container = "agents-1"} 0
                    , page "a" port1{session_id = "a b"} 0
                    , page "a" port1{session_network = ""} 0
                    , page "a" port1{session_network = "/a,b"} 0
                    , page "a" port1{session_network = "host"} 0
                    ]
                    $ \e -> do
                        assertBool (show e) (not (null (experimentProblems laptop e)))
                        assertEqual "one node, nothing applied" ["experiments-refused"] (map (.shorthand) (drawn e))
            , testCase "the helper: the session's network by its path, and nothing else of anything" $ do
                let args = helperArgs laptop (page "a" port1 0) port1 99
                forM_ ["--network=ns:/run/user/1000/netns/netns-1", "--user=0:0", "--cap-drop=all", "--security-opt=no-new-privileges", "--read-only", "--pull=never", "--timeout=99", "--label=salmon.experiment=exp-a"] $ \a ->
                    assertBool (Text.unpack a) (a `elem` args)
                assertEqual "two things of the laptop's" ["--volume=/home/anna/state/helpers/a.conf:/etc/salmon/nginx.conf:ro", "--volume=/home/anna/state/ports/a:/run/page"] (filter ("--volume" `Text.isPrefixOf`) args)
                assertBool "not by the container's name" (not (any ("container:" `Text.isInfixOf`) args))
            , testCase "the gateway reaches it through its socket, and is told no address" $
                assertEqual "" ["        proxy_pass http://unix:/run/ports/a/page.sock;"] (filter ("proxy_pass" `Text.isInfixOf`) (Text.lines (renderRoute laptop (page "a" port1 0))))
            , testProperty "the helper leads to one port of the loopback and listens on no address" $
                forAll (chooseInt (1, 65535)) $ \p ->
                    let ls = Text.lines (renderHelper p)
                     in conjoin [[Text.strip t | t <- ls, "proxy_pass" `Text.isInfixOf` t] === ["proxy_pass 127.0.0.1:" <> tshow p <> ";"], [Text.strip t | t <- ls, "listen " `Text.isInfixOf` t] === ["listen unix:/run/page/page.sock;"]]
            , testCase "its nodes: the record first, then the helper, then the name; no network, no unit" $
                assertEqual "" ["experiment", "experiment-helper", "experiment-route", "experiments-directories", "experiments-file"] (Map.keys (Map.fromList [(n.shorthand, ()) | n <- drawn (page "a" port1 0)]))
            ]
        , testCase "the tool: a service, ready with the address, whose description sends the model to `processes`" $ case describeTool desk of
            Object o -> do
                assertEqual "" (Just (Number 2), Just (String "show")) (KeyMap.lookup "protocol" o, KeyMap.lookup "slug" o)
                assertEqual "" (Just (String "service")) (at' ["process", "mode"] (Object o))
                assertEqual "" (Just (String "https://")) (at' ["process", "ready", "match"] (Object o))
                let said = LC8.unpack (Aeson.encode o)
                forM_ ["`processes`", "tail", "port", "name", "hours"] $ \w -> assertBool w (w `isInfixOf` said)
                forM_ ["public", "session", "token"] $ \w -> assertBool ("no argument called " <> w) (not (("\"name\":\"" <> w) `isInfixOf` said))
            _ -> assertFailure "not an object"
        ]
  where
    answer i = Aeson.encode (object ["record" .= object ["backend" .= ("podman" :: Text), "instance" .= i], "owner_session_id" .= session1, "snapshots" .= ([] :: [Int])])
    drawn e = Map.elems (Dag.dagNodes (Dag.foldDag Dag.sameRepresentative (runIdentity (expand (experimentOp silent laptop e))))) :: [Act Extension]
    at' path v = foldl (\w k -> w >>= \x -> case x of Object o -> KeyMap.lookup k o; _ -> Nothing) (Just v) path

withinLimits :: Request -> Property
withinLimits q =
    conjoin
        [ property (q.request_port >= 1 && q.request_port <= 65535)
        , property (q.request_seconds >= 1 && q.request_seconds <= 86400)
        , experimentProblems laptop (page (addressName "k" session1 q.request_name) port1{session_port = q.request_port} 0) === []
        ]

-- | Steps of a quarter, which a JSON number says exactly.
hoursBetween :: Int -> Int -> Gen Double
hoursBetween a b = (/ 4) . fromIntegral <$> chooseInt (4 * a, 4 * b)

key :: Gen ByteString.ByteString
key = C8.pack <$> vectorOf 20 (elements ['a' .. 'z'])

sessionName :: Gen Text
sessionName = elements [session1, session2, "4f95227e-0000-4000-8000-000000000001/a", "x"]

-- names made so that two different pairs of session and name look alike
goodName :: Gen Text
goodName = (Text.intercalate "-" <$> resize 3 (listOf1 (elements ["a", "ab", "sales", "1", "public", ""]))) `suchThat` (null . experimentNameProblems "anna" . (<> "-aaaaaaaa")) `suchThat` (null . experimentNameProblems "anna")

hostile :: Gen Text
hostile = oneof [Text.pack <$> resize 8 (listOf (elements "0123456789.-eE /;\n$aZ")), tshow <$> chooseInt (-5, 70000), Text.decodeUtf8Lenient . ByteString.pack <$> resize 12 arbitrary]

tshow :: (Show a) => a -> Text
tshow = Text.pack . show
