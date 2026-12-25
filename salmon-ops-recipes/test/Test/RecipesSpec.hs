{- | "SreBox.Recipes", Layer 0: the format of what a document can declare (read
back, refused with the field's path, nothing private repeated), what it renders,
and the files, in a directory of the test. The nodes on a machine that boots are
@Test.RecipesRemoteSpec@'s, in @salmon-apps@.
-}
module Test.RecipesSpec (tests) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), eitherDecode, encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy.Char8 as LChar8
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.Posix.Files (fileMode, getFileStatus)
import Test.QuickCheck (Gen, choose, chooseInt, counterexample, elements, forAll, ioProperty, listOf, listOf1, oneof, sublistOf, vectorOf, (===), (.&&.))
import qualified Test.QuickCheck as QC
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Podman.Quadlet as Quadlet
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Reporter (silent)

import SreBox.Recipes
import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "Recipes: what a document can declare (Layer 0)"
        [ testGroup "the format" formatTests
        , testGroup "what it renders" renderTests
        , testGroup "files" fileTests
        ]

-------------------------------------------------------------------------------

read_ :: LChar8.ByteString -> Either String Recipes
read_ = eitherDecode

formatTests :: [TestTree]
formatTests =
    [ testProperty "what is written reads back" $ forAll genRecipes $ \r -> read_ (encode r) === Right r .&&. problems r === []
    , testProperty "a field nobody knows is refused, wherever it is, with its path" $ forAll genRecipes $ \r ->
        forAll (elements (placesOf (toJSON r))) $ \(path, put) ->
            case read_ (encode put) of
                Right _ -> counterexample path False
                Left why -> counterexample (path <> "\n" <> why) ((path <> ".zz") `isInfixOf` why && "no such field" `isInfixOf` why)
    , testCase "a mistake is refused with the path of its field" $
        forM_ mistakes $ \(json, whys) -> case read_ json of
            Right _ -> assertFailure ("accepted: " <> LChar8.unpack json)
            Left why -> forM_ whys $ \w -> assertBool (show w <> " is not in: " <> why) (w `isInfixOf` why)
    , testCase "what looks like a secret is refused, and not repeated" $ do
        forM_ ["{\"services\":[{\"name\":\"a\",\"command\":[\"/a\"],\"env\":{\"DB_PASSWORD\":\"hunter2\"}}]}", "{\"files\":[{\"path\":\"/etc/k\",\"contents\":\"-----BEGIN PRIVATE KEY-----\\nhunter2\\n\"}]}"] $ \json ->
            case read_ json of
                Right _ -> assertFailure "accepted"
                Left why -> assertBool why ("a document is public" `isInfixOf` why && not ("hunter2" `isInfixOf` why))
        assertEqual "secrets" [] (filter (not . looksSecret) ["PASSWORD", "DB_PASSWORD", "PGPASSWORD", "GITHUB_TOKEN", "API_KEY", "aws_secret_access_key", "CLIENT_SECRET"])
        assertEqual "not secrets" [] (filter looksSecret ["PORT", "DB_PASSWORD_FILE", "PUBLIC_KEY", "KEYCLOAK_URL", "TOKEN_URL", "KEY", "SORT_KEY", ""])
    , testCase "two entries of one document are looked at together" $ do
        let one = noRecipes{recipe_files = [File "/etc/a" "" "0644" Nothing Nothing]}
        assertEqual "" [] (clashes [one])
        assertEqual "" ["the file /etc/a is there twice"] (clashes [one, one])
    , testCase "a value built in Haskell with a mistake in it is one node that fails" $ do
        let bad = noRecipes{recipe_files = [File "relative" "" "0644" Nothing Nothing]}
        nodes <- rendered bad
        assertEqual "" ["recipes-refused"] [s | (s, _, _) <- nodes]
        ok <- UpDown.upTree silent (pure . runIdentity) (recipes silent bad)
        assertBool "it went up" (not ok)
    ]

mistakes :: [(LChar8.ByteString, [String])]
mistakes =
    [ ("{\"files\":[{\"path\":\"/etc/a\",\"contents\":\"\"},{\"path\":\"etc/b\",\"contents\":\"\"}]}", ["$.files[1].path", "absolute path"])
    , ("{\"files\":[{\"path\":\"/etc/../a\",\"contents\":\"\"}]}", ["$.files[0].path"])
    , ("{\"files\":[{\"path\":\"/var/lib/salmon-follow/x/key-1.pub\",\"contents\":\"\"}]}", ["$.files[0].path", "not a document's"])
    , ("{\"files\":[{\"path\":\"/etc/a\"}]}", ["$.files[0]", "contents"])
    , ("{\"files\":[{\"path\":\"/etc/a\",\"contents\":\"\",\"mode\":\"rw\"}]}", ["$.files[0].mode"])
    , ("{\"files\":[{\"path\":\"/etc/a\",\"contents\":\"\",\"mode\":644}]}", ["$.files[0].mode"])
    , ("{\"files\":[{\"path\":\"/etc/a\",\"contents\":\"\"},{\"path\":\"/etc/a\",\"contents\":\"\"}]}", ["/etc/a is there twice"])
    , ("{\"services\":[{\"name\":\"Up\",\"command\":[\"/a\"]}]}", ["$.services[0].name"])
    , ("{\"services\":[{\"name\":\"a\",\"command\":[]}]}", ["$.services[0].command", "is empty"])
    , ("{\"services\":[{\"name\":\"a\",\"command\":[\"python3\"]}]}", ["$.services[0].command", "absolute path"])
    , ("{\"services\":[{\"name\":\"a\",\"command\":[\"/a\",\";\"]}]}", ["$.services[0].command"])
    , ("{\"services\":[{\"name\":\"a\",\"command\":[\"/a\"],\"env\":{\"A B\":\"\"}}]}", ["$.services[0].env['A B']"])
    , ("{\"services\":[{\"name\":\"a\",\"command\":[\"/a\"],\"env\":{\"A\":\"b\\nExecStart=/x\"}}]}", ["$.services[0].env.A", "line break"])
    , ("{\"services\":[{\"name\":\"a\",\"command\":[\"/a\"]}],\"containers\":[{\"name\":\"a\",\"image\":\"x.org/a:1\"}]}", ["the name a is there twice"])
    , ("{\"containers\":[{\"name\":\"a\",\"image\":\"nginx\"}]}", ["$.containers[0].image", "whole image name"])
    , ("{\"containers\":[{\"name\":\"a\",\"image\":\"x.org/a:1\",\"ports\":[{\"host\":0,\"container\":80}]}]}", ["$.containers[0].ports[0].host"])
    , ("{\"containers\":[{\"name\":\"a\",\"image\":\"x.org/a:1\",\"ports\":[{\"host\":80,\"container\":80},{\"host\":80,\"container\":81}]}]}", ["port 80", "twice"])
    , ("{\"containers\":[{\"name\":\"a\",\"image\":\"x.org/a:1\",\"volumes\":[{\"host\":\"data\",\"container\":\"/d\"}]}]}", ["$.containers[0].volumes[0].host"])
    , (webWith "" "[{\"name\":\"a.example.org\",\"port\":8080}]", ["$.web", "a.example.org would be open to everybody"])
    , (webWith signIn "[{\"name\":\"a.example.net\",\"port\":8080}]", ["$.web", "not under its domain example.org"])
    , (webWith signIn "[{\"name\":\"a.example.org\",\"port\":4180}]", ["port of the sign_in"])
    , (webWith signIn "[{\"name\":\"example\",\"port\":80}]", ["$.web.sites[0].name"])
    , (webWith (LChar8.pack (replace "[\"alice\"]" "[]" (LChar8.unpack signIn))) "[]", ["lets nobody in"])
    , (webWith (LChar8.pack (replace "github" "gitlab" (LChar8.unpack signIn))) "[]", ["$.web['sign_in'].provider", "github or google"])
    , ("{\"containers\":[{\"name\":\"a\",\"image\":\"x.org/a:1\",\"ports\":[{\"host\":8080,\"container\":80,\"public\":true}]}]," <> LChar8.drop 1 (webWith signIn "[{\"name\":\"a.example.org\",\"port\":8080}]"), ["around its sign_in"])
    ]
  where
    replace a b = Text.unpack . Text.replace a b . Text.pack

signIn :: LChar8.ByteString
signIn = "\"sign_in\":{\"name\":\"auth.example.org\",\"domain\":\"example.org\",\"provider\":\"github\",\"allow\":[\"alice\"],\"client_id\":\"Iv1.0\",\"client_secret_file\":\"/etc/sso/client\",\"cookie_secret_file\":\"/etc/sso/cookie\"},"

webWith :: LChar8.ByteString -> LChar8.ByteString -> LChar8.ByteString
webWith more sites = "{\"web\":{\"certificate\":\"/etc/tls/c.pem\",\"certificate_key\":\"/etc/tls/k.pem\"," <> more <> "\"sites\":" <> sites <> "}}"

{- | Every object of a declaration but the variables, which have any name, as
its path and the whole with a field @zz@ more in that object.
-}
placesOf :: Value -> [(String, Value)]
placesOf = go "$"
  where
    go path v = case v of
        Object o ->
            (path, Object (KeyMap.insert "zz" (Bool True) o))
                : [ (p, Object (KeyMap.insert k x' o))
                  | (k, x) <- KeyMap.toList o
                  , k /= "env"
                  , (p, x') <- go (path <> spelt (Key.toString k)) x
                  ]
        Array xs -> [(p, toJSON (take i (toList xs) <> [x'] <> drop (i + 1) (toList xs))) | (i, x) <- zip [0 ..] (toList xs), (p, x') <- go (path <> "[" <> show i <> "]") x]
        _ -> []
    -- as aeson writes a path
    spelt k = if '_' `elem` k then "['" <> k <> "']" else '.' : k

-------------------------------------------------------------------------------

word :: Gen Text
word = Text.pack <$> ((:) <$> elements ['a' .. 'z'] <*> (chooseInt (0, 9) >>= \n -> vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9']))))

anyWord :: Gen Text
anyWord = Text.pack <$> listOf1 (elements "abc \"'\\$%;=:/é-") `QC.suchThat` (/= ";")

path_ :: Gen FilePath
path_ = (\a b -> "/srv/" <> Text.unpack a <> "/" <> Text.unpack b) <$> word <*> word

-- | Each a name or port of its own.
genRecipes :: Gen Recipes
genRecipes = do
    nFiles <- chooseInt (0, 3)
    fs <- mapM (\n -> File ("/etc/app/" <> show n) <$> (Text.pack <$> listOf (elements "ab\n\"\\é{")) <*> elements ["0644", "0600", "755"] <*> maybe_ word <*> maybe_ word) [1 .. nFiles]
    nServices <- chooseInt (0, 3)
    ss <-
        mapM
            (\n -> Service (named "s" n) <$> ((:) . Text.pack <$> path_ <*> listOf anyWord) <*> maybe_ word <*> maybe_ path_ <*> env <*> maybe_ path_ <*> listOf path_)
            [1 .. nServices]
    nContainers <- chooseInt (0, 3)
    cs <-
        mapM
            ( \n ->
                Container (named "c" n)
                    <$> elements ["docker.io/library/nginx:1.29", "localhost/x", "r.example.org:5000/a/b@sha256:00"]
                    <*> listOf anyWord
                    <*> (map (\i -> Port (8000 + n * 10 + i)) <$> sublistOf [1 .. 3] >>= mapM (\p -> p <$> choose (1, 65535) <*> pure False))
                    <*> env
                    <*> maybe_ path_
                    <*> listOf (Volume <$> path_ <*> path_ <*> QC.arbitrary)
                    <*> maybe_ path_
                    <*> listOf path_
            )
            [1 .. nContainers]
    Recipes fs ss cs <$> maybe_ web_
  where
    named p n = p <> Text.pack (show (n :: Int))
    maybe_ = QC.liftArbitrary
    env = Map.fromList <$> listOf ((,) <$> (Text.toUpper <$> word) `QC.suchThat` (not . looksSecret) <*> anyWord)
    web_ = do
        behind <- maybe_ $ do
            google <- QC.arbitrary
            (allow, file) <- oneof [(\ws -> (if google then map (<> "@example.org") ws else ws, Nothing)) <$> listOf1 word, (,) [] . Just <$> pure "/srv/allowed"]
            SignIn "auth.example.org" "example.org" (if google then "google" else "github") allow file <$> word <*> pure "/srv/client" <*> pure "/srv/cookie" <*> elements [signInImage, "x.org/proxy:2"] <*> elements [4180, 4181]
        n <- chooseInt (0, 3)
        sites <- mapM (\i -> (\open -> Site (named "w" i <> ".example.org") 8080 (open || behind == Nothing)) <$> QC.arbitrary) [1 .. n]
        pure (Web "/srv/c.pem" "/srv/k.pem" behind sites)

-------------------------------------------------------------------------------

rendered :: Recipes -> IO [(Text, Text, [Text])]
rendered r = do
    dag <- UpDown.expandDag silent (pure . runIdentity) (recipes silent r)
    pure [(a.shorthand, a.extension.help, a.extension.notes) | x <- Dag.dagOrder dag, Just a <- [Dag.representativeOf dag x]]

renderTests :: [TestTree]
renderTests =
    [ testProperty "the same declaration is the same nodes, none against another" $ forAll genRecipes $ \r -> ioProperty $ do
        dag <- UpDown.expandDag silent (pure . runIdentity) (recipes silent r)
        again <- UpDown.expandDag silent (pure . runIdentity) (recipes silent r)
        pure (Dag.dagOrder dag === Dag.dagOrder again)
    , testProperty "what is in a file is in no public text" $ forAll genRecipes $ \r -> ioProperty $ do
        nodes <- rendered r{recipe_files = File "/etc/quiet" "quite-private-words" "0600" Nothing Nothing : recipe_files r}
        pure (not (any (\(s, h, ns) -> "quite-private-words" `Text.isInfixOf` Text.unlines (s : h : ns)) nodes))
    , testCase "a service: an account of its own, words as they are, restarted for the script it names" $ do
        let s = Service "clock" ["/usr/bin/env", "/opt/clock.sh", "100%", "$HOME", "two words"] Nothing Nothing (Map.fromList [("A", "1 \"%h\""), ("B", "$x\\")]) (Just "/etc/clock.env") []
            r = noRecipes{recipe_files = [File "/opt/clock.sh" "#!/bin/sh\n" "0755" Nothing Nothing, File "/opt/other" "" "0644" Nothing Nothing], recipe_services = [s]}
        assertEqual "the unit" serviceGolden (Text.lines (Systemd.render_config (serviceConfig s)))
        assertEqual
            "beside it"
            [ "# written by salmon (SreBox.Recipes); edits are overwritten"
            , "[Service]"
            , "KillMode=control-group"
            , "DynamicUser=yes"
            , "StateDirectory=salmon-app-clock"
            , "Environment=\"A=1 \\\"%%h\\\"\""
            , "Environment=\"B=$x\\\\\""
            , "EnvironmentFile=/etc/clock.env"
            ]
            (Text.lines (serviceDropIn s))
        assertEqual "restarted for" ["/etc/clock.env", "/opt/clock.sh"] (serviceReads r s)
        let asUser = s{service_user = Just "www-data", service_env = Map.empty, service_env_file = Nothing}
        assertEqual "as an account of the machine" ["[Service]", "KillMode=control-group", "Group="] (drop 1 (Text.lines (serviceDropIn asUser)))
    , testCase "a container: on the loopback unless public, its volumes, its own files watched" $ do
        let c =
                Container
                    "wiki"
                    "docker.io/library/nginx:1.29"
                    ["nginx", "-g", "daemon off;"]
                    [Port 8080 80 False, Port 9000 90 True]
                    (Map.fromList [("GREETING", "50% off $now")])
                    (Just "/etc/wiki.env")
                    [Volume "/srv/wiki" "/usr/share/nginx/html" True, Volume "/etc/wiki.conf" "/etc/nginx/conf.d/default.conf" True]
                    Nothing
                    []
            r = noRecipes{recipe_files = [File "/etc/wiki.conf" "" "0644" Nothing Nothing], recipe_containers = [c]}
        assertEqual
            ""
            [ "[Unit]"
            , "Description=container salmon-app-wiki (salmon)"
            , ""
            , "[Container]"
            , "ContainerName=salmon-app-wiki"
            , "Image=docker.io/library/nginx:1.29"
            , "Exec=nginx -g \"daemon off;\""
            , "EnvironmentFile=/etc/wiki.env"
            , "PublishPort=127.0.0.1:8080:80/tcp"
            , "PublishPort=9000:90/tcp"
            , "Volume=/srv/wiki:/usr/share/nginx/html:ro"
            , "Volume=/etc/wiki.conf:/etc/nginx/conf.d/default.conf:ro"
            , "NoNewPrivileges=true"
            , "PodmanArgs=\"--env=GREETING=50%% off $$now\""
            , ""
            , "[Service]"
            , "Restart=on-failure"
            , "TimeoutStartSec=300"
            , ""
            , "[Install]"
            , "WantedBy=multi-user.target"
            ]
            (Text.lines (Quadlet.renderContainer (containerQuadlet r c)))
        assertEqual "watched" ["/etc/wiki.env", "/etc/wiki.conf"] (Quadlet.watchedFiles (containerQuadlet r c))
        nodes <- rendered r
        assertEqual "one directory made, and no file as one" ["creates /srv/wiki unless it is there"] [h | ("podman-quadlet-bind-dir", h, _) <- nodes]
    ]

serviceGolden :: [Text]
serviceGolden =
    [ "[Unit]"
    , "Description=the service clock (from Salmon)"
    , "After=network-online.target"
    , ""
    , ""
    , "[Service]"
    , "Type=simple"
    , "User=salmon-app-clock"
    , "Group=salmon-app-clock"
    , "UMask=0022"
    , "ExecStart=/usr/bin/env /opt/clock.sh 100%% \"$$HOME\" \"two words\""
    , "Restart=on-failure"
    , "KillMode=process"
    , "WorkingDirectory=/var/lib/salmon-app-clock"
    , ""
    , ""
    , "[Install]"
    , "WantedBy=multi-user.target"
    , ""
    ]

-------------------------------------------------------------------------------

fileTests :: [TestTree]
fileTests =
    [ testCase "written, written again, taken back" $ withTempDir $ \dir -> do
        let path = dir </> "etc" </> "a"
            f t = File path t "0600" Nothing Nothing
        up dir (f "one") >>= assertBool "up"
        assertEqual "" "one" =<< Text.readFile path
        mode <- fileMode <$> getFileStatus path
        assertEqual "its mode" 0o600 (mode `mod` 0o1000)
        up dir (f "two") >>= assertBool "again"
        assertEqual "" "two" =<< Text.readFile path
        down dir (f "two") >>= assertBool "down"
        assertBool "still there" . not =<< doesFileExist path
        assertEqual "its claim" [] =<< listDirectory (dir </> "state" </> "files")
    , testCase "one that was there before is not overwritten, and not removed" $ withTempDir $ \dir -> do
        let path = dir </> "etc" </> "a"
            f = File path "mine" "0644" Nothing Nothing
        createDirectoryIfMissing True (dir </> "etc")
        Text.writeFile path "somebody's"
        up dir f >>= assertBool "it was overwritten" . not
        assertEqual "" "somebody's" =<< Text.readFile path
        down dir f >>= assertBool "down"
        assertEqual "" "somebody's" =<< Text.readFile path
        assertBool "claimed" . not =<< doesFileExist (dir </> "state" </> "files" </> "x")
    ]
  where
    up dir = UpDown.upTree silent (pure . runIdentity) . claimedFile (dir </> "state")
    down dir = UpDown.downTree silent (pure . runIdentity) . claimedFile (dir </> "state")
