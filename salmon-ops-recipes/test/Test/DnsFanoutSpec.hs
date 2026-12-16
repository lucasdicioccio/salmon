{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.DnsFanout": the microdns zone lines and the Cloud DNS
record set of one name fanned out to several load-balancer addresses, their
refusals, and the front-LB derivation. No Op is run, no DNS is queried.
-}
module Test.DnsFanoutSpec (tests) where

import Data.Aeson (decode, encode)
import qualified Data.ByteString as ByteString
import Data.Either (isLeft)
import Data.List (nub, sort)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.IO.Exception (ExitCode (..))
import Test.QuickCheck (Gen, arbitrary, choose, elements, forAll, listOf, listOf1, shuffle, vectorOf, (.&&.), (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import qualified Salmon.Builtin.Nodes.Nginx as Nginx
import SreBox.DnsFanout

zone :: CloudDns.ManagedZone
zone = CloudDns.ManagedZone "example-zone" (Core.Project "my-project") "example.org" "a zone"

two :: Fanout
two = Fanout "app.example.org" ["192.0.2.20", "192.0.2.3"]

nginx :: Nginx.NginxConfig
nginx =
    Nginx.NginxConfig
        { Nginx.nginx_sites_dir = "/etc/nginx/conf.d"
        , Nginx.nginx_vhosts = [Nginx.VHost "app.example.org" 80 Nginx.Http [Nginx.Upstream "10.0.0.1" 8080, Nginx.Upstream "10.0.0.2" 8080]]
        }

front :: FrontLb
front = FrontLb "app.example.org" [LbInstance "lb-a" "192.0.2.3", LbInstance "lb-b" "192.0.2.20"] nginx

genIPv4 :: Gen IPv4
genIPv4 = IPv4 <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary

genLabel :: Gen Text
genLabel = do
    n <- choose (1, 20)
    Text.pack <$> vectorOf n (elements (['a' .. 'z'] <> ['0' .. '9'] <> "-"))

genName :: Gen Text
genName = do
    k <- choose (1, 4)
    ls <- vectorOf k genLabel
    dot <- elements ["", "."]
    pure (Text.intercalate "." (ls <> ["example", "org"]) <> dot)

genFanout :: Gen Fanout
genFanout = Fanout <$> genName <*> (map renderIPv4 <$> listOf1 genIPv4)

-- | The (name, address) of a microdns @A@ line, as microdns's parser splits it.
aLine :: Text -> Maybe (Text, Text)
aLine l = case Text.words l of
    ["A", n, a] -> Just (n, a)
    _ -> Nothing

describeJson :: Int -> [Text] -> ByteString.ByteString
describeJson ttl ds =
    Text.encodeUtf8 $
        "{\"ttl\":" <> Text.pack (show ttl) <> ",\"rrdatas\":[" <> Text.intercalate "," (map (\d -> "\"" <> d <> "\"") ds) <> "]}"

tests :: TestTree
tests =
    testGroup
        "SreBox.DnsFanout"
        [ testGroup
            "zone lines"
            [ testCase "one A line per address, sorted numerically, after a comment" $
                assertEqual
                    ""
                    (Right ["-- salmon fan-out: app.example.org.", "A app.example.org. 192.0.2.3", "A app.example.org. 192.0.2.20"])
                    (zoneLines two)
            , testCase "a repeated address is one line" $
                assertEqual "" (zoneLines two) (zoneLines two{fanout_addresses = fanout_addresses two <> ["192.0.2.3"]})
            , testCase "appended to a zone, after a newline it may lack" $
                assertEqual
                    ""
                    (Right "A @ 198.51.100.1\n-- salmon fan-out: app.example.org.\nA app.example.org. 192.0.2.3\nA app.example.org. 192.0.2.20\n")
                    (zoneWithFanouts [two] "A @ 198.51.100.1")
            , testCase "a wildcard name renders" $
                assertEqual "" (Right ["-- salmon fan-out: *.tun.example.org.", "A *.tun.example.org. 192.0.2.1"]) (zoneLines (Fanout "*.tun.example.org" ["192.0.2.1"]))
            , testCase "no fan-out is the zone as given, byte for byte" $
                assertEqual "" (Right "A @ 1.2.3.4") (zoneWithFanouts [] "A @ 1.2.3.4")
            , testCase "refusals: no address, a bad address, a bad name, one name twice" $ do
                assertEqual "" (Left ["no address for app.example.org."]) (zoneLines two{fanout_addresses = []})
                assertEqual "" (Left ["not an IPv4 address (for app.example.org.): 192.0.2.256"]) (zoneLines two{fanout_addresses = ["192.0.2.256"]})
                assertBool "empty name" (isLeft (zoneLines two{fanout_name = ""}))
                assertBool "space in name" (isLeft (zoneLines two{fanout_name = "app example.org"}))
                assertBool "inner wildcard" (isLeft (zoneLines two{fanout_name = "a.*.example.org"}))
                assertBool "empty label" (isLeft (zoneLines two{fanout_name = "a..example.org"}))
                assertBool "long label" (isLeft (zoneLines two{fanout_name = Text.replicate 64 "a" <> ".example.org"}))
                assertBool "long name" (isLeft (zoneLines two{fanout_name = Text.intercalate "." (replicate 60 "abcd")}))
                assertEqual
                    ""
                    (Left ["two fan-outs for app.example.org."])
                    (zoneWithFanouts [two, two{fanout_name = "APP.example.org."}] "")
            , testCase "the JSON round trip" $
                assertEqual "" (Just two) (decode (encode two))
            , testProperty "order and repeats of the addresses change nothing rendered" $
                forAll genFanout $ \f -> forAll (shuffle (fanout_addresses f <> take 2 (fanout_addresses f))) $ \as ->
                    zoneLines f{fanout_addresses = as} === zoneLines f
            , testProperty "the A lines are exactly the distinct addresses, each under the name" $
                forAll genFanout $ \f -> case zoneLines f of
                    Left ps -> error (show ps)
                    Right ls ->
                        let as = [a | Just (n, a) <- map aLine ls, n == fanoutName f]
                         in (sort (nub (map parseIPv4 as)), length as, length ls)
                                === (sort (nub (map parseIPv4 (fanout_addresses f))), length (nub (map parseIPv4 (fanout_addresses f))), 1 + length as)
            , testProperty "the base zone is a prefix of the result, and no fan-out leaves it unchanged" $
                forAll (Text.pack <$> listOf (elements "A @1.2.3.4\n-")) $ \base ->
                    forAll genFanout $ \f ->
                        (zoneWithFanouts [] base === Right base)
                            .&&. (fmap (Text.isPrefixOf base) (zoneWithFanouts [f] base) === Right True)
            ]
        , testGroup
            "IPv4"
            [ testProperty "render then parse is the identity" $
                forAll genIPv4 $ \ip -> parseIPv4 (renderIPv4 ip) === Just ip
            , testProperty "an octet over 255 is refused" $
                forAll ((,) <$> genIPv4 <*> choose (256, 999 :: Int)) $ \(IPv4 a b c _, n) ->
                    parseIPv4 (renderIPv4 (IPv4 a b c 0) `withLast` Text.pack (show n)) === Nothing
            , testProperty "a leading zero is refused" $
                forAll genIPv4 $ \ip@(IPv4 a _ _ _) ->
                    a /= 0 ==> parseIPv4 ("0" <> renderIPv4 ip) === Nothing
            , testCase "other refusals" $
                mapM_
                    (\t -> assertEqual (Text.unpack t) Nothing (parseIPv4 t))
                    ["", "1.2.3", "1.2.3.4.5", "1.2.3.x", "1.2.3.-4", "1.2.3.+4", "::1", "1.2.3.4/32", "1. 2.3.4"]
            , testCase "ordered numerically, not as text" $
                assertBool "" (parseIPv4 "192.0.2.3" < parseIPv4 "192.0.2.20")
            ]
        , testGroup
            "Cloud DNS"
            [ testCase "one A record set holding every address, canonical" $
                assertEqual
                    ""
                    (Right (CloudDns.RecordSet zone "app.example.org." CloudDns.A 300 ["192.0.2.3", "192.0.2.20"]))
                    (cloudDnsRecordSet zone 300 two)
            , testCase "its check takes the live set in any order as in place" $
                case cloudDnsRecordSet zone 300 two of
                    Left ps -> error (show ps)
                    Right rs -> do
                        assertEqual "" Success (CloudDns.interpretRecordDescribe rs ExitSuccess (describeJson 300 ["192.0.2.20", "192.0.2.3"]))
                        assertBool "one missing" (isFailureResult (CloudDns.interpretRecordDescribe rs ExitSuccess (describeJson 300 ["192.0.2.3"])))
            , testCase "a name outside the zone, or a negative TTL, is refused" $ do
                assertBool "" (isLeft (cloudDnsRecordSet zone 300 two{fanout_name = "app.example.net"}))
                assertBool "" (isLeft (cloudDnsRecordSet zone (-1) two))
            , testProperty "the record data are the zone lines' addresses" $
                forAll genFanout $ \f -> case (cloudDnsRecordSet zone 300 f, zoneLines f) of
                    (Right rs, Right ls) ->
                        (CloudDns.recordName rs, CloudDns.recordData rs) === (fanoutName f, [a | Just (_, a) <- map aLine ls])
                    other -> error (show other)
            , testProperty "order and repeats change neither the record set nor its check" $
                forAll genFanout $ \f -> forAll (shuffle (fanout_addresses f <> fanout_addresses f)) $ \as ->
                    cloudDnsRecordSet zone 300 f{fanout_addresses = as} === cloudDnsRecordSet zone 300 f
            ]
        , testGroup
            "front LB"
            [ testCase "the fan-out lists every instance's address" $ do
                assertEqual "" (Fanout "app.example.org" ["192.0.2.3", "192.0.2.20"]) (frontFanout front)
                assertEqual "" [] (frontProblems front)
            , testCase "every instance runs the one config" $
                assertEqual
                    ""
                    [("lb-a", ["app.example.org.conf"]), ("lb-b", ["app.example.org.conf"])]
                    [(lb_name i, map Nginx.vhostFileName (Nginx.nginx_vhosts c)) | (i, c) <- frontInstances front]
            , testCase "refusals: a repeated label or address, a name no vhost serves" $ do
                assertEqual
                    ""
                    ["two instances named lb-a"]
                    (frontProblems front{front_instances = [LbInstance "lb-a" "192.0.2.3", LbInstance "lb-a" "192.0.2.4"]})
                assertEqual
                    ""
                    ["two instances at 192.0.2.3"]
                    (frontProblems front{front_instances = [LbInstance "lb-a" "192.0.2.3", LbInstance "lb-b" "192.0.2.3"]})
                assertEqual "" ["no vhost serves other.example.org."] (frontProblems front{front_name = "other.example.org"})
            , testCase "the vhost match ignores case and a trailing dot" $
                assertEqual "" [] (frontProblems front{front_name = "App.Example.org."})
            ]
        ]
  where
    withLast t lastOctet = Text.intercalate "." (init (Text.splitOn "." t) <> [lastOctet])
    isFailureResult (Failure _) = True
    isFailureResult _ = False
