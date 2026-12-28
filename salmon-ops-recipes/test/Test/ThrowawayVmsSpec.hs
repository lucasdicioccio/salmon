{-# LANGUAGE OverloadedStrings #-}

{- | Layer 0 for "SreBox.ThrowawayVms": what it declares and renders. No Op is
run; the scripts are tested by @scripts\/remote-build-test.sh@.
-}
module Test.ThrowawayVmsSpec (tests) where

import Data.Aeson (decode, encode)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.QuickCheck (testProperty)

import Salmon.Builtin.Extension
import Salmon.Op.Actions (Act (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (silent)
import SreBox.ThrowawayVms

host :: VmHost
host = defaultVmHost "builder" (Scripts "run it\n" "answer it\n")

-- | Any declaration that can be applied.
newtype Applicable = Applicable VmHost deriving (Show)

instance Arbitrary Applicable where
    arbitrary = Applicable <$> (declared `suchThat` (null . problems))
      where
        declared = do
            machines <- choose (1, 4)
            cpus <- choose (1, 8)
            more <- choose (0, 8)
            memory <- choose (1024, 32768)
            disk <- choose (1024, 32768)
            imageMore <- choose (0, 65536)
            reserve <- choose (1024, 16384)
            minutes <- choose (1, 1000)
            idle <- choose (20, 600)
            resolvers <- listOf1 (publicOctets `suchThat` publicAddress)
            pure
                host
                    { vmh_machines = machines
                    , vmh_cpus = cpus
                    , vmh_all_cpus = cpus + more
                    , vmh_memory_mb = memory
                    , vmh_disk_mb = disk
                    , vmh_image_disk_mb = disk + imageMore
                    , vmh_reserve_mb = reserve
                    , vmh_minutes = minutes
                    , vmh_idle_seconds = idle
                    , vmh_resolvers = resolvers
                    }
        publicOctets = Text.intercalate "." . map (Text.pack . show) <$> vectorOf 4 (choose (0, 255 :: Int))

-- | The value of a @Key=value@ line.
valueOf :: Text -> Text -> [Text]
valueOf key text = [v | l <- Text.lines text, Just v <- [Text.stripPrefix (key <> "=") l]]

megabytes :: Text -> Maybe Int
megabytes t = case valueOf "MemoryMax" t of
    [v] | Just n <- Text.stripSuffix "M" v -> Just (read (Text.unpack n))
    _ -> Nothing

-- | The rules of one chain of the table, trimmed.
chainOf :: Text -> Text -> [Text]
chainOf name text =
    takeWhile (/= "}") . drop 1 . dropWhile (/= "chain " <> name <> " {") $ map Text.strip (Text.lines text)

tests :: TestTree
tests =
    testGroup
        "SreBox.ThrowawayVms"
        [ testCase "the default can be applied, and fits a host of 94 GB with its reserve" $ do
            assertEqual "" [] (problems host)
            assertBool "" (4 * machineMemoryMb host + host.vmh_reserve_mb < 96505)
        , testCase "what cannot be applied, each with its reason" $ do
            let refused why h = assertBool (Text.unpack why <> " not in " <> show (problems h)) (any (why `Text.isInfixOf`) (problems h))
            refused "1 to 4 machines" host{vmh_machines = 5}
            refused "1 to 4 machines" host{vmh_machines = 0}
            refused "not an account's name" host{vmh_caller = "a b"}
            refused "not an account's name" host{vmh_user = "x\"; accept"}
            refused "cannot be the caller's" host{vmh_user = "builder"}
            refused "cannot be the caller's" host{vmh_user = "root"}
            refused "an image needs" host{vmh_machines = 1}
            refused "at least one resolver" host{vmh_resolvers = []}
            refused "not a public IPv4 address" host{vmh_resolvers = ["10.0.0.1"]}
            refused "not a public IPv4 address" host{vmh_resolvers = ["1.1.1.1 } accept"]}
            refused "more processors than all" host{vmh_cpus = 7}
            refused "a script is empty" host{vmh_scripts = Scripts "" "x"}
        , testCase "a refused declaration is one node" $
            assertEqual "" 1 (Map.size (Dag.dagNodes (dagOf host{vmh_machines = 9})))
        , testCase "the socket stands on every file, and nothing collides" $ do
            let dag = dagOf host
                nodes = Dag.dagNodes dag
            mapM_ (\(path, _) -> assertBool path (Map.member (mkRef "file-contents" path) nodes)) (files host)
            assertEqual "" [] (map (\c -> show (Dag.conflictRef c)) (Dag.dagConflicts dag))
        , testCase "the table, whole" $
            assertEqual
                ""
                [ "type filter hook output priority filter - 5; policy accept;"
                , "meta skuid \"salmon-vm\" goto guests"
                ]
                (chainOf "output" (firewall host))
        , testCase "a machine cannot write where images are; the making of one can" $ do
            assertEqual "" [] (valueOf "ReadWritePaths" (machineUnit host RunCommand))
            assertEqual "" ["/var/lib/salmon-vms/images"] (valueOf "ReadWritePaths" (machineUnit host MakeImage))
        , testCase "private, shared, link-local and test addresses are not public" $ do
            mapM_ (\a -> assertBool (Text.unpack a) (not (publicAddress a))) ["10.1.2.3", "172.16.0.1", "172.31.255.255", "192.168.1.1", "127.0.0.53", "169.254.169.254", "100.64.0.1", "224.0.0.1", "255.255.255.255", "0.0.0.0", "1.1.1", "01.1.1.1", ""]
            mapM_ (\a -> assertBool (Text.unpack a) (publicAddress a)) ["1.1.1.1", "9.9.9.9", "172.15.0.1", "172.32.0.1", "100.128.0.1"]
        , testProperty "the machines together, and an image with the rest, stay within the slice" $ \(Applicable h) ->
            let slice = megabytes (sliceUnit h)
                one = megabytes (machineUnit h RunCommand)
                image = megabytes (machineUnit h MakeImage)
             in conjoin
                    [ fmap (* h.vmh_machines) one === slice
                    , counterexample "image beside machines" $
                        fmap (\(o, i) -> i + (h.vmh_machines - imageSlots h) * o) ((,) <$> one <*> image) <= slice
                    ]
        , testProperty "a machine's memory covers its guest and its disk" $ \(Applicable h) ->
            megabytes (machineUnit h RunCommand) > Just (h.vmh_memory_mb + h.vmh_disk_mb)
        , testProperty "the hooked chain touches the machines' account only, whatever is declared" $ \(Applicable h) ->
            drop 1 (chainOf "output" (firewall h)) === ["meta skuid \"" <> h.vmh_user <> "\" goto guests"]
        , testProperty "a guest is refused by default, and refused the private before anything is accepted" $ \(Applicable h) ->
            let rules = chainOf "guests" (firewall h)
                (before, accepting) = break ("accept" `Text.isSuffixOf`) rules
             in conjoin
                    [ last rules === "counter reject"
                    , length accepting === 3
                    , counterexample (show before) (all (\r -> any (r `Text.isInfixOf`) before) (refusedRanges <> ["fib daddr type != unicast", "nfproto != ipv4"]))
                    ]
        , testProperty "every setting is one word or one quoted list" $ \(Applicable h) ->
            conjoin
                [ counterexample (show l) (Text.all (`notElem` ("$`;&|<>\\'" :: String)) v && not (Text.null name))
                | l <- drop 1 (Text.lines (settings h))
                , let (name, v) = Text.breakOn "=" l
                ]
        , testProperty "a declaration survives JSON" $ \(Applicable h) -> decode (encode h) === Just h
        ]
  where
    dagOf :: VmHost -> Dag.Dag Extension
    dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps . throwawayVms silent
