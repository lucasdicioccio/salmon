{- | Layer 0 coverage of a @salmon-control-plane@ declaration's addresses read
from Terraform ("ControlPlane.Terraform", "ControlPlane"'s @loadSeedWith@).
The outputs documents are fixtures written here in the shape
@terraform output -json@ prints; no @terraform@ is run.
-}
module Test.ControlPlaneTerraformSpec (tests) where

import Data.Aeson (Value (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as Text
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.QuickCheck (Gen, choose, counterexample, elements, forAll, listOf1, sublistOf, (.&&.), (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import ControlPlane (loadSeed, loadSeedWith)
import ControlPlane.Gen (gen)
import ControlPlane.Seed
import ControlPlane.Terraform
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified SreBox.PostgresPair as Pair
import SreBox.TerraformState (Outputs, OutputsHandle (..), TerraformSource (..), capturedOutputs, parseOutputs, renaming)

import Test.ControlPlaneSpec (genSeed, planOf, seed0)

tests :: TestTree
tests =
    testGroup
        "ControlPlane terraform addresses"
        [ testGroup "filling" fillTests
        , testGroup "refusals" refusalTests
        , testGroup "loading a declaration" loadTests
        , testGroup "properties" propertyTests
        ]

-------------------------------------------------------------------------------

fillTests :: [TestTree]
fillTests =
    [ testCase "left-out addresses are read; the plan is the hand-typed one's" $ do
        let decl = stripped seedT
        case fillFromOutputs outs0 tf0 decl of
            Left errs -> assertFailure (show errs)
            Right v -> do
                assertEqual "" (Aeson.Success seedT) (Aeson.fromJSON v)
                assertEqual "" (Right (planOf seed0)) (gen self0 seedT)
    , testCase "a written address wins, and its output is not looked at" $
        assertEqual "" (Right (Aeson.toJSON seedT)) (fillAddresses (const (Left "asked")) tf0.tf_addresses (Aeson.toJSON seedT))
    , testCase "a null address is left out" $ do
        let decl = setAt ["cp_pair", "pair_a", "member_host"] Null (Aeson.toJSON seedT)
        assertEqual "" (Right (Aeson.toJSON seedT)) (fillFromOutputs outs0 tf0 decl)
    , testCase "an optional field is filled too (member_ssh_host)" $ do
        let b = AddressBinding (MemberMachine Pair.B) "member_ssh_host" "member_b_public" Nothing
            outs = outputsOf [("member_b_public", False, String "198.51.100.2")]
        case fillAddresses (outputAddress outs) [b] (Aeson.toJSON seed0) >>= decodeSeed of
            Left errs -> assertFailure (show errs)
            Right s -> assertEqual "" (Just "198.51.100.2") s.cp_pair.pair_b.member_ssh_host
    , testCase "a bouncer's address for the apps, with no entry yet: one is added" $ do
        let b = AddressBinding (BouncerMachine "bouncer-b") "ba_for_apps" "bouncer_b_internal" Nothing
            outs = outputsOf [("bouncer_b_internal", False, String "10.128.0.4")]
        case fillAddresses (outputAddress outs) [b] (Aeson.toJSON seed0) >>= decodeSeed of
            Left errs -> assertFailure (show errs)
            Right s ->
                assertEqual
                    ""
                    (seed0.cp_bouncer_addresses <> [BouncerAddress "bouncer-b" Nothing (Just "10.128.0.4")])
                    s.cp_bouncer_addresses
    , testCase "both of a new bouncer entry's addresses land in one entry" $ do
        let bs =
                [ AddressBinding (BouncerMachine "bouncer-b") "ba_for_members" "m" Nothing
                , AddressBinding (BouncerMachine "bouncer-b") "ba_for_apps" "a" Nothing
                ]
            outs = outputsOf [("m", False, String "10.128.0.40"), ("a", False, String "10.128.0.41")]
        case fillAddresses (outputAddress outs) bs (Aeson.toJSON seed0) >>= decodeSeed of
            Left errs -> assertFailure (show errs)
            Right s -> assertEqual "" [BouncerAddress "bouncer-b" (Just "10.128.0.40") (Just "10.128.0.41")] (drop 1 s.cp_bouncer_addresses)
    , testCase "an element of a list output" $ do
        let b = AddressBinding (BoxMachine "lb2") "box_address" "lb_ips" (Just 1)
            outs = outputsOf [("lb_ips", False, Aeson.toJSON ["203.0.113.9" :: Text, "203.0.113.10"])]
        case fillAddresses (outputAddress outs) [b] (strip [["cp_lb", "lb_boxes", "1", "box_address"]] (Aeson.toJSON seed0)) >>= decodeSeed of
            Left errs -> assertFailure (show errs)
            Right s -> assertEqual "" ["203.0.113.2", "203.0.113.10"] (map (.box_address) s.cp_lb.lb_boxes)
    , testCase "the handle's names: salmon's name asked under Terraform's" $ do
        let b = AddressBinding (MemberMachine Pair.A) "member_host" "machine_ab_0_ip" Nothing
            outs = outputsWith (renaming [("machine_ab_0_ip", "db_primary_private_ip")] (capturedOutputs "tf.json")) [("db_primary_private_ip", False, String "10.0.0.1")]
        assertEqual "" (Right (Aeson.toJSON seed0)) (fillAddresses (outputAddress outs) [b] (strip [["cp_pair", "pair_a", "member_host"]] (Aeson.toJSON seed0)))
    , testCase "bindings read back as written" $ do
        assertEqual "" (Just tf0) (Aeson.decode (Aeson.encode tf0))
        assertEqual "" (Just seedT) (Aeson.decode (Aeson.encode seedT))
    , testCase "the documented binding shapes parse" $
        assertEqual
            ""
            ( Right
                [ AddressBinding (MemberMachine Pair.A) "member_host" "machine_ab_0_ip" Nothing
                , AddressBinding (BouncerMachine "bouncer-a") "bouncer_ssh_host" "bouncer_ips" (Just 0)
                , AddressBinding (InstanceMachine "internal-tool" "a0") "inst_ssh_host" "tool_a0_ip" Nothing
                , AddressBinding (BoxMachine "lb1") "box_address" "lb1_public_ip" Nothing
                ]
            )
            ( Aeson.eitherDecode
                "[{\"member\": \"A\", \"field\": \"member_host\", \"output\": \"machine_ab_0_ip\"},\
                \ {\"bouncer\": \"bouncer-a\", \"field\": \"bouncer_ssh_host\", \"output\": \"bouncer_ips\", \"index\": 0},\
                \ {\"app\": \"internal-tool\", \"instance\": \"a0\", \"field\": \"inst_ssh_host\", \"output\": \"tool_a0_ip\"},\
                \ {\"lb_box\": \"lb1\", \"field\": \"box_address\", \"output\": \"lb1_public_ip\"}]" ::
                Either String [AddressBinding]
            )
    , testCase "a binding naming two machines, or none, does not parse" $ do
        assertBool "two" (isLeft (Aeson.eitherDecode "{\"member\": \"A\", \"lb_box\": \"lb1\", \"field\": \"box_address\", \"output\": \"x\"}" :: Either String AddressBinding))
        assertBool "none" (isLeft (Aeson.eitherDecode "{\"field\": \"box_address\", \"output\": \"x\"}" :: Either String AddressBinding))
        assertBool "instance without app" (isLeft (Aeson.eitherDecode "{\"instance\": \"a0\", \"field\": \"inst_ssh_host\", \"output\": \"x\"}" :: Either String AddressBinding))
    ]

refusalTests :: [TestTree]
refusalTests =
    [ refuses "a missing output" ["member A's member_host", "no output \"nope\""] $
        AddressBinding (MemberMachine Pair.A) "member_host" "nope" Nothing
    , refuses "a sensitive output" ["member A's member_host", "\"secret_ip\" is sensitive"] $
        AddressBinding (MemberMachine Pair.A) "member_host" "secret_ip" Nothing
    , refuses "an output that is not a string" ["member A's member_host", "\"port\" does not have the expected type"] $
        AddressBinding (MemberMachine Pair.A) "member_host" "port" Nothing
    , refuses "an index out of range" ["\"lb_ips\" has 2 elements, no index 2"] $
        AddressBinding (BoxMachine "lb1") "box_address" "lb_ips" (Just 2)
    , refuses "an index into a string" ["\"lb_ip\" does not have the expected type"] $
        AddressBinding (BoxMachine "lb1") "box_address" "lb_ip" (Just 0)
    , refuses "an empty address" ["output \"blank\" is empty"] $
        AddressBinding (BoxMachine "lb1") "box_address" "blank" Nothing
    , refuses "a bouncer that is not the pair's" ["no bouncer_name \"bouncer-z\" in cp_pair.pair_bouncers"] $
        AddressBinding (BouncerMachine "bouncer-z") "ba_for_apps" "lb_ip" Nothing
    , refuses "an instance that is not declared" ["no inst_label \"zz\" in \"internal-tool\"'s app_instances"] $
        AddressBinding (InstanceMachine "internal-tool" "zz") "inst_ssh_host" "lb_ip" Nothing
    , refuses "an application that is not declared" ["no app_name \"ghost\" in cp_apps"] $
        AddressBinding (InstanceMachine "ghost" "a0") "inst_ssh_host" "lb_ip" Nothing
    , refuses "a box that is not declared" ["no box_label \"lb9\" in cp_lb.lb_boxes"] $
        AddressBinding (BoxMachine "lb9") "box_ssh_host" "lb_ip" Nothing
    , refuses "a field that cannot be bound" ["member A's member_port cannot be bound"] $
        AddressBinding (MemberMachine Pair.A) "member_port" "lb_ip" Nothing
    , refuses "a negative index" ["has a negative index"] $
        AddressBinding (BoxMachine "lb1") "box_address" "lb_ips" (Just (-1))
    , testCase "a field bound twice" $
        assertRefused ["load balancer \"lb1\"'s box_address is bound twice"] $
            fillFromOutputs fixtureOutputs (TerraformAddresses handle0 [AddressBinding (BoxMachine "lb1") "box_address" "lb_ip" Nothing, AddressBinding (BoxMachine "lb1") "box_address" "lb_ips" (Just 0)]) declLb1
    , testCase "every refusal is reported, not the first" $
        case fillFromOutputs fixtureOutputs (TerraformAddresses handle0 [AddressBinding (MemberMachine Pair.A) "member_host" "nope" Nothing, AddressBinding (BoxMachine "lb1") "box_address" "blank" Nothing]) declLb1 of
            Left errs -> assertEqual (show errs) 2 (length errs)
            Right _ -> assertFailure "filled"
    , testCase "no refusal shows a sensitive output's value" $
        case fillFromOutputs fixtureOutputs (TerraformAddresses handle0 [AddressBinding (MemberMachine Pair.A) "member_host" "secret_ip" Nothing, AddressBinding (MemberMachine Pair.B) "member_host" "secret_ip" (Just 0)]) declLb1 of
            Left errs -> assertBool (show errs) (not (any ("10.99.99.99" `Text.isInfixOf`) errs))
            Right _ -> assertFailure "filled"
    ]
  where
    -- every bound field of these is left out, so that the output is asked for
    declLb1 = strip [["cp_pair", "pair_a", "member_host"], ["cp_pair", "pair_b", "member_host"], ["cp_lb", "lb_boxes", "0", "box_address"], ["cp_lb", "lb_boxes", "0", "box_ssh_host"], ["cp_apps", "0", "app_instances", "0", "inst_ssh_host"]] (Aeson.toJSON seed0)
    refuses name needles b = testCase name $ assertRefused needles (fillFromOutputs fixtureOutputs (TerraformAddresses handle0 [b]) declLb1)
    assertRefused needles r = case r of
        Right _ -> assertFailure "filled"
        Left errs -> assertBool (show errs) (all (\n -> any (n `Text.isInfixOf`) errs) needles)

loadTests :: [TestTree]
loadTests =
    [ testCase "a declaration without cp_terraform loads as it did" $
        withSystemTempDirectory "salmon-cp-tf" $ \dir -> do
            LByteString.writeFile (dir </> "d.json") (Aeson.encode (dropKey "cp_terraform" (Aeson.toJSON seed0)))
            r <- loadSeed (dir </> "d.json")
            assertEqual "" (Right seed0) r
    , testCase "a relative captured file is read from the declaration's directory" $
        withSystemTempDirectory "salmon-cp-tf" $ \dir -> do
            LByteString.writeFile (dir </> "d.json") (Aeson.encode (stripped seedT))
            LByteString.writeFile (dir </> "tf-outputs.json") (outputsDocument doc0)
            r <- loadSeed (dir </> "d.json")
            case r of
                Left why -> assertFailure why
                Right s -> do
                    assertEqual "" seedT{cp_terraform = Just tf0{tf_outputs = handle0{handleSource = CapturedOutputs (dir </> "tf-outputs.json")}}} s
                    assertEqual "" (Right (planOf seed0)) (gen self0 s)
    , testCase "--terraform-outputs reads another file in place of the declared one" $
        withSystemTempDirectory "salmon-cp-tf" $ \dir -> do
            LByteString.writeFile (dir </> "d.json") (Aeson.encode (stripped seedT))
            LByteString.writeFile (dir </> "other.json") (outputsDocument doc0)
            r <- loadSeedWith (Just (dir </> "other.json")) (dir </> "d.json")
            assertEqual "" (Right (planOf seed0)) (either (Left . Text.pack) (either (Left . Text.unlines) Right . gen self0) r)
    , testCase "a missing captured file is refused, naming it" $
        withSystemTempDirectory "salmon-cp-tf" $ \dir -> do
            LByteString.writeFile (dir </> "d.json") (Aeson.encode (stripped seedT))
            r <- loadSeed (dir </> "d.json")
            case r of
                Left why -> assertBool why ("tf-outputs.json: cannot read the file" `Text.isInfixOf` Text.pack why)
                Right _ -> assertFailure "loaded"
    , testCase "a relative live_workdir is the declaration's directory, and a failed run is refused naming it" $
        withSystemTempDirectory "salmon-cp-tf" $ \dir -> do
            let live = tf0{tf_outputs = handle0{handleSource = LiveWorkdir "infra" (Just "prod")}}
            LByteString.writeFile (dir </> "d.json") (Aeson.encode (stripped seedT{cp_terraform = Just live}))
            -- no such root: whether or not a terraform is on PATH, reading fails
            r <- loadSeed (dir </> "d.json")
            case r of
                Left why -> assertBool why (("terraform outputs of the root in " <> Text.pack (dir </> "infra") <> " (workspace \"prod\"): cannot read") `Text.isPrefixOf` Text.pack why)
                Right _ -> assertFailure "loaded"
    , testCase "--terraform-outputs without a cp_terraform is refused" $
        withSystemTempDirectory "salmon-cp-tf" $ \dir -> do
            LByteString.writeFile (dir </> "d.json") (Aeson.encode seed0)
            LByteString.writeFile (dir </> "other.json") (outputsDocument doc0)
            r <- loadSeedWith (Just (dir </> "other.json")) (dir </> "d.json")
            assertBool "refused" (isLeft r)
    ]

-------------------------------------------------------------------------------

propertyTests :: [TestTree]
propertyTests =
    [ testProperty "left-out addresses read from Terraform give the hand-typed seed and plan" $
        forAll genSeed $ \seed ->
            forAll (genBound seed) $ \(tf, outs, leftOut) ->
                let seedT' = seed{cp_terraform = Just tf}
                    decl = strip leftOut (Aeson.toJSON seedT')
                 in counterexample (show leftOut) $
                        (fillFromOutputs outs tf decl >>= decodeSeed) === Right seedT'
                            .&&. (fmap (const ()) (gen self0 seedT') === Right ())
                            .&&. (gen self0 seedT' === gen self0 seed)
    , testProperty "with every address written, filling changes nothing and reads nothing" $
        forAll genSeed $ \seed ->
            forAll (genBound seed) $ \(tf, _, _) ->
                let decl = Aeson.toJSON seed{cp_terraform = Just tf}
                 in fillAddresses (const (Left "asked")) tf.tf_addresses decl === Right decl
    , testProperty "filling is idempotent" $
        forAll genSeed $ \seed ->
            forAll (genBound seed) $ \(tf, outs, leftOut) ->
                let decl = strip leftOut (Aeson.toJSON seed{cp_terraform = Just tf})
                 in (fillFromOutputs outs tf decl >>= fillFromOutputs outs tf) === fillFromOutputs outs tf decl
    , testProperty "a declaration without cp_terraform reads as the seed it was" $
        forAll genSeed $ \seed ->
            Aeson.fromJSON (dropKey "cp_terraform" (Aeson.toJSON seed)) === Aeson.Success seed
    , testProperty "bindings read back as written" $
        forAll genSeed $ \seed ->
            forAll (genBound seed) $ \(tf, _, _) -> Aeson.decode (Aeson.encode tf) === Just tf
    , testProperty "no refusal shows a sensitive output's value" $
        forAll (listOf1 (elements ['a' .. 'z'])) $ \secret ->
            forAll (elements [Nothing, Just 0]) $ \ix ->
                let value = Text.pack ("s3cret-" <> secret)
                    outs = outputsOf [("db_ip", True, maybe (String value) (const (Aeson.toJSON [value])) ix)]
                    b = AddressBinding (MemberMachine Pair.A) "member_host" "db_ip" ix
                 in case fillAddresses (outputAddress outs) [b] (strip [["cp_pair", "pair_a", "member_host"]] (Aeson.toJSON seed0)) of
                        Left errs -> counterexample (show errs) (not (any (value `Text.isInfixOf`) errs))
                        Right _ -> counterexample "filled from a sensitive output" False
    ]

{- | Bindings over a random subset of a seed's written addresses, an outputs
document holding their values (some renamed by the handle, some as an
element of a list), and the paths of the ones to leave out.
-}
genBound :: ControlPlaneSeed -> Gen (TerraformAddresses, Outputs, [[Text]])
genBound seed = do
    chosen <- sublistOf (addressesOf seed)
    picks <- traverse pick (zip [0 :: Int ..] chosen)
    let bindings = [b | (b, _, _, _) <- picks]
        renames = [r | (_, Just r, _, _) <- picks]
        entries = concat [e | (_, _, e, _) <- picks]
        leftOut = [p | (_, _, _, Just p) <- picks]
        h = renaming renames (capturedOutputs "tf-outputs.json")
    pure (TerraformAddresses h bindings, outputsWith h entries, leftOut)
  where
    pick (n, (machine, field, path, value)) = do
        let asked = Text.pack ("out_" <> show n)
        renamed <- elements [False, True]
        let tfName = if renamed then "tf_" <> asked else asked
        asList <- elements [False, True]
        ix <- choose (0, 2)
        leave <- elements [False, True, True]
        let (entry, index)
                | asList = ((tfName, False, Aeson.toJSON (replicate ix "192.0.2.250" <> [value])), Just ix)
                | otherwise = ((tfName, False, String value), Nothing)
        pure
            ( AddressBinding machine field asked index
            , if renamed then Just (asked, tfName) else Nothing
            , [entry]
            , if leave then Just path else Nothing
            )

-- | Every bindable address a seed writes: the machine, the field, its JSON path and its value.
addressesOf :: ControlPlaneSeed -> [(Machine, Text, [Text], Text)]
addressesOf seed =
    concat
        [ [ (MemberMachine side, "member_host", ["cp_pair", key, "member_host"], m.member_host)
          | (side, key, m) <- members
          ]
        , [ (MemberMachine side, "member_ssh_host", ["cp_pair", key, "member_ssh_host"], h)
          | (side, key, m) <- members
          , Just h <- [m.member_ssh_host]
          ]
        , [ (BouncerMachine b.bouncer_name, "bouncer_ssh_host", ["cp_pair", "pair_bouncers", idx i, "bouncer_ssh_host"], b.bouncer_ssh_host)
          | (i, b) <- zip [0 ..] seed.cp_pair.pair_bouncers
          ]
        , concat
            [ [(BouncerMachine a.ba_bouncer, "ba_for_members", ["cp_bouncer_addresses", idx i, "ba_for_members"], h) | Just h <- [a.ba_for_members]]
                <> [(BouncerMachine a.ba_bouncer, "ba_for_apps", ["cp_bouncer_addresses", idx i, "ba_for_apps"], h) | Just h <- [a.ba_for_apps]]
            | (i, a) <- zip [0 ..] seed.cp_bouncer_addresses
            ]
        , concat
            [ [(InstanceMachine app.app_name inst.inst_label, "inst_ssh_host", ["cp_apps", idx i, "app_instances", idx j, "inst_ssh_host"], inst.inst_ssh_host)]
                <> [(InstanceMachine app.app_name inst.inst_label, "inst_lb_host", ["cp_apps", idx i, "app_instances", idx j, "inst_lb_host"], h) | Just h <- [inst.inst_lb_host]]
            | (i, app) <- zip [0 ..] seed.cp_apps
            , (j, inst) <- zip [0 ..] app.app_instances
            ]
        , concat
            [ [ (BoxMachine box.box_label, "box_address", ["cp_lb", "lb_boxes", idx i, "box_address"], box.box_address)
              , (BoxMachine box.box_label, "box_ssh_host", ["cp_lb", "lb_boxes", idx i, "box_ssh_host"], box.box_ssh_host)
              ]
            | (i, box) <- zip [0 ..] seed.cp_lb.lb_boxes
            ]
        ]
  where
    members = [(Pair.A, "pair_a", seed.cp_pair.pair_a), (Pair.B, "pair_b", seed.cp_pair.pair_b)]
    idx :: Int -> Text
    idx = Text.pack . show

-------------------------------------------------------------------------------
-- Fixtures

self0 :: Self.SelfPath
self0 = Self.SelfPath "/usr/local/bin/salmon-control-plane"

handle0 :: OutputsHandle
handle0 = renaming [("lb1_public_ip", "lb_public_ips")] (capturedOutputs "tf-outputs.json")

-- | The example's addresses, as a Terraform root of the spec's names would print them.
doc0 :: [(Text, Bool, Value)]
doc0 =
    [ ("machine_ab_0_ip", False, String "10.0.0.1")
    , ("machine_ab_1_ip", False, String "10.0.0.2")
    , ("bouncer_ips", False, Aeson.toJSON ["10.0.0.3", "10.0.0.4" :: Text])
    , ("bouncer_a_members", False, String "10.0.0.30")
    , ("tool_ips", False, Aeson.toJSON ["10.0.1.10", "10.0.1.11", "10.0.1.12" :: Text])
    , ("reports_x_ip", False, String "10.0.1.20")
    , ("lb_public_ips", False, Aeson.toJSON ["203.0.113.2", "203.0.113.1" :: Text])
    , ("lb2_public_ip", False, String "203.0.113.1")
    , ("lb1_private_ip", False, String "10.0.2.1")
    , ("db_password", True, String "not-an-address")
    ]

-- | Most of the example's addresses bound, under the names of 'doc0'.
tf0 :: TerraformAddresses
tf0 =
    TerraformAddresses
        handle0
        [ AddressBinding (MemberMachine Pair.A) "member_host" "machine_ab_0_ip" Nothing
        , AddressBinding (MemberMachine Pair.B) "member_host" "machine_ab_1_ip" Nothing
        , AddressBinding (BouncerMachine "bouncer-a") "bouncer_ssh_host" "bouncer_ips" (Just 0)
        , AddressBinding (BouncerMachine "bouncer-b") "bouncer_ssh_host" "bouncer_ips" (Just 1)
        , AddressBinding (BouncerMachine "bouncer-a") "ba_for_members" "bouncer_a_members" Nothing
        , AddressBinding (InstanceMachine "internal-tool" "a0") "inst_ssh_host" "tool_ips" (Just 0)
        , AddressBinding (InstanceMachine "internal-tool" "b0") "inst_ssh_host" "tool_ips" (Just 1)
        , AddressBinding (InstanceMachine "internal-tool" "a1") "inst_ssh_host" "tool_ips" (Just 2)
        , AddressBinding (InstanceMachine "reports" "x") "inst_ssh_host" "reports_x_ip" Nothing
        , AddressBinding (BoxMachine "lb1") "box_address" "lb1_public_ip" (Just 0)
        , AddressBinding (BoxMachine "lb2") "box_address" "lb2_public_ip" Nothing
        , AddressBinding (BoxMachine "lb1") "box_ssh_host" "lb1_private_ip" Nothing
        ]

-- | The example, with 'tf0' declared.
seedT :: ControlPlaneSeed
seedT = seed0{cp_terraform = Just tf0}

-- | 'seedT''s JSON with every address 'tf0' binds left out.
stripped :: ControlPlaneSeed -> Value
stripped s =
    strip
        [ ["cp_pair", "pair_a", "member_host"]
        , ["cp_pair", "pair_b", "member_host"]
        , ["cp_pair", "pair_bouncers", "0", "bouncer_ssh_host"]
        , ["cp_pair", "pair_bouncers", "1", "bouncer_ssh_host"]
        , ["cp_bouncer_addresses", "0", "ba_for_members"]
        , ["cp_apps", "0", "app_instances", "0", "inst_ssh_host"]
        , ["cp_apps", "0", "app_instances", "1", "inst_ssh_host"]
        , ["cp_apps", "0", "app_instances", "2", "inst_ssh_host"]
        , ["cp_apps", "1", "app_instances", "0", "inst_ssh_host"]
        , ["cp_lb", "lb_boxes", "0", "box_address"]
        , ["cp_lb", "lb_boxes", "1", "box_address"]
        , ["cp_lb", "lb_boxes", "0", "box_ssh_host"]
        ]
        (Aeson.toJSON s)

outs0 :: Outputs
outs0 = outputsWith handle0 doc0

-- | 'doc0' with the outputs the refusals ask for.
fixtureOutputs :: Outputs
fixtureOutputs =
    outputsWith
        handle0
        ( doc0
            <> [ ("secret_ip", True, String "10.99.99.99")
               , ("port", False, Aeson.toJSON (5432 :: Int))
               , ("lb_ips", False, Aeson.toJSON ["203.0.113.9", "203.0.113.10" :: Text])
               , ("lb_ip", False, String "203.0.113.9")
               , ("blank", False, String " ")
               ]
        )

outputsDocument :: [(Text, Bool, Value)] -> LByteString.ByteString
outputsDocument entries =
    Aeson.encode $
        Aeson.object
            [ Key.fromText name .= Aeson.object ["sensitive" .= sensitive, "type" .= ("string" :: Text), "value" .= value]
            | (name, sensitive, value) <- entries
            ]

outputsWith :: OutputsHandle -> [(Text, Bool, Value)] -> Outputs
outputsWith h entries = either (error . show) id (parseOutputs h (LByteString.toStrict (outputsDocument entries)))

outputsOf :: [(Text, Bool, Value)] -> Outputs
outputsOf = outputsWith (capturedOutputs "tf-outputs.json")

decodeSeed :: Value -> Either [Text] ControlPlaneSeed
decodeSeed v = case Aeson.fromJSON v of
    Aeson.Success s -> Right s
    Aeson.Error e -> Left [Text.pack e]

-- | Remove the field at each path (keys, and list indices as digits).
strip :: [[Text]] -> Value -> Value
strip paths v = foldl (flip removeAt) v paths

removeAt :: [Text] -> Value -> Value
removeAt [] v = v
removeAt [k] (Object o) = Object (KeyMap.delete (Key.fromText k) o)
removeAt (k : ks) (Object o) = Object (adjustKey (removeAt ks) k o)
removeAt (k : ks) (Array xs) = Aeson.toJSON [if show i == Text.unpack k then removeAt ks x else x | (i, x) <- zip [0 :: Int ..] (foldr (:) [] xs)]
removeAt _ v = v

setAt :: [Text] -> Value -> Value -> Value
setAt [k] x (Object o) = Object (KeyMap.insert (Key.fromText k) x o)
setAt (k : ks) x (Object o) = Object (adjustKey (setAt ks x) k o)
setAt _ _ v = v

dropKey :: Text -> Value -> Value
dropKey k (Object o) = Object (KeyMap.delete (Key.fromText k) o)
dropKey _ v = v

adjustKey :: (Value -> Value) -> Text -> Aeson.Object -> Aeson.Object
adjustKey f k o = maybe o (\v -> KeyMap.insert (Key.fromText k) (f v) o) (KeyMap.lookup (Key.fromText k) o)
