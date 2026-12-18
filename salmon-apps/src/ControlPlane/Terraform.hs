{-# LANGUAGE DeriveGeneric #-}

{- | Machine addresses of a @salmon-control-plane@ declaration read from
Terraform (@specs\/terraform-integration.md@, phased plan step 2).

A declaration may carry a @cp_terraform@ object: where a captured
@terraform output -json@ is ("SreBox.TerraformState"'s 'OutputsHandle',
with its name mapping) and a list of bindings, each naming one address
field of one machine and the output that holds it:

> "cp_terraform": {
>   "tf_outputs": {"source": {"captured_outputs": "tf-outputs.json"}},
>   "tf_addresses": [
>     {"member": "A", "field": "member_host", "output": "machine_ab_0_ip"},
>     {"bouncer": "bouncer-a", "field": "bouncer_ssh_host", "output": "bouncer_ips", "index": 0},
>     {"app": "internal-tool", "instance": "a0", "field": "inst_ssh_host", "output": "tool_a0_ip"},
>     {"lb_box": "lb1", "field": "box_address", "output": "lb1_public_ip"}
>   ]
> }

The source may instead be a Terraform root read live,
@{"live_workdir": "infra/prod", "workspace": "prod"}@ (workspace optional):
@config@ then runs @terraform -chdir=DIR output -json@ itself, after
@terraform workspace select@ of an existing workspace (see
"SreBox.TerraformState"); a relative directory is the declaration's.

__Override, else read.__ A bound field the declaration writes keeps the
written value, and its output is not looked at (so a hand override still
works while the output is missing or renamed). A bound field the
declaration leaves out (or writes as @null@) gets the output's value. The
filling happens on the declaration's JSON, before it is decoded, which is
what lets a required field such as @member_host@ be left out; after that,
the seed is exactly the one an operator would have typed, and
"ControlPlane.Gen" derives (and refuses) it as usual. A declaration without
@cp_terraform@ is read as before.

The outputs are read at @config@ time, as any other input of a @gen@ step:
a missing output, a @sensitive@ one (an address is not a secret: refused),
one that is not a string (or, with @index@, a list of strings), an index
out of range or an empty value is a refusal naming the machine, the field
and the output, never a value of the document.

Which fields can be bound: the members' @member_host@ and @member_ssh_host@,
a bouncer's @bouncer_ssh_host@ and its @ba_for_members@ \/ @ba_for_apps@
(in @cp_bouncer_addresses@, whose entry for the bouncer is added when there
is none), an instance's @inst_ssh_host@ and @inst_lb_host@, and a box's
@box_address@ and @box_ssh_host@.

This module is pure: reading the file is "ControlPlane"'s @loadSeed@.
-}
module ControlPlane.Terraform (
    TerraformAddresses (..),
    AddressBinding (..),
    Machine (..),
    boundFields,
    describeBinding,
    bindingProblems,
    fillAddresses,
    outputAddress,
    fillFromOutputs,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List (nub, (\\))
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)

import qualified SreBox.PostgresPair as Pair
import SreBox.TerraformState (Outputs, OutputsHandle, output, renderReadError)

-- | Where a declaration's Terraform outputs are, and which fields they fill.
data TerraformAddresses
    = TerraformAddresses
    { tf_outputs :: OutputsHandle
    , tf_addresses :: [AddressBinding]
    }
    deriving (Eq, Show, Generic)

instance FromJSON TerraformAddresses
instance ToJSON TerraformAddresses

-- | A machine of the declaration, by the name the declaration gives it.
data Machine
    = -- | @cp_pair.pair_a@ or @cp_pair.pair_b@
      MemberMachine Pair.Side
    | -- | a bouncer of @cp_pair.pair_bouncers@, by @bouncer_name@
      BouncerMachine Text
    | -- | an instance, by its application's @app_name@ and its @inst_label@
      InstanceMachine Text Text
    | -- | a box of @cp_lb.lb_boxes@, by @box_label@
      BoxMachine Text
    deriving (Eq, Show)

-- | One address field of one machine, and the output that holds it.
data AddressBinding
    = AddressBinding
    { ab_machine :: Machine
    , ab_field :: Text
    -- ^ the field's name in the declaration, e.g. @member_host@.
    , ab_output :: Text
    -- ^ salmon's name for the output (mapped by the handle's @names@).
    , ab_index :: Maybe Int
    -- ^ the output is a list of strings, and this is its element.
    }
    deriving (Eq, Show)

instance FromJSON AddressBinding where
    parseJSON = Aeson.withObject "AddressBinding" $ \o -> do
        member <- o .:? "member"
        bouncer <- o .:? "bouncer"
        app <- o .:? "app"
        inst <- o .:? "instance"
        box <- o .:? "lb_box"
        machine <- case (member, bouncer, app, inst, box) of
            (Just s, Nothing, Nothing, Nothing, Nothing) -> pure (MemberMachine s)
            (Nothing, Just b, Nothing, Nothing, Nothing) -> pure (BouncerMachine b)
            (Nothing, Nothing, Just a, Just i, Nothing) -> pure (InstanceMachine a i)
            (Nothing, Nothing, Nothing, Nothing, Just l) -> pure (BoxMachine l)
            _ -> fail "an address binding names exactly one machine: \"member\", \"bouncer\", \"app\" with \"instance\", or \"lb_box\""
        AddressBinding machine <$> o .: "field" <*> o .: "output" <*> o .:? "index"

instance ToJSON AddressBinding where
    toJSON b =
        Aeson.object $
            machineFields b.ab_machine
                <> ["field" .= b.ab_field, "output" .= b.ab_output]
                <> maybe [] (\i -> ["index" .= i]) b.ab_index
      where
        machineFields m = case m of
            MemberMachine s -> ["member" .= s]
            BouncerMachine n -> ["bouncer" .= n]
            InstanceMachine a i -> ["app" .= a, "instance" .= i]
            BoxMachine l -> ["lb_box" .= l]

-- | The fields a binding may fill, per kind of machine.
boundFields :: Machine -> [Text]
boundFields m = case m of
    MemberMachine _ -> ["member_host", "member_ssh_host"]
    BouncerMachine _ -> ["bouncer_ssh_host", "ba_for_members", "ba_for_apps"]
    InstanceMachine _ _ -> ["inst_ssh_host", "inst_lb_host"]
    BoxMachine _ -> ["box_address", "box_ssh_host"]

-- | How refusals name a binding's target, e.g. @member A's member_host@.
describeBinding :: AddressBinding -> Text
describeBinding b = machine <> "'s " <> b.ab_field
  where
    machine = case b.ab_machine of
        MemberMachine Pair.A -> "member A"
        MemberMachine Pair.B -> "member B"
        BouncerMachine n -> "bouncer " <> quoted n
        InstanceMachine a i -> "instance " <> quoted (a <> "." <> i)
        BoxMachine l -> "load balancer " <> quoted l

-- | What is wrong with the bindings themselves, whatever the declaration.
bindingProblems :: [AddressBinding] -> [Text]
bindingProblems bs =
    concat
        [ [ "terraform address: " <> describeBinding b <> " cannot be bound (only " <> Text.intercalate ", " (boundFields b.ab_machine) <> ")"
          | b <- bs
          , b.ab_field `notElem` boundFields b.ab_machine
          ]
        , ["terraform address: " <> describeBinding b <> " has a negative index" | b <- bs, maybe False (< 0) b.ab_index]
        , ["terraform address: " <> describeBinding b <> " is bound twice" | b <- repeated [b{ab_output = "", ab_index = Nothing} | b <- bs]]
        ]

{- | Fill each binding's field into the declaration's JSON where the
declaration leaves it out (absent or @null@), with the value the lookup
gives. The lookup is only asked for a field that is filled. Every refusal is
collected; on any, nothing is returned.
-}
fillAddresses :: (AddressBinding -> Either Text Text) -> [AddressBinding] -> Value -> Either [Text] Value
fillAddresses lookupAddress bs decl =
    case bindingProblems bs of
        [] -> case foldl step (decl, []) bs of
            (v, []) -> Right v
            (_, errs) -> Left (reverse errs)
        ps -> Left ps
  where
    step (v, errs) b = case fillOne b v of
        Right v' -> (v', errs)
        Left e -> (v, ("terraform address: " <> describeBinding b <> ": " <> e) : errs)

    fillOne :: AddressBinding -> Value -> Either Text Value
    fillOne b = case b.ab_machine of
        MemberMachine side ->
            inKey "cp_pair" (inKey (case side of Pair.A -> "pair_a"; Pair.B -> "pair_b") (setIfAbsent b))
        BouncerMachine n
            | b.ab_field == "bouncer_ssh_host" ->
                inKey "cp_pair" (inKey "pair_bouncers" (inElement "bouncer_name" n "in cp_pair.pair_bouncers" (setIfAbsent b)))
            | otherwise -> \v -> do
                -- the bouncer must exist; its addresses' entry may not
                _ <- inKey "cp_pair" (inKey "pair_bouncers" (inElement "bouncer_name" n "in cp_pair.pair_bouncers" pure)) v
                inKeyOr (toJSON ([] :: [Value])) "cp_bouncer_addresses" (inElementOrAdd "ba_bouncer" n (setIfAbsent b)) v
        InstanceMachine a i ->
            inKey "cp_apps" (inElement "app_name" a "in cp_apps" (inKey "app_instances" (inElement "inst_label" i ("in " <> quoted a <> "'s app_instances") (setIfAbsent b))))
        BoxMachine l ->
            inKey "cp_lb" (inKey "lb_boxes" (inElement "box_label" l "in cp_lb.lb_boxes" (setIfAbsent b)))

    setIfAbsent :: AddressBinding -> Value -> Either Text Value
    setIfAbsent b = withObject' $ \o ->
        case KeyMap.lookup (Key.fromText b.ab_field) o of
            Just Null -> fill o
            Nothing -> fill o
            Just _ -> Right o
      where
        fill o = do
            addr <- lookupAddress b
            Right (KeyMap.insert (Key.fromText b.ab_field) (String addr) o)

    withObject' :: (Aeson.Object -> Either Text Aeson.Object) -> Value -> Either Text Value
    withObject' f (Object o) = Object <$> f o
    withObject' _ _ = Left "the declaration does not have the expected shape there (not an object)"

    inKey :: Text -> (Value -> Either Text Value) -> Value -> Either Text Value
    inKey k f = withObject' $ \o -> case KeyMap.lookup (Key.fromText k) o of
        Nothing -> Left ("the declaration has no " <> k)
        Just v -> (\v' -> KeyMap.insert (Key.fromText k) v' o) <$> f v

    inKeyOr :: Value -> Text -> (Value -> Either Text Value) -> Value -> Either Text Value
    inKeyOr dflt k f = withObject' $ \o ->
        let v = case KeyMap.lookup (Key.fromText k) o of
                Nothing -> dflt
                Just Null -> dflt
                Just x -> x
         in (\v' -> KeyMap.insert (Key.fromText k) v' o) <$> f v

    matches :: Text -> Text -> Value -> Bool
    matches key name (Object o) = KeyMap.lookup (Key.fromText key) o == Just (String name)
    matches _ _ _ = False

    -- the first element whose KEY is NAME
    inElement :: Text -> Text -> Text -> (Value -> Either Text Value) -> Value -> Either Text Value
    inElement key name wher f v = case v of
        Array xs -> case break (matches key name) (toList xs) of
            (_, []) -> Left ("no " <> key <> " " <> quoted name <> " " <> wher)
            (before, x : after) -> (\x' -> toJSON (before <> (x' : after))) <$> f x
        _ -> Left ("the declaration does not have the expected shape " <> wher <> " (not a list)")

    inElementOrAdd :: Text -> Text -> (Value -> Either Text Value) -> Value -> Either Text Value
    inElementOrAdd key name f v = case v of
        Array xs -> case break (matches key name) (toList xs) of
            (_, []) -> (\x' -> toJSON (toList xs <> [x'])) <$> f (Aeson.object [Key.fromText key .= name])
            (before, x : after) -> (\x' -> toJSON (before <> (x' : after))) <$> f x
        _ -> Left "the declaration does not have the expected shape in cp_bouncer_addresses (not a list)"

{- | A binding's address in parsed outputs: a non-sensitive string, or the
@index@-th string of a non-sensitive list. The refusal names the output,
never a value.
-}
outputAddress :: Outputs -> AddressBinding -> Either Text Text
outputAddress outs b = do
    addr <- case b.ab_index of
        Nothing -> first renderReadError (output b.ab_output outs)
        Just ix -> do
            xs <- first renderReadError (output b.ab_output outs) :: Either Text [Text]
            case drop ix xs of
                (x : _) | ix >= 0 -> Right x
                _ -> Left ("output " <> quoted b.ab_output <> " has " <> Text.pack (show (length xs)) <> " elements, no index " <> Text.pack (show ix))
    if Text.null (Text.strip addr)
        then Left ("output " <> quoted b.ab_output <> (maybe "" (\ix -> " at index " <> Text.pack (show ix)) b.ab_index) <> " is empty")
        else Right addr

-- | 'fillAddresses' from parsed outputs.
fillFromOutputs :: Outputs -> TerraformAddresses -> Value -> Either [Text] Value
fillFromOutputs outs tf = fillAddresses (outputAddress outs) tf.tf_addresses

repeated :: (Eq a) => [a] -> [a]
repeated xs = nub (xs \\ nub xs)

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""
