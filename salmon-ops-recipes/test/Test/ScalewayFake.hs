{- | A stand-in for the part of Scaleway's API that
"Salmon.Builtin.Nodes.Scaleway.ElasticMetal" uses. It has a state, and does
what it is told about the way: an answer lost, a request lost, a process that
dies before or after a request ("Way"), a list that is behind.

The shape of its answers is that of the exchanges Scaleway publishes with its
command line's and its Terraform provider's tests, corrected after the one real
run (2026-12-29: no address before the delivery, no rescue account outside
rescue mode, how @ping_status@ goes during an install); every id and address is
made up. __It is no proof of what Scaleway does.__
-}
module Test.ScalewayFake (
    Way (..),
    World (..),
    Machine (..),
    Sent (..),
    Crash (..),
    fresh,
    machine,
    fakeApi,
    rendered,
    nextWay,
    project,
    otherProject,
    zone,
    offerName,
    offerId,
    monthlyOfferId,
    ubuntu,
    debian,
    oldOs,
    paidOs,
    sshKey,
    disabledKey,
    ident,
) where

import Control.Exception (Exception, throwIO)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Lazy as LByteString
import Data.Foldable (toList)
import Data.IORef
import Data.Text (Text)
import qualified Data.Text as Text
import Text.Printf (printf)

import Salmon.Builtin.Nodes.Scaleway.Core

data Way
    = Fine
    | -- | the machine is offline: nothing leaves it
      Offline
    | -- | the request gets lost, and nobody can tell
      LostRequest
    | -- | it is carried out, and the answer gets lost
      LostAnswer
    | -- | it is carried out, and answered with a server error
      Fails
    | -- | salmon dies before it, or after it
      DiesBefore
    | DiesAfter
    deriving (Eq, Show, Enum, Bounded)

data Crash = Crash deriving (Show)
instance Exception Crash

data Sent
    = SentOrder Value
    | SentInstall Text Text
    | SentDelete Text
    | SentPatch Text
    deriving (Eq, Show)

data Machine = Machine
    { mId :: Text
    , mName :: Text
    , mProject :: Text
    , mTags :: [Text]
    , mStatus :: Text
    , mOffer :: (Text, Text)
    , mInstall :: Maybe (Text, Text, [Text], Text)
    -- ^ the system, the hostname, the keys, the status
    , mUserData :: Value
    , mPing :: Text
    , mBoot :: Text
    , mProtected :: Bool
    , mCommitment :: Value
    , mLeaving :: Bool
    , mHidden :: Int
    -- ^ how many more lists leave it out
    }
    deriving (Eq, Show)

data World = World
    { machines :: [Machine]
    , ways :: [Way]
    , sent :: [Sent]
    -- ^ what was carried out, the last one first
    , calls :: [Call]
    , behind :: Int
    -- ^ how many lists a new server is missing from
    , pageSize :: Int
    , ordered :: Int
    , refuses :: Maybe Text
    -- ^ orders and installs are refused with this message
    , offerTags :: [Text]
    , stays :: Bool
    -- ^ nothing that is under way ever ends
    }

fresh :: [Machine] -> World
fresh ms = World ms [] [] [] 0 50 0 Nothing ["install-system-v2", "cloud-init"] False

ident :: Int -> Text
ident n = Text.pack (printf "%08d-0000-4000-8000-000000000000" n)

project, otherProject :: Project
project = Project (ident 1)
otherProject = Project (ident 2)

zone :: Zone
zone = Zone "aa-test-1"

offerName, offerId, monthlyOfferId, ubuntu, debian, oldOs, paidOs, sshKey, disabledKey :: Text
offerName = "EM-TEST"
offerId = ident 11
monthlyOfferId = ident 12
ubuntu = ident 21
debian = ident 22
oldOs = ident 23
paidOs = ident 24
sshKey = ident 31
disabledKey = ident 32

-- | Delivered, ready, and without a system.
machine :: Int -> Text -> [Text] -> Machine
machine n name tags = Machine (ident n) name project.projectId tags "ready" (offerId, offerName) Nothing Null "ping_status_unknown" "normal" False Null False 0

nextWay :: IORef World -> IO Way
nextWay ref = atomicModifyIORef' ref $ \w -> case ways w of
    [] -> (w, Fine)
    x : rest -> (w{ways = rest}, x)

fakeApi :: IORef World -> Api
fakeApi ref = Api "/etc/salmon/scaleway-key" $ \c -> do
    way <- nextWay ref
    let carriedOut = atomicModifyIORef' ref (\w -> answerTo c w{calls = c : calls w})
    case way of
        Fine -> carriedOut
        Offline -> pure (NotSent "cannot connect to the API")
        LostRequest -> pure (Unclear "the exchange with the API broke off")
        LostAnswer -> carriedOut >> pure (Unclear "the exchange with the API broke off")
        Fails -> carriedOut >> pure (interpret c.callWithheld 500 "{\"message\":\"internal error\"}")
        DiesBefore -> throwIO Crash
        DiesAfter -> carriedOut >> throwIO Crash

answerTo :: Call -> World -> (World, Answer Value)
answerTo c w = case (c.callMethod, c.callPath) of
    (GET, ["iam", "v1alpha1", "ssh-keys", k])
        | k `elem` [sshKey, disabledKey] -> ok w (object ["id" .= k, "project_id" .= project.projectId, "disabled" .= (k == disabledKey)])
    (method, "baremetal" : "v1" : "zones" : z : rest) | z == zone.zoneName -> baremetal method rest
    _ -> missing
  where
    ok w' v = (w', Answered v)
    missing = (w, interpret [] 404 "{\"message\":\"Not Found\"}")
    said code message = (w, interpret c.callWithheld code ("{\"message\":" <> message <> "}"))
    field k = case c.callBody of
        Just (Object o) -> KeyMap.lookup k o
        _ -> Nothing
    str k = case field k of
        Just (String t) -> t
        _ -> ""
    strings v = [t | Just (Array a) <- [v], String t <- toList a]

    baremetal GET ["offers"] = page "offers" [offer w False, offer w True]
    baremetal GET ["offers", i]
        | i == offerId = ok w (offer w False)
        | i == monthlyOfferId = ok w (offer w True)
    baremetal GET ["os", i]
        | i `elem` [ubuntu, debian, oldOs, paidOs] =
            ok w (object ["id" .= i, "enabled" .= True, "allowed" .= True, "license_required" .= (i == paidOs), "user" .= object ["editable" .= False], "password" .= object ["required" .= False], "service_password" .= object ["required" .= False], "cloud_init_supported" .= (i /= oldOs)])
    baremetal GET ["servers"] =
        let (_, shown) = page "servers" [rendered m | m <- machines w, mHidden m <= 0, ("project_id", mProject m) `elem` c.callQuery]
         in (w{machines = [m{mHidden = mHidden m - 1} | m <- machines w]}, shown)
    baremetal POST ["servers"]
        | Just why <- refuses w = (w, interpret c.callWithheld 400 ("{\"message\":" <> toStrictText why <> "}"))
        -- on record: refused, and with a server error
        | Just _ <- field "user_data", "cloud-init" `notElem` offerTags w = said 503 "\"cloud-init is not supported on this offer\""
        | otherwise =
            let n = ordered w + 1
                install = case field "install" of
                    Just (Object o) -> Just (textOf "os_id" o, textOf "hostname" o, strings (KeyMap.lookup "ssh_key_ids" o), "to_install")
                    _ -> Nothing
                new =
                    (machine (1000 + n) (str "name") (strings (field "tags")))
                        { mStatus = "ordered"
                        , mProject = str "project_id"
                        , mOffer = (str "offer_id", offerName)
                        , mInstall = install
                        , mUserData = maybe Null id (field "user_data")
                        , mHidden = behind w
                        }
             in ok w{machines = machines w <> [new], ordered = n, sent = SentOrder (maybe Null id c.callBody) : sent w} (rendered new)
    baremetal method ["servers", i] = withMachine i $ \m -> case method of
        GET -> let m' = if stays w then m else later m in if mStatus m' == "gone" then (w{machines = filter ((/= i) . mId) (machines w)}, snd missing) else ok (put m') (rendered m)
        PATCH -> let m' = m{mUserData = maybe (mUserData m) id (field "user_data")} in ok (put m'){sent = SentPatch i : sent w} (rendered m')
        DELETE
            | mProtected m -> said 400 "\"protected\""
            | otherwise -> let m' = m{mStatus = "deleting"} in ok (put m'){sent = SentDelete i : sent w} (rendered m')
        POST -> missing
    baremetal POST ["servers", i, "install"] = withMachine i $ \m -> case refuses w of
        Just why -> (w, interpret c.callWithheld 400 ("{\"message\":" <> toStrictText why <> "}"))
        Nothing
            | mStatus m /= "ready" -> said 400 "\"Server is not delivered\""
            | otherwise ->
                let m' = m{mInstall = Just (str "os_id", str "hostname", strings (field "ssh_key_ids"), "to_install")}
                 in ok (put m'){sent = SentInstall i (str "os_id") : sent w} (rendered m')
    baremetal _ _ = missing

    withMachine i f = maybe missing f (lookup i [(mId m, m) | m <- machines w])
    put m = w{machines = [if mId x == mId m then m else x | x <- machines w]}
    page :: Text -> [Value] -> (World, Answer Value)
    page key vs =
        let n = maybe 1 (read . Text.unpack) (lookup "page" c.callQuery) :: Int
         in ok w (Object (KeyMap.fromList [("total_count", Aeson.toJSON (length vs)), (if key == "offers" then "offers" else "servers", Aeson.toJSON (take (pageSize w) (drop ((n - 1) * pageSize w) vs)))]))
    toStrictText = LByteString.toStrict . Aeson.encode
    textOf k o = case KeyMap.lookup k o of
        Just (String t) -> t
        _ -> ""

-- | What a machine is a little later.
later :: Machine -> Machine
later m = case mStatus m of
    "ordered" -> m{mStatus = "delivering"}
    "delivering" -> m{mStatus = "ready"}
    "deleting" -> m{mStatus = "gone"}
    "ready" -> case mInstall m of
        Just (o, h, k, "to_install") -> m{mInstall = Just (o, h, k, "installing")}
        -- the installer answers ping; the system it leaves starts after
        -- "completed", and Scaleway sees it later still
        Just (_, _, _, "installing") | mPing m /= "ping_status_up" -> m{mPing = "ping_status_up"}
        Just (o, h, k, "installing") -> m{mInstall = Just (o, h, k, "completed"), mPing = "ping_status_unknown"}
        Just (_, _, _, "completed") -> m{mPing = "ping_status_up"}
        _ -> m
    _ -> m

rendered :: Machine -> Value
rendered m =
    object
        [ "id" .= mId m
        , "organization_id" .= ident 3
        , "project_id" .= mProject m
        , "name" .= mName m
        , "description" .= ("" :: Text)
        , "status" .= mStatus m
        , "offer_id" .= fst (mOffer m)
        , "offer_name" .= snd (mOffer m)
        , "tags" .= mTags m
        , "install" .= fmap (\(o, h, k, s) -> object ["os_id" .= o, "hostname" .= h, "ssh_key_ids" .= k, "status" .= s, "user" .= ("ubuntu" :: Text)]) (mInstall m)
        , "ips" .= [ip | mStatus m `notElem` ["ordered", "delivering"], ip <- [object ["id" .= ident 41, "address" .= ("2001:db8::10" :: Text), "version" .= ("IPv6" :: Text)], object ["id" .= ident 42, "address" .= ("192.0.2.10" :: Text), "version" .= ("IPv4" :: Text)]]]
        , "boot_type" .= mBoot m
        , "ping_status" .= mPing m
        , "rescue_server" .= if mBoot m == "rescue" then object ["user" .= ("rescue" :: Text), "password" .= ("rescue-password" :: Text)] else Null
        , "protected" .= mProtected m
        , "user_data" .= mUserData m
        , "commitment" .= mCommitment m
        , "scheduled_deletion" .= mLeaving m
        , "zone" .= zone.zoneName
        ]

offer :: World -> Bool -> Value
offer w monthly =
    object
        [ "id" .= (if monthly then monthlyOfferId else offerId)
        , "name" .= offerName
        , "stock" .= ("available" :: Text)
        , "enable" .= True
        , "subscription_period" .= (if monthly then "monthly" else "hourly" :: Text)
        , "price_per_hour" .= if monthly then Null else money 0 77000000
        , "price_per_month" .= if monthly then money 32 0 else Null
        , "fee" .= if monthly then money 32 0 else money 0 0
        , "incompatible_os_ids" .= [debian | monthly]
        , "tags" .= offerTags w
        ]
  where
    money :: Int -> Int -> Value
    money u n = object ["currency_code" .= ("EUR" :: Text), "units" .= u, "nanos" .= n]
