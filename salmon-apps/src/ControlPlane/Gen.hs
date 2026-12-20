{- | The control plane's fan-out: one 'ControlPlaneSeed' unfolded into the
pair's applications, the instances' bouncers, the bouncers' routes, the
load balancers' upstreams and the DNS fan-out (@specs\/pg-ha-control-plane.md@,
§4). Pure: no file is read and no machine is asked, so the whole derivation
is testable as data.

What is derived, and how:

* __One role and one database per application__, shared by its instances.
  The role is the application's name with @-@ made @_@ ('roleOf'); the
  database is declared or is the role's name ('databaseOf'). The role's
  passfile is @DIR\/ROLE.pgpass@, on the members ('cp_member_passfile_dir')
  and on the application machines ('cp_app_passfile_dir'). Per-instance
  roles were the spec's sketch; they are not done here, because one
  database's tables are owned by one role and "SreBox.PostgresPairPrereqs"
  grants nothing to another.
* __Every bouncer routes every application's database__ (alias and name
  both the database's), added to whatever it already routes. An instance can
  then be moved to another bouncer by an edit, without the bouncers changing.
* __Each instance uses one bouncer__: the one it names, or else the one its
  label hashes to ('labelHashBouncer'): the bouncer with the highest hash of
  @APP.LABEL@ and the bouncer's name (rendezvous hashing), the owner's
  decision on PR 373, shared with the Patroni variant. Adding or removing an
  instance moves no other instance; removing a bouncer moves only the
  instances that were on it, and adding one moves about one in N. Until
  2026-12 the pair variant took its bouncers in turn, in declaration order;
  an existing declaration's unpinned instances whose hashed bouncer differs
  from the one they were given in turn change connection strings once, and
  restart (see the module notes).
* __The members accept each application's role from every bouncer__
  (@pg_hba.conf@ lines, through 'Prereqs.Application').
* __Every load-balancer box runs one configuration__: one vhost per
  application, its upstreams every instance at the application's port,
  sorted.
* __Each application's name fans out to every box's address__ in DNS
  ("SreBox.DnsFanout").
* __A hardware profile__ ('cp_profile', optional) sizes what the recipes
  already take as values: its server settings become the pair's
  @pair_server_settings@ and its pool sizes every bouncer's, wherever the
  pair does not declare its own ('profiled'); its instance count is the
  number of instances each application must enumerate; its 'Tier' says
  whether an instance may share its machine ('tierProblems'). Without a
  profile none of this happens and the plan is the one derived before
  profiles existed.

Every refusal is collected, not the first one; the text is public.
-}
module ControlPlane.Gen (
    gen,
    problems,
    roleOf,
    databaseOf,
    instanceNameOf,
    labelHashBouncer,
    rendezvousScore,
    derivedPair,
    derivedPrereqs,
    profiled,
    tierProblems,
    lbSetup,
    fanouts,

    -- * Shared with the Patroni variant ("ControlPlane.Patroni.Gen")
    passfileName,
    upstreamsOf,
    lbSetupFor,
    fanoutsFor,
    planLbs,
    planDns,
    appListProblems,
    lbProblems,
    profileProblems,
    tierProblemsOn,
    repeated,
    quoted,
    showT,
    port,
    nameWord,
    labelWord,
    accountName,
    hostName,
    plainPath,
) where

import Data.Bits (xor)
import qualified Data.ByteString as ByteString
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (maximumBy, nub, sort, sortOn, (\\))
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Data.Word (Word64)
import System.FilePath ((</>))

import qualified Salmon.Builtin.Nodes.Gcp.CloudDns as CloudDns
import Salmon.Builtin.Nodes.Gcp.Core (Project (..))
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified SreBox.AppInstance as App
import qualified SreBox.DnsFanout as Fanout
import qualified SreBox.PostgresPair as Pair
import qualified SreBox.PostgresPairPrereqs as Prereqs

import ControlPlane.Seed
import ControlPlane.Spec

-- | The plan, or everything wrong with the seed.
gen :: Self.SelfPath -> ControlPlaneSeed -> Either [Text] Plan
gen self cp = case problems cp of
    [] ->
        Right
            Plan
                { plan_name = cp.cp_name
                , plan_pair = derivedPair cp
                , plan_prereqs = derivedPrereqs cp
                , plan_instances = plannedInstances cp
                , plan_lbs = planLbs cp.cp_lb cp.cp_apps
                , plan_dns = planDns cp.cp_lb cp.cp_apps cp.cp_dns
                , plan_self = self
                }
    ps -> Left ps

-------------------------------------------------------------------------------
-- Derivations

-- | An application's role: its name, @-@ made @_@.
roleOf :: AppSeed -> Text
roleOf app = Text.replace "-" "_" app.app_name

-- | The database an application owns: declared, or its role's name.
databaseOf :: AppSeed -> Text
databaseOf app = fromMaybe (roleOf app) app.app_database

-- | @APP.LABEL@: the instance's unit, run directory and nodes are named by it.
instanceNameOf :: AppSeed -> InstanceSeed -> Text
instanceNameOf app i = app.app_name <> "." <> i.inst_label

{- | The bouncer an instance named @APP.LABEL@ uses when it pins none: the
one with the highest 'rendezvousScore' (ties to the smaller name). 'Nothing'
only without bouncers. Depends on the instance's name and the set of
bouncers, not on their order nor on the other instances.
-}
labelHashBouncer :: [Text] -> Text -> Maybe Text
labelHashBouncer [] _ = Nothing
labelHashBouncer bouncers name =
    Just (maximumBy (comparing (\b -> (rendezvousScore name b, Down b))) (nub bouncers))

{- | FNV-1a (64 bits) of the instance's name, a NUL, and the bouncer's name,
as UTF-8. Written out rather than taken from a library: the choice is part of
what a declaration renders, so it must not move with a dependency's version.
-}
rendezvousScore :: Text -> Text -> Word64
rendezvousScore name bouncer =
    ByteString.foldl' step 14695981039346656037 (Text.encodeUtf8 (name <> "\0" <> bouncer))
  where
    step h w = (h `xor` fromIntegral w) * 1099511628211

{- | The declared pair, each bouncer also routing every application's
database, and sized by the profile ('profiled').
-}
derivedPair :: ControlPlaneSeed -> Pair.Pair
derivedPair cp = profiled cp.cp_profile cp.cp_pair{Pair.pair_bouncers = map route cp.cp_pair.pair_bouncers}
  where
    dbs = nub (map databaseOf cp.cp_apps)
    route :: Pair.Bouncer -> Pair.Bouncer
    route b
        | null missing = b
        | otherwise =
            b{Pair.bouncer_more_databases = Just (fromMaybe [] b.bouncer_more_databases <> [Pair.RoutedDatabase d d | d <- missing])}
      where
        missing = [d | d <- dbs, d `notElem` map Pair.routed_alias (Pair.routedDatabases b)]

{- | A pair sized by a profile: its settings under the pair's own (a key the
pair declares keeps the pair's value), its pool sizes on every bouncer that
leaves them unset. No profile, or a profile with nothing to give, leaves the
pair exactly as it was (an absent field stays absent).
-}
profiled :: Maybe HardwareProfile -> Pair.Pair -> Pair.Pair
profiled Nothing pair = pair
profiled (Just p) pair =
    pair
        { Pair.pair_server_settings = settings
        , Pair.pair_bouncers = map size pair.pair_bouncers
        }
  where
    settings = case (pair.pair_server_settings, p.profile_pg_settings) of
        (declared, Nothing) -> declared
        (Nothing, Just ps) | Map.null ps -> Nothing
        (declared, Just ps) -> Just (fromMaybe Map.empty declared `Map.union` ps)
    size :: Pair.Bouncer -> Pair.Bouncer
    size b =
        b
            { Pair.bouncer_max_client_conn = orElse b.bouncer_max_client_conn p.profile_bouncer_max_client_conn
            , Pair.bouncer_default_pool_size = orElse b.bouncer_default_pool_size p.profile_bouncer_default_pool_size
            }
    orElse (Just x) _ = Just x
    orElse Nothing y = y

-- | The declared prerequisites, with one application per declared one.
derivedPrereqs :: ControlPlaneSeed -> Prereqs.Prereqs
derivedPrereqs cp =
    cp.cp_prereqs
        { Prereqs.prereq_applications =
            [ Prereqs.Application
                { Prereqs.app_role = roleOf app
                , Prereqs.app_database = databaseOf app
                , Prereqs.app_passfile = cp.cp_member_passfile_dir </> passfileName app
                , Prereqs.app_clients = nub [forMembers cp b | b <- cp.cp_pair.pair_bouncers]
                , Prereqs.app_hba_method = cp.cp_hba_method
                }
            | app <- cp.cp_apps
            ]
        }

passfileName :: AppSeed -> FilePath
passfileName app = Text.unpack (roleOf app) <> ".pgpass"

addressOf :: ControlPlaneSeed -> Pair.Bouncer -> Maybe BouncerAddress
addressOf cp b = case [a | a <- cp.cp_bouncer_addresses, a.ba_bouncer == b.bouncer_name] of
    (a : _) -> Just a
    [] -> Nothing

forMembers :: ControlPlaneSeed -> Pair.Bouncer -> Text
forMembers cp b = fromMaybe b.bouncer_ssh_host (addressOf cp b >>= (.ba_for_members))

forApps :: ControlPlaneSeed -> Text -> Maybe Text
forApps cp name = case [b | b <- cp.cp_pair.pair_bouncers, b.bouncer_name == name] of
    (b : _) -> addressOf cp b >>= (.ba_for_apps)
    [] -> Nothing

plannedInstances :: ControlPlaneSeed -> [PlannedInstance]
plannedInstances cp = concatMap forApp cp.cp_apps
  where
    bouncerNames = map Pair.bouncer_name cp.cp_pair.pair_bouncers
    forApp :: AppSeed -> [PlannedInstance]
    forApp app =
        [ PlannedInstance
            { pi_instance =
                App.AppInstance
                    { App.app_name = instanceNameOf app i
                    , App.app_ssh_user = i.inst_ssh_user
                    , App.app_ssh_host = i.inst_ssh_host
                    , App.app_bouncer = fromMaybe "" assigned
                    , App.app_bouncer_host = assigned >>= forApps cp
                    , App.app_database = Just (databaseOf app)
                    , App.app_role = roleOf app
                    , App.app_passfile = cp.cp_app_passfile_dir </> passfileName app
                    , App.app_args = app.app_args
                    , App.app_connstring_flag = app.app_connstring_flag
                    }
            , pi_binary = app.app_binary
            }
        | i <- app.app_instances
        , let assigned = maybe (labelHashBouncer bouncerNames (instanceNameOf app i)) Just i.inst_bouncer
        ]

-- | What every box runs: one vhost per application, upstreams sorted.
lbSetup :: ControlPlaneSeed -> LbSetup
lbSetup cp = lbSetupFor cp.cp_lb cp.cp_apps

-- | 'lbSetup', from the boxes and the applications alone.
lbSetupFor :: LbSeed -> [AppSeed] -> LbSetup
lbSetupFor lb apps =
    LbSetup
        { lbs_sites_dir = lb.lb_sites_dir
        , lbs_vhosts =
            [ VHostSpec
                { vh_server_name = app.app_server_name
                , vh_listen_port = lb.lb_listen_port
                , vh_upstreams = upstreamsOf app
                }
            | app <- apps
            ]
        }

-- | Every box, each running 'lbSetupFor'.
planLbs :: LbSeed -> [AppSeed] -> [PlannedLb]
planLbs lb apps =
    [ PlannedLb
        { plb_label = box.box_label
        , plb_ssh_user = box.box_ssh_user
        , plb_ssh_host = box.box_ssh_host
        , plb_setup = lbSetupFor lb apps
        }
    | box <- lb.lb_boxes
    ]

-- | The zone's fan-outs, when there is a zone.
planDns :: LbSeed -> [AppSeed] -> Maybe DnsSeed -> Maybe PlannedDns
planDns lb apps =
    fmap
        ( \d ->
            PlannedDns
                { pd_project = d.dns_project
                , pd_zone = d.dns_zone
                , pd_zone_dns_name = d.dns_zone_dns_name
                , pd_ttl = d.dns_ttl
                , pd_fanouts = fanoutsFor lb apps
                }
        )

upstreamsOf :: AppSeed -> [UpstreamSpec]
upstreamsOf app = sort [UpstreamSpec (fromMaybe i.inst_ssh_host i.inst_lb_host) app.app_http_port | i <- app.app_instances]

-- | Each application's name, with every box's address.
fanouts :: ControlPlaneSeed -> [Fanout.Fanout]
fanouts cp = fanoutsFor cp.cp_lb cp.cp_apps

-- | 'fanouts', from the boxes and the applications alone.
fanoutsFor :: LbSeed -> [AppSeed] -> [Fanout.Fanout]
fanoutsFor lb apps = [Fanout.Fanout app.app_server_name boxAddresses | app <- apps]
  where
    boxAddresses = map (.box_address) lb.lb_boxes

-------------------------------------------------------------------------------
-- Refusals

-- | Everything wrong with a seed; empty exactly when 'gen' succeeds.
problems :: ControlPlaneSeed -> [Text]
problems cp =
    concat
        [ ["the deployment's name " <> quoted cp.cp_name <> " is not made of letters, digits, '.', '_' and '-'" | not (nameWord cp.cp_name)]
        , [ "cp_prereqs.prereq_applications must be empty: the applications are derived from cp_apps"
          | not (null cp.cp_prereqs.prereq_applications)
          ]
        , [ "the pair " <> cp.cp_pair.pair_name <> " has no bouncer for the applications to connect through"
          | not (null cp.cp_apps)
          , null cp.cp_pair.pair_bouncers
          ]
        , concatMap bouncerAddressProblems cp.cp_bouncer_addresses
        , ["two addresses declared for the bouncer " <> quoted n | n <- repeated (map (.ba_bouncer) cp.cp_bouncer_addresses)]
        , appListProblems cp.cp_apps
        , routeConflicts
        , lbProblems cp.cp_lb cp.cp_apps cp.cp_dns
        , foldMap (profileProblems cp.cp_apps) cp.cp_profile
        , tierProblems cp
        , -- what the recipes themselves refuse, on what was derived
          Pair.securityProblems pair
        , Pair.settingsProblems pair
        , Pair.bouncerProblems pair
        , Prereqs.validate pair (derivedPrereqs cp)
        , concatMap (App.instanceProblems pair . (.pi_instance)) (plannedInstances cp)
        ]
  where
    pair = derivedPair cp
    bouncerNames = map Pair.bouncer_name cp.cp_pair.pair_bouncers

    bouncerAddressProblems :: BouncerAddress -> [Text]
    bouncerAddressProblems a =
        [ "an address is declared for " <> quoted a.ba_bouncer <> ", which is not a bouncer of the pair"
        | a.ba_bouncer `notElem` bouncerNames
        ]
            <> [ "the bouncer " <> quoted a.ba_bouncer <> "'s address " <> quoted h <> " is not a host"
               | Just h <- [a.ba_for_members, a.ba_for_apps]
               , not (hostName h)
               ]

    -- an alias the bouncer already routes to another database
    routeConflicts =
        [ "bouncer " <> b.bouncer_name <> " routes " <> quoted d <> " to " <> quoted r.routed_dbname <> ", not to the application's database"
        | b <- cp.cp_pair.pair_bouncers
        , d <- nub (map databaseOf cp.cp_apps)
        , r <- Pair.routedDatabases b
        , r.routed_alias == d
        , r.routed_dbname /= d
        ]

-- | The applications, each and together: names, binaries, ports, instances.
appListProblems :: [AppSeed] -> [Text]
appListProblems apps =
    concat
        [ concatMap appProblems apps
        , ["two applications named " <> quoted n | n <- repeated (map (.app_name) apps)]
        , ["two applications with the role " <> quoted r | r <- repeated [Text.replace "-" "_" n | n <- nub (map (.app_name) apps)]]
        , ["two applications own the database " <> quoted d | d <- repeated (map databaseOf apps)]
        , ["two applications are served as " <> quoted n | n <- repeated (map (CloudDns.fqdn . (.app_server_name)) apps)]
        ]
  where
    appProblems :: AppSeed -> [Text]
    appProblems app =
        concat
            [ [who <> "the name is not lower-case letters, digits, '-' and '_' starting with a letter" | not (appName app.app_name)]
            , [who <> "has no instance (its vhost would have no upstream)" | null app.app_instances]
            , [who <> "the binary path is empty or has a line break" | null app.app_binary || any (`elem` ("\n\r" :: String)) app.app_binary]
            , [who <> "the port " <> showT app.app_http_port <> " is not a port" | not (port app.app_http_port)]
            , concat
                [ [who <> "the instance label " <> quoted i.inst_label <> " is not lower-case letters, digits, '-' and '_'" | not (labelWord i.inst_label)]
                    <> [who <> "the load balancers' address of " <> quoted i.inst_label <> " is not a host" | Just h <- [i.inst_lb_host], not (hostName h)]
                | i <- app.app_instances
                ]
            , [who <> "two instances labelled " <> quoted l | l <- repeated (map (.inst_label) app.app_instances)]
            , [ who <> "two instances at " <> u.up_host <> ":" <> showT u.up_port
              | u <- repeated (upstreamsOf app)
              ]
            ]
      where
        who = "application " <> quoted app.app_name <> ": "

-- | The load-balancer boxes, the fan-out and the zone.
lbProblems :: LbSeed -> [AppSeed] -> Maybe DnsSeed -> [Text]
lbProblems lb apps dns =
    concat
        [ ["the load balancers' port " <> showT lb.lb_listen_port <> " is not a port" | not (port lb.lb_listen_port)]
        , ["the load balancers' sites directory " <> quoted (Text.pack lb.lb_sites_dir) <> " is not an absolute path" | not (plainPath lb.lb_sites_dir)]
        , concatMap boxProblems lb.lb_boxes
        , -- the boxes' labels and addresses, and the names: per application, as the fan-out sees them
          concat
            [ Fanout.frontProblems (Fanout.FrontLb app.app_server_name instances (toNginx (lbSetupFor lb apps)))
            | app <- apps
            , let instances = [Fanout.LbInstance b.box_label b.box_address | b <- lb.lb_boxes]
            ]
        , concat
            [ either id (const []) (Fanout.cloudDnsRecordSet (zoneOf d) d.dns_ttl f)
            | Just d <- [dns]
            , f <- fanoutsFor lb apps
            ]
        ]
  where
    boxProblems :: LbBox -> [Text]
    boxProblems b =
        [ "load balancer " <> quoted b.box_label <> ": the ssh user " <> quoted b.box_ssh_user <> " is not a user name"
        | not (accountName b.box_ssh_user)
        ]
            <> [ "load balancer " <> quoted b.box_label <> ": the ssh host " <> quoted b.box_ssh_host <> " is not a host"
               | not (hostName b.box_ssh_host)
               ]
            <> [ "load balancer " <> quoted b.box_label <> ": the label is not lower-case letters, digits, '-' and '_'"
               | not (labelWord b.box_label)
               ]

    zoneOf :: DnsSeed -> CloudDns.ManagedZone
    zoneOf d = CloudDns.ManagedZone d.dns_zone (Project d.dns_project) d.dns_zone_dns_name ""

-- | A profile's sizes, and its instance count against the applications.
profileProblems :: [AppSeed] -> HardwareProfile -> [Text]
profileProblems apps p =
    concat
        [ ["the profile's " <> field <> " " <> showT n <> " is not positive" | (field, Just n) <- sizes, n <= 0]
        , [ "application " <> quoted app.app_name <> ": the profile runs " <> showT n <> " instances of each application, it declares " <> showT (length app.app_instances)
          | Just n <- [p.profile_app_instance_count]
          , n > 0
          , app <- apps
          , length app.app_instances /= n
          ]
        ]
  where
    sizes =
        [ ("profile_bouncer_max_client_conn", p.profile_bouncer_max_client_conn)
        , ("profile_bouncer_default_pool_size", p.profile_bouncer_default_pool_size)
        , ("profile_app_instance_count", p.profile_app_instance_count)
        ]

{- | What the profile's 'Tier' refuses about where the instances run. A
machine is known by the name it is reached at ('inst_ssh_host', the members'
and bouncers' ssh hosts and the members' addresses): one machine under two
names is not noticed. Whether another deployment uses the machine cannot be
seen from one declaration. 'Shared', or no profile, refuses nothing.
-}
tierProblems :: ControlPlaneSeed -> [Text]
tierProblems cp = tierProblemsOn databaseMachines cp.cp_profile cp.cp_apps
  where
    pair = cp.cp_pair
    databaseMachines =
        nub $
            concat [[m.member_host, Pair.memberSshHost m] | m <- [pair.pair_a, pair.pair_b]]
                <> map Pair.bouncer_ssh_host pair.pair_bouncers

-- | 'tierProblems', given the database's machines by the names they are reached at.
tierProblemsOn :: [Text] -> Maybe HardwareProfile -> [AppSeed] -> [Text]
tierProblemsOn databaseMachines profile apps = case (.profile_tier) <$> profile of
    Just Dedicated ->
        [ "tier dedicated: " <> Text.intercalate ", " names <> " share the machine " <> quoted h
        | (h, names) <- Map.toList byHost
        , length names > 1
        ]
            <> [ "tier dedicated: " <> n <> " runs on " <> quoted h <> ", a machine of the database's"
               | (h, n) <- instances
               , h `elem` databaseMachines
               ]
    _ -> []
  where
    instances = sortOn fst [(i.inst_ssh_host, instanceNameOf app i) | app <- apps, i <- app.app_instances]
    byHost = Map.fromListWith (flip (<>)) [(h, [n]) | (h, n) <- instances]

repeated :: (Ord a) => [a] -> [a]
repeated xs = nub (sort (xs \\ nub xs))

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

showT :: Int -> Text
showT = Text.pack . show

port :: Int -> Bool
port p = p >= 1 && p <= 65535

nameWord :: Text -> Bool
nameWord t =
    not (Text.null t)
        && Text.length t <= 64
        && Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("._-" :: String)) t

appName :: Text -> Bool
appName t =
    not (Text.null t)
        && Text.length t <= 40
        && isAsciiLower (Text.head t)
        && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("_-" :: String)) t

labelWord :: Text -> Bool
labelWord t =
    not (Text.null t)
        && Text.length t <= 20
        && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("_-" :: String)) t

accountName :: Text -> Bool
accountName t =
    not (Text.null t)
        && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("_-" :: String)) t
        && Text.head t /= '-'

hostName :: Text -> Bool
hostName t =
    not (Text.null t)
        && Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` (".-:" :: String)) t
        && Text.head t /= '-'

plainPath :: FilePath -> Bool
plainPath p = take 1 p == "/" && all (`notElem` ("\n\r" :: String)) p
