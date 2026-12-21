{- | The Patroni variant's etcd (@cp_etcd@): the cluster's DCS deployed with
the rest of the control plane, over TLS, instead of taken as running at
'cluster_etcd_hosts' over plain HTTP.

* __Each etcd machine__ is a self-call ('PatroniEtcdTarget'), running the
  existing builtin ("Salmon.Builtin.Nodes.Etcd") with Debian's
  @etcd-server@ and @etcd-client@: a founder ('em_join' absent) as
  'Etcd.Seed' (@initial-cluster-state: new@, behind the builtin's seed guard,
  which refuses to found a second cluster beside a running one that does
  not list the member), a newcomer as 'Etcd.Join' (@etcdctl member add@
  through a founder that answers, then @existing@). Every member renders the
  same configuration but for its name, its addresses and its phase.
* __The calls are chained__: founders in declaration order, then the
  newcomer, each after the previous one. A member's @up@ waits for its own
  endpoint's health when another member answers
  ('Etcd.WaitForHealthIfOthersAnswer'); and the first founder of a new
  cluster, which nobody answers, does not wait for a quorum only the next
  call can bring.
* __A membership change restarts every running member once, rolling__
  (feature @3ab5b375@, the owner's answer: accepted). A newcomer is in every
  member's @initial-cluster@, which etcd ignores once bootstrapped but the
  unit watches. The chain restarts them one at a time; the builtin's
  'Etcd.rollingRestart' restarts a healthy member only when the others keep
  a quorum without it (else it holds, then fails with nothing restarted)
  and returns only once it is healthy again, so the next call never finds
  two members down. Under @run up@ and the concurrent driver alike. Each
  such restart holds the cluster's etcd lock ('Etcd.withRestartLock', the
  owner's answer on PR 453), so a second driver waits for it.
* __Patroni__ is pointed at the founders, over TLS with its own client
  certificate ('cs_etcd_tls', the builtin's @pat_etcd_tls@), and every
  member's call waits for the last etcd call. Patroni learns the rest of the
  cluster from etcd's member list, so a newcomer changes no @patroni.yml@.
* __Quorum__: one newcomer per declaration, and none to a cluster of one
  founder (refused, 'etcdProblems'). Nothing removes a member, and nothing
  decides one is dead: a member dropped from the declaration is left in the
  cluster, and every remaining member's @check@ reports it as unexpected.
* __Secrets__: every TLS file is a pre-provisioned path; the key files are
  only given to the user reading them (@0600@), never read here.

Without @cp_etcd@ none of this exists: 'ppl_etcd' and 'cs_etcd_tls' are
absent from the directive, and every file, @ref@, @help@ and @note@ is what
it was.
-}
module ControlPlane.Patroni.Etcd (
    defaultEtcdClientPort,
    defaultEtcdPeerPort,
    defaultEtcdDataDir,
    defaultEtcdConfigFile,
    defaultEtcdUser,
    defaultEtcdReadyTimeoutSeconds,
    etcdMembersOf,
    etcdPatroniHosts,
    etcdPatroniTls,
    plannedEtcds,
    etcdSetupOf,
    etcdConfigOf,
    etcdPhaseOf,
    builtinTls,
    etcdProblems,
    etcdTargetOp,
    etcdOptions,
    etcdPackages,
) where

import Control.Exception (throwIO)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text

import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Etcd as Etcd
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter (reportPrint)

import ControlPlane.Gen (accountName, hostName, labelWord, plainPath, port, quoted, repeated, showT)
import ControlPlane.Patroni.Seed
import ControlPlane.Spec

defaultEtcdClientPort :: Int
defaultEtcdClientPort = 2379

defaultEtcdPeerPort :: Int
defaultEtcdPeerPort = 2380

{- | Not @\/var\/lib\/etcd@ itself: Debian's @etcd-server@ starts a default
instance at installation, and a data directory holding /its/ member would
pass for this member bootstrapped (the seed guard would not even ask).
-}
defaultEtcdDataDir :: FilePath
defaultEtcdDataDir = "/var/lib/etcd/salmon"

defaultEtcdConfigFile :: FilePath
defaultEtcdConfigFile = "/etc/etcd/salmon-etcd.yml"

-- | The user Debian's @etcd-server@ makes.
defaultEtcdUser :: Text
defaultEtcdUser = "etcd"

defaultEtcdReadyTimeoutSeconds :: Int
defaultEtcdReadyTimeoutSeconds = 120

-- | Every member, as every member's configuration lists it, in declaration order.
etcdMembersOf :: EtcdSeed -> [EtcdMemberSpec]
etcdMembersOf e =
    [ EtcdMemberSpec
        { ems_name = m.em_name
        , ems_address = fromMaybe m.em_ssh_host m.em_address
        , ems_join = fromMaybe False m.em_join
        }
    | m <- e.etcd_members
    ]

{- | Patroni's @etcd3.hosts@: the founders' client addresses, in declaration
order. Not the newcomers: Patroni reads the cluster's member list itself, and
leaving them out is what keeps a newcomer from changing every member's
@patroni.yml@.
-}
etcdPatroniHosts :: EtcdSeed -> [Text]
etcdPatroniHosts e = [hostPort m.ems_address (clientPort e) | m <- etcdMembersOf e, not m.ems_join]

etcdPatroniTls :: EtcdSeed -> TlsPaths
etcdPatroniTls e = tlsPaths e.etcd_patroni_tls

tlsPaths :: TlsSeed -> TlsPaths
tlsPaths t = TlsPaths{tp_ca = t.tls_ca_file, tp_cert = t.tls_cert_file, tp_key = t.tls_key_file}

builtinTls :: TlsPaths -> Etcd.TlsFiles
builtinTls t = Etcd.TlsFiles{Etcd.tls_ca = t.tp_ca, Etcd.tls_cert = t.tp_cert, Etcd.tls_key = t.tp_key}

clientPort :: EtcdSeed -> Int
clientPort e = fromMaybe defaultEtcdClientPort e.etcd_client_port

peerPort :: EtcdSeed -> Int
peerPort e = fromMaybe defaultEtcdPeerPort e.etcd_peer_port

-- | What the named member's machine evaluates.
etcdSetupOf :: Text -> EtcdSeed -> Text -> EtcdSetup
etcdSetupOf scope e name =
    EtcdSetup
        { eset_scope = scope
        , eset_member = name
        , eset_members = etcdMembersOf e
        , eset_client_port = clientPort e
        , eset_peer_port = peerPort e
        , eset_cluster_token = fromMaybe scope e.etcd_cluster_token
        , eset_data_dir = fromMaybe defaultEtcdDataDir e.etcd_data_dir
        , eset_config_file = fromMaybe defaultEtcdConfigFile e.etcd_config_file
        , eset_user = fromMaybe defaultEtcdUser e.etcd_user
        , eset_peer_tls = tlsPaths e.etcd_peer_tls
        , eset_server_tls = tlsPaths e.etcd_server_tls
        , eset_ready_timeout_seconds = fromMaybe defaultEtcdReadyTimeoutSeconds e.etcd_ready_timeout_seconds
        }

{- | The calls, in the order they are chained: the founders in declaration
order, then the newcomers (one at most; 'etcdProblems').
-}
plannedEtcds :: Text -> EtcdSeed -> [PlannedEtcd]
plannedEtcds scope e =
    [ PlannedEtcd
        { pet_name = m.em_name
        , pet_ssh_user = m.em_ssh_user
        , pet_ssh_host = m.em_ssh_host
        , pet_setup = etcdSetupOf scope e m.em_name
        }
    | m <- founders <> newcomers
    ]
  where
    founders = [m | m <- e.etcd_members, not (fromMaybe False m.em_join)]
    newcomers = [m | m <- e.etcd_members, fromMaybe False m.em_join]

etcdPhaseOf :: EtcdMemberSpec -> Etcd.Phase
etcdPhaseOf m = if m.ems_join then Etcd.Join else Etcd.Seed

-- | The builtin's configuration for one member of a setup.
etcdConfigOf :: EtcdSetup -> EtcdMemberSpec -> Etcd.EtcdConfig
etcdConfigOf s self =
    Etcd.EtcdConfig
        { Etcd.etcd_self = member self
        , Etcd.etcd_cluster = map member s.eset_members
        , Etcd.etcd_cluster_token = s.eset_cluster_token
        , Etcd.etcd_data_dir = s.eset_data_dir
        , Etcd.etcd_config_file = s.eset_config_file
        , Etcd.etcd_user = s.eset_user
        , Etcd.etcd_client_tls = builtinTls s.eset_server_tls
        , Etcd.etcd_peer_tls = builtinTls s.eset_peer_tls
        , Etcd.etcd_ready_timeout_seconds = s.eset_ready_timeout_seconds
        }
  where
    member :: EtcdMemberSpec -> Etcd.Member
    member m =
        Etcd.Member
            { Etcd.member_name = m.ems_name
            , Etcd.member_peer_url = "https://" <> hostPort m.ems_address s.eset_peer_port
            , Etcd.member_client_url = "https://" <> hostPort m.ems_address s.eset_client_port
            }

hostPort :: Text -> Int -> Text
hostPort h p
    | ":" `Text.isInfixOf` h = "[" <> h <> "]:" <> showT p
    | otherwise = h <> ":" <> showT p

{- | Everything wrong with an etcd declaration. The second argument is what
the rest of the tier occupies: @(ssh host, port, what)@ for every port the
declaration already puts on a machine.
-}
etcdProblems :: [(Text, Int, Text)] -> ClusterSeed -> EtcdSeed -> [Text]
etcdProblems occupied c e =
    concat
        [ [ "cp_etcd is declared, so cluster_etcd_hosts must be empty (the Patroni members are pointed at the declared etcd members): "
                <> Text.intercalate ", " (map quoted c.cluster_etcd_hosts)
          | not (null c.cluster_etcd_hosts)
          ]
        , ["cp_etcd has no member" | null e.etcd_members]
        , concatMap memberProblems e.etcd_members
        , ["two etcd members named " <> quoted n | n <- repeated (map (.em_name) e.etcd_members)]
        , ["two etcd members at " <> quoted a | a <- repeated (map (.ems_address) members)]
        , [ "cp_etcd: more than one member joins (" <> Text.intercalate ", " (map quoted joining) <> "): add etcd members one at a time, each counts in the quorum before it has started"
          | length joining > 1
          ]
        , [ "cp_etcd: the member " <> quoted n <> " joins, but no member founds the cluster"
          | null founders
          , n <- take 1 joining
          ]
        , [ "cp_etcd: the member " <> quoted n <> " joins a cluster of one founder: until it has started, the cluster of two has no quorum. Found the cluster with it instead (no em_join), or with three founders"
          | length founders == 1
          , n <- take 1 joining
          ]
        , [field <> " " <> showT p <> " is not a port" | (field, Just p) <- [("etcd_client_port", e.etcd_client_port), ("etcd_peer_port", e.etcd_peer_port)], not (port p)]
        , ["etcd_client_port and etcd_peer_port are both " <> showT (clientPort e) | clientPort e == peerPort e]
        , [ "the etcd member " <> quoted m.em_name <> "'s " <> what <> " port " <> showT p <> " is " <> other <> "'s too, on " <> quoted m.em_ssh_host
          | m <- e.etcd_members
          , (what, p) <- [("client", clientPort e), ("peer", peerPort e)]
          , (h, q, other) <- occupied
          , h == m.em_ssh_host
          , p == q
          ]
        , ["cp_etcd: etcd_cluster_token " <> quoted t <> " is not made of letters, digits, '.', '_' and '-'" | Just t <- [e.etcd_cluster_token], not (tokenWord t)]
        , ["cp_etcd: etcd_user " <> quoted u <> " is not a user name" | Just u <- [e.etcd_user], not (accountName u)]
        , ["cp_etcd: etcd_ready_timeout_seconds " <> showT n <> " is not positive" | Just n <- [e.etcd_ready_timeout_seconds], n <= 0]
        , [ "cp_etcd: " <> field <> " " <> quoted (Text.pack d) <> " is not an absolute path"
          | (field, Just d) <- [("etcd_data_dir", e.etcd_data_dir), ("etcd_config_file", e.etcd_config_file)]
          , not (plainPath d)
          ]
        , [ "cp_etcd: etcd_data_dir " <> quoted (Text.pack d) <> " is etcd's packaged default directory (it may hold the packaged instance's own member)"
          | Just d <- [e.etcd_data_dir]
          , stripSlash d `elem` ["/var/lib/etcd", "/var/lib/etcd/default"]
          ]
        , [ "cp_etcd: " <> field <> " " <> quoted (Text.pack f) <> " is not an absolute path"
          | (prefix, t) <- [("etcd_peer_tls", e.etcd_peer_tls), ("etcd_server_tls", e.etcd_server_tls), ("etcd_patroni_tls", e.etcd_patroni_tls)]
          , (field, f) <- [(prefix <> ".tls_ca_file", t.tls_ca_file), (prefix <> ".tls_cert_file", t.tls_cert_file), (prefix <> ".tls_key_file", t.tls_key_file)]
          , not (plainPath f)
          ]
        , [ "cp_etcd: etcd_patroni_tls.tls_key_file is an etcd member's key file too (" <> quoted (Text.pack e.etcd_patroni_tls.tls_key_file) <> "): it is given to postgres on a member and to etcd on an etcd machine"
          | e.etcd_patroni_tls.tls_key_file `elem` [e.etcd_peer_tls.tls_key_file, e.etcd_server_tls.tls_key_file]
          ]
        ]
  where
    members = etcdMembersOf e
    joining = [m.ems_name | m <- members, m.ems_join]
    founders = [m.ems_name | m <- members, not m.ems_join]

    memberProblems :: EtcdMemberSeed -> [Text]
    memberProblems m =
        concat
            [ [who <> "the name is not lower-case letters, digits, '-' and '_'" | not (labelWord m.em_name)]
            , [who <> "the ssh user " <> quoted m.em_ssh_user <> " is not a user name" | not (accountName m.em_ssh_user)]
            , [who <> "the ssh host " <> quoted m.em_ssh_host <> " is not a host" | not (hostName m.em_ssh_host)]
            , [who <> "the address " <> quoted a <> " is not a host" | Just a <- [m.em_address], not (hostName a)]
            ]
      where
        who = "etcd member " <> quoted m.em_name <> ": "

    tokenWord t = not (Text.null t) && Text.all (\ch -> isAsciiLower ch || isAsciiUpper ch || isDigit ch || ch `elem` ("._-" :: String)) t

    stripSlash p
        | length p > 1 && last p == '/' = init p
        | otherwise = p

-------------------------------------------------------------------------------
-- On an etcd machine

{- | What the control plane's members ask of the builtin: the patient wait,
the data directory and key files owned, and the service check that sees a
unit file newer than the running unit (Debian's @etcd-server@ starts its
own @etcd.service@ at installation, which the plain check takes for this
member).
-}
etcdOptions :: Etcd.MemberOptions
etcdOptions = Etcd.MemberOptions{Etcd.mo_wait = Etcd.WaitForHealthIfOthersAnswer, Etcd.mo_own_files = True, Etcd.mo_fresh_unit = True}

-- | Debian's packages: the server (which makes the @etcd@ user) and @etcdctl@.
etcdPackages :: (Debian.Installer "etcd", Debian.Installer "etcdctl")
etcdPackages = (Debian.installWith "etcd-server", Debian.installWith "etcd-client")

{- | One etcd member: the builtin, founding or joining as the declaration
says. A directive naming a member the setup does not have refuses.
-}
etcdTargetOp :: EtcdSetup -> Op
etcdTargetOp s = case [m | m <- s.eset_members, m.ems_name == s.eset_member] of
    [m] ->
        let (server, client) = etcdPackages
         in Etcd.etcdMemberWith etcdOptions (etcdPhaseOf m) reportPrint Debian.systemctl server client (etcdConfigOf s m)
    _ ->
        op "patroni-control-plane-etcd" nodeps $ \actions ->
            actions
                { ref = mkRef "patroni-control-plane-etcd" (s.eset_scope, s.eset_member)
                , help = "etcd member " <> s.eset_member <> " of " <> s.eset_scope <> " (refused)"
                , notes = [refusal]
                , up = throwIO (userError (Text.unpack refusal))
                }
  where
    refusal = "the etcd of " <> s.eset_scope <> " has no single member named " <> s.eset_member
