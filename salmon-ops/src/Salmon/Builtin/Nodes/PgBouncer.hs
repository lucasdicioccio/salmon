{-# LANGUAGE ExplicitNamespaces #-}

{- | pgbouncer, configured to sit in front of one or more upstream Postgres
databases and pool connections for a set of client-facing users.

Deliberately decoupled from "Salmon.Builtin.Nodes.Postgres": callers pass
plain host\/port\/dbname\/user values and password files, so this module doesn't need
to know anything about how the upstream cluster/roles were provisioned (they
may not even be managed by salmon on this machine, e.g. a remote replica).
-}
module Salmon.Builtin.Nodes.PgBouncer where

import Salmon.Builtin.Extension
import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Nodes.Binary (Binary, justInstall)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Bwrap as Bwrap
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Haproxy as Haproxy
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import Salmon.Op.OpGraph (OpGraph (..), inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track
import Salmon.Reporter

import Control.Exception (throwIO)
import Data.Char (isDigit)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

import System.FilePath (takeDirectory, (</>))
import System.Exit (ExitCode (..))
import System.Process (proc)
import qualified System.Process.ByteString as ProcessBytes

-------------------------------------------------------------------------------

type DbAlias = Text

{- | The upstream Postgres database a client-facing alias is pooled against.

'UpstreamDb' is one host. 'UpstreamDbInOrder' is several hosts tried in
order, every one on the same port: it renders @host=a,b port=P dbname=D
load_balance_hosts=disable@, so PgBouncer keeps using the first host until a
server connection to it fails, then moves to the next (and stays there until
that one fails). Built by 'leaderUpstreamInOrder'; it needs PgBouncer
'loadBalanceHostsMinVersion' or later (see there), and 'UpstreamDb' renders
exactly what it did before the constructor existed.
-}
data UpstreamDb
    = UpstreamDb
        { upstream_host :: Text
        , upstream_port :: Int
        , upstream_dbname :: Text
        }
    | UpstreamDbInOrder
        { upstream_hosts :: [Text]
        -- ^ non-empty, tried in this order, all on 'upstream_port'.
        , upstream_port :: Int
        , upstream_dbname :: Text
        }
    deriving (Show)

{- | The upstream of a database that must reach whichever member of a Patroni
cluster leads: the HAProxy listener that asks each member @GET \/primary@
('Haproxy.Primary'), reached at @host@ (the listener's bind address may be
@*@, which is no address to connect to).

PgBouncer cannot route by itself: it takes a multi-host @host=a,b,c@ but
round-robins over it with no role check (or, with @load_balance_hosts=disable@,
keeps to one until it fails), and refuses libpq's @target_session_attrs@, so
a list of members would send writes to replicas. A list of routers is
another matter: see 'leaderUpstreamInOrder'.
The routed endpoint is the same text before and after a failover, so the ini
does not change and the bouncer is not restarted; HAProxy's
@on-marked-down shutdown-sessions@ closes the server connections to a demoted
leader, and the pool reconnects through the listener to the new one.

'Left' when the listener routes to anything else than the leader. Opt-in: an
'UpstreamDb' built directly renders as before.
-}
leaderUpstream :: Text -> Haproxy.Listener -> Text -> Either Text UpstreamDb
leaderUpstream host listener dbname
    | listener.listener_role /= Haproxy.Primary =
        Left ("listener " <> listener.listener_name <> " does not route to the leader (it asks " <> Haproxy.checkPath listener.listener_role <> ")")
    | Text.null host = Left "the listener's host is empty"
    | otherwise = Right (UpstreamDb host listener.listener_port dbname)

{- | 'leaderUpstream' through several routers (HAProxy boxes) that all
listen on the listener's port, tried in the given order
('UpstreamDbInOrder'): when the first is down, PgBouncer's next server
connection goes to the second, and so on.

This is not the member list 'leaderUpstream' warns about: every host here is
a router to the same leader, so trying them in turn never sends writes to a
replica. It is ordered (@load_balance_hosts=disable@) rather than PgBouncer's
default round robin, under which a host that is down fails its share of new
server connections (PgBouncer's documentation: "all hosts must be available
at all times"), and so that a bouncer keeps to one router while it answers.

One port for every host: PgBouncer 1.24 parses @port=5000,5001@ as @5000@
and @host=a:5000@ as a host name (observed, 1.24.1), so a list of routers on
different ports cannot be said; 'Left' when a host is empty, repeated, or
holds a comma, a space or a colon, and when the listener does not route to
the leader. One host renders as the same @host=@ list of one, with
@load_balance_hosts=disable@ (harmless, but not 'leaderUpstream''s bytes).
-}
leaderUpstreamInOrder :: [Text] -> Haproxy.Listener -> Text -> Either Text UpstreamDb
leaderUpstreamInOrder hosts listener dbname
    | listener.listener_role /= Haproxy.Primary =
        Left ("listener " <> listener.listener_name <> " does not route to the leader (it asks " <> Haproxy.checkPath listener.listener_role <> ")")
    | otherwise = routersInOrder hosts listener dbname

{- | 'leaderUpstreamInOrder' for reads: the same routers, tried in the same
order, on a listener that routes to replicas ('Haproxy.Replica',
'Haproxy.ReplicaWithin' or 'Haproxy.ReadOnly'), where each router spreads
the connections over whichever members pass its check. 'Left' when the
listener asks @\/primary@ (that is 'leaderUpstreamInOrder''s), and for the
same host lists.

Nothing more than a routing: a replica refuses writes, and what reads there
may be behind the leader (by at most the lag bound, with
'Haproxy.ReplicaWithin').
-}
replicaUpstreamInOrder :: [Text] -> Haproxy.Listener -> Text -> Either Text UpstreamDb
replicaUpstreamInOrder hosts listener dbname
    | listener.listener_role == Haproxy.Primary =
        Left ("listener " <> listener.listener_name <> " routes to the leader (it asks " <> Haproxy.checkPath listener.listener_role <> "), not to replicas")
    | otherwise = routersInOrder hosts listener dbname

routersInOrder :: [Text] -> Haproxy.Listener -> Text -> Either Text UpstreamDb
routersInOrder hosts listener dbname
    | null hosts = Left "no host to reach the listener at"
    | any Text.null hosts = Left "a listener's host is empty"
    | (h : _) <- [h | h <- hosts, Text.any (`elem` (", \t:" :: String)) h] =
        Left ("the listener's host " <> h <> " has a comma, a space or a colon (PgBouncer's host list takes bare names or IPv4 addresses)")
    | (h : _) <- repeatedHosts hosts = Left ("the listener's host " <> h <> " is listed twice")
    | otherwise = Right (UpstreamDbInOrder hosts listener.listener_port dbname)
  where
    repeatedHosts xs = [x | (i, x) <- zip [0 :: Int ..] xs, x `elem` take i xs]

{- | The first PgBouncer release with @load_balance_hosts@ (1.24.0, 2025-01-10:
"Add @load_balance_hosts@ parameter, to support /not/ load balancing between
hosts"), which 'UpstreamDbInOrder' renders. An older PgBouncer does not know
the key. Multi-host @host=@ itself is older (1.17.0) but round robin only.
-}
loadBalanceHostsMinVersion :: (Int, Int, Int)
loadBalanceHostsMinVersion = (1, 24, 0)

{- | The version on the first line of @pgbouncer --version@
(@PgBouncer 1.24.1@); 'Nothing' for anything else.
-}
parsePgBouncerVersion :: Text -> Maybe (Int, Int, Int)
parsePgBouncerVersion out = case Text.words (Text.takeWhile (/= '\n') out) of
    ("PgBouncer" : v : _) -> case Text.splitOn "." v of
        [a, b, c] -> (,,) <$> num a <*> num b <*> num c
        _ -> Nothing
    _ -> Nothing
  where
    num t
        | not (Text.null t) && Text.all isDigit t && Text.length t <= 6 = Just (read (Text.unpack t))
        | otherwise = Nothing

{- | A node that fails unless the installed PgBouncer (@\/usr\/sbin\/pgbouncer
--version@, after its install) is at least the given version. Its @check@
is the same question, so a satisfied node is skipped and an unsatisfied one
runs @up@, which throws with both versions (an install cannot be fixed from
here). Meant as an extra of 'setupUnit', so the service is not (re)started
on a file the binary would not load.
-}
versionAtLeast :: Track' (Binary "pgbouncer") -> (Int, Int, Int) -> Op
versionAtLeast pgbouncerBin wanted =
    op "pgbouncer-version-at-least" (deps [justInstall pgbouncerBin]) $ \actions ->
        actions
            { ref = mkRef "pgbouncer-version-at-least" (showVersion wanted)
            , help = "PgBouncer is " <> showVersion wanted <> " or later"
            , up = verdict >>= either (throwIO . userError . Text.unpack) pure
            , check = either Failure (const Success) <$> verdict
            }
  where
    verdict :: IO (Either Text ())
    verdict = do
        out <- Text.decodeUtf8Lenient <$> Binary.execDetached (proc "/usr/sbin/pgbouncer" ["--version"])
        pure $ case parsePgBouncerVersion out of
            Nothing -> Left ("pgbouncer --version did not say a version: " <> Text.strip (Text.takeWhile (/= '\n') out))
            Just v
                | v >= wanted -> Right ()
                | otherwise -> Left ("PgBouncer " <> showVersion v <> " is installed; " <> showVersion wanted <> " or later is needed")
    showVersion (a, b, c) = Text.intercalate "." (map (Text.pack . show) [a, b, c])

data BouncerDatabase
    = BouncerDatabase
    { bouncer_db_alias :: DbAlias
    -- ^ the name clients connect to through pgbouncer
    , bouncer_db_upstream :: UpstreamDb
    }
    deriving (Show)

{- | A client-facing user allowed to authenticate against pgbouncer, and
where its password comes from.

'AuthUserPasswordFile' is the one to use: the password is the content of a
pre-provisioned file, read when the auth file is rendered, that is at @up@
and @check@ time, never when the graph is built. The path is public (it may
be in a failure text); the content never is. Whatever the 'BouncerAuth',
the auth file is written @0600@ @postgres:postgres@ and the unit's watch
line is keyed (see 'userlistOwnership').

'AuthUser' carries the password itself, so it is in memory (and in the
directive, for a caller that builds one from JSON) from the moment the graph
is built, against the rule that secret bytes are read at @up@\/@check@
only. It is deprecated, not removed: an existing declaration with it renders
the auth file contents and the ini it always did (the file's mode and the
unit's watch line are every declaration's, see 'userlistOwnership').
-}
data AuthUser
    = AuthUser
        { auth_user :: Text
        , auth_password :: Text
        -- ^ cleartext, held from graph build on. Deprecated: see 'AuthUserPasswordFile'.
        }
    | AuthUserPasswordFile
        { auth_user :: Text
        , auth_password_file :: FilePath
        -- ^ a pre-provisioned file whose whole content is the password, read
        -- verbatim (a trailing newline is part of it, as
        -- @Salmon.Builtin.Nodes.Postgres.userPassFile@ reads the same kind of
        -- file to set the role's password), and as UTF-8.
        }

{-# DEPRECATED data AuthUser "AuthUser holds its password in cleartext from graph build on; use AuthUserPasswordFile, whose file is read at up/check time" #-}
{-# DEPRECATED auth_password "AuthUser holds its password in cleartext from graph build on; use AuthUserPasswordFile, whose file is read at up/check time" #-}

{- | The password of a user, as the auth file needs it: 'AuthUser''s own, or
'AuthUserPasswordFile''s file read now (call it at @up@\/@check@ time only).
A failure names the user and the path, never the content.
-}
userPassword :: AuthUser -> IO Text
userPassword (AuthUser _ password) = pure password
userPassword (AuthUserPasswordFile user path) = do
    bytes <- ByteString.readFile path
    case Text.decodeUtf8' bytes of
        -- the decoding error shows the offending byte: not repeated here
        Left _ -> throwIO (userError (Text.unpack ("pgbouncer auth file: the password file of user " <> user <> " (" <> Text.pack path <> ") is not UTF-8")))
        Right password -> pure password

data PoolMode
    = SessionPooling
    | TransactionPooling
    | StatementPooling
    deriving (Show)

poolModeTxt :: PoolMode -> Text
poolModeTxt SessionPooling = "session"
poolModeTxt TransactionPooling = "transaction"
poolModeTxt StatementPooling = "statement"

data BouncerConfig
    = BouncerConfig
    { bouncer_config_dir :: FilePath
    -- ^ e.g. \/etc\/pgbouncer
    , bouncer_listen_addr :: Text
    , bouncer_listen_port :: Int
    , bouncer_databases :: [BouncerDatabase]
    , bouncer_users :: [AuthUser]
    , bouncer_pool_mode :: PoolMode
    , bouncer_max_client_conn :: Int
    , bouncer_default_pool_size :: Int
    , bouncer_server_login_retry :: !(Maybe Int)
    -- ^ @server_login_retry@, in seconds: how long pgbouncer waits after a
    -- failed server connection before the next attempt. With a host list
    -- under @load_balance_hosts=disable@ ('UpstreamDbInOrder') that wait is
    -- what a dead first host costs before the next one is tried. 'Nothing'
    -- renders no line (pgbouncer's default, 15 s), which is what every
    -- declaration rendered before this field existed. Strict, like
    -- 'bouncer_auth'.
    , bouncer_admin_users :: [Text]
    -- ^ users allowed on the admin console (database @pgbouncer@), which is
    -- how anything moves traffic without restarting: @PAUSE@, @RELOAD@,
    -- @RESUME@, and the @SHOW@s that say where clients are being sent. They
    -- authenticate like any other user, so each one also belongs in
    -- 'bouncer_users'.
    , bouncer_routing_file :: Maybe FilePath
    -- ^ a second config file, pulled in with @%include@, for databases whose
    -- upstream is somebody else's to decide -- a pair's routing, say
    -- (@SreBox.PostgresPair@).
    --
    -- It exists so that ownership is divisible. This node owns the service
    -- and the static configuration, and watches those files, so that a
    -- change to them is noticed and applied -- by a restart. Traffic must
    -- not move that way: a restart drops every client this process exists to
    -- hold. So the routing file is deliberately /not/ watched, and whoever
    -- owns it applies a change the gentle way, through the admin console.
    -- It must exist before the service starts, since pgbouncer refuses a
    -- missing include.
    , bouncer_auth :: !BouncerAuth
    -- ^ how clients authenticate and what the auth file holds. 'Md5Auth' is
    -- what every declaration rendered before this field existed. Strict, so
    -- a record construction that leaves it out is a compile error rather
    -- than a warning and a crash when the ini is rendered.
    , bouncer_stats_users :: ![Text]
    -- ^ @stats_users@: users allowed on the admin console for its read-only
    -- @SHOW@s only (a metrics exporter, say). Like 'bouncer_admin_users',
    -- each one authenticates from the auth file, so it also belongs in
    -- 'bouncer_users'. Empty renders no line (every declaration before the
    -- field). Strict, as 'bouncer_auth'.
    , bouncer_ignore_startup_parameters :: ![Text]
    -- ^ @ignore_startup_parameters@: startup parameters a client may send
    -- and pgbouncer then ignores instead of refusing the connection. Go's
    -- @lib\/pq@ (hence @pgbouncer_exporter@) always sends
    -- @extra_float_digits@, which pgbouncer 1.24 refuses unless listed
    -- here ('exporterStartupParameters'). Empty renders no line. Strict, as
    -- 'bouncer_auth'.
    }

{- | The startup parameters a @pgbouncer_exporter@ (built on Go's @lib\/pq@)
sends that pgbouncer refuses by default: without
@ignore_startup_parameters = extra_float_digits@ the exporter's first ping
fails with @unsupported startup parameter: extra_float_digits@ (observed,
pgbouncer 1.24.1 and Debian trixie's exporter 0.10.2), and it exits.
-}
exporterStartupParameters :: [Text]
exporterStartupParameters = ["extra_float_digits"]

{- | How pgbouncer authenticates its clients, and so what its @auth_file@
holds -- which also decides how it can log in to the upstream.

PgBouncer logs in to Postgres as the client's user with what the auth file
holds for that user. An md5 hash can answer an md5 challenge and nothing
else, so 'Md5Auth' works only against a @pg_hba.conf@ line that says @md5@
(which, to Postgres, also means "or SCRAM if the role's password is stored
that way" -- but pgbouncer's answer is md5 either way). Since Postgres 14
the default is @scram-sha-256@, and there the server asks for SCRAM and
pgbouncer fails with @wrong password type@ (Postgres 17 and pgbouncer 1.24.1,
reproduced in @Test.PgBouncerScramSpec@).

'ScramAuth' is the fix, opt-in because it changes what a declaration renders
(the ini, the auth file and the unit file, so the next pass restarts the
bouncer once). The auth file holds each user's password in cleartext, not a
SCRAM verifier: pgbouncer can log in with a SCRAM verifier only when it is
byte-for-byte the one the server stores (same salt, same iterations, not
merely the same password), and this module does not know how the role's
password was set. With the cleartext it answers whatever the server asks,
@scram-sha-256@ or @md5@. Hence, for 'ScramAuth':

* @auth_type = scram-sha-256@: clients authenticate to pgbouncer with SCRAM
  (libpq 10 or later), never md5.
* the auth file holds cleartext; like every auth file here it is created
  @0600@ @postgres:postgres@ and watched with the keyed line
  ('userlistOwnership').

A password or user name holding a newline (or a NUL) cannot be written in
pgbouncer's auth file format; @up@ throws, naming the user and not the
password. A double quote is written doubled, which is the format's escape.
-}
data BouncerAuth
    = -- | @auth_type = md5@, the auth file holds md5 hashes (@0600@,
      -- @postgres@: an md5 hash answers pgbouncer's md5 challenge, so it is
      -- password-equivalent there); needs an @md5@ upstream hba line.
      Md5Auth
    | -- | @auth_type = scram-sha-256@, the auth file holds cleartext
      -- passwords (@0600@, @postgres@); works against an @md5@ or a
      -- @scram-sha-256@ upstream hba line.
      ScramAuth
    | -- | @auth_type = scram-sha-256@ with @auth_user@ and @auth_query@: a
      -- user who is not in the auth file is looked up in Postgres (see
      -- 'AuthQuery'), so no password of such a user is stored here.
      AuthQueryAuth !AuthQuery
    deriving (Eq, Show)

{- | PgBouncer's @auth_query@ mode: pgbouncer asks Postgres for the SCRAM
verifier of a user who is not in its auth file, logged in as a dedicated
lookup role ('auth_query_user'), and authenticates the client against it.
It then logs in to the upstream as that user with the keys the client's own
SCRAM exchange gave it (pgbouncer's SCRAM pass-through), which works because
the verifier is the server's own. So no per-user password, verifier or hash
is stored by salmon or in pgbouncer's files: only the lookup role's
password, in the auth file, as under 'ScramAuth' (cleartext, @0600@
@postgres:postgres@, the unit's watch line keyed).

That password is the content of a pre-provisioned file
('auth_query_password_file'), read verbatim (no trailing newline: the auth
file cannot hold one) when the auth file is rendered, at @up@\/@check@ time
only. The same file can set the role's password in Postgres
(@Salmon.Builtin.Nodes.PgBouncer.AuthQuery.lookupRole@).

The query calls a @SECURITY DEFINER@ function, 'auth_query_schema'.'auth_query_function'
(@Salmon.Builtin.Nodes.PgBouncer.AuthQuery.lookupFunction@ creates it), which
gives back only SCRAM verifiers of non-superuser login roles whose
@VALID UNTIL@ has not passed, and which only the lookup role may run.
pgbouncer runs it in the database the client asked for, unless
'auth_query_dbname' names one @[databases]@ alias for every lookup (pgbouncer
1.20 or later); the function must exist in each database it runs in.

Clients use SCRAM to the bouncer (@auth_type = scram-sha-256@), and the
upstream hba must accept SCRAM for the client's user (Postgres 14+'s
default). A user in 'bouncer_users' is still authenticated from the auth
file, as under 'ScramAuth': the admin console's users must be there, since
pgbouncer's own database has nothing to query.

Opt-in: 'Md5Auth' and 'ScramAuth' render what they did. The names are
refused at @up@ (by the auth file node, so pgbouncer is not started on a
half-valid config) unless they are plain lower-case identifiers
('plainIdentifier'), since they are written unquoted into the ini.
-}
data AuthQuery
    = AuthQuery
    { auth_query_user :: Text
    -- ^ the lookup role pgbouncer logs in as (@auth_user@); it must not be a
    -- superuser, and must not be in 'bouncer_users'
    , auth_query_password_file :: FilePath
    -- ^ a pre-provisioned file whose whole content is that role's password
    , auth_query_dbname :: Maybe DbAlias
    -- ^ @auth_dbname@: the @[databases]@ alias whose upstream holds the
    -- function, for every lookup; 'Nothing' (pgbouncer's default) runs the
    -- query in the database the client connects to.
    , auth_query_schema :: Text
    , auth_query_function :: Text
    }
    deriving (Eq, Show)

{- | An 'AuthQuery' for this lookup role and password file, with the
function at @pgbouncer.salmon_user_lookup@ and no @auth_dbname@.

The schema is @pgbouncer@, the one pgbouncer's documentation uses; the
function's name is salmon's own, so a hand-made @pgbouncer.user_lookup@ is
left alone. A @pgbouncer@ schema that salmon did not create is refused,
not adopted (see @Salmon.Builtin.Nodes.PgBouncer.AuthQuery@).
-}
authQuery :: Text -> FilePath -> AuthQuery
authQuery user path = AuthQuery user path Nothing "pgbouncer" "salmon_user_lookup"

{- | The @auth_query@ line's query: the function, schema-qualified, called
with the user name. Its two columns are what pgbouncer reads (name, then
verifier); their names do not matter to it.
-}
authQuerySql :: AuthQuery -> Text
authQuerySql aq = "SELECT usename, passwd FROM " <> aq.auth_query_schema <> "." <> aq.auth_query_function <> "($1)"

{- | A name written unquoted in the ini and in SQL: a lower-case letter or
@_@, then lower-case letters, digits or @_@, at most 63 bytes (Postgres's
identifier length).
-}
plainIdentifier :: Text -> Bool
plainIdentifier t =
    case Text.uncons t of
        Just (c, rest) -> (c == '_' || isLower c) && Text.all (\x -> x == '_' || isLower x || (x >= '0' && x <= '9')) rest && Text.length t <= 63
        Nothing -> False
  where
    isLower x = x >= 'a' && x <= 'z'

{- | What is wrong with an 'AuthQuery' in this config, if anything: a name
that is not a 'plainIdentifier', the lookup role also in 'bouncer_users', an
@auth_dbname@ that is no declared alias. No secret is involved, so the
texts name what they refuse.
-}
authQueryProblems :: BouncerConfig -> AuthQuery -> [Text]
authQueryProblems cfg aq =
    [ "pgbouncer auth_query: the " <> what <> " " <> name <> " is not a plain lower-case identifier"
    | (what, name) <- [("lookup user", aq.auth_query_user), ("schema", aq.auth_query_schema), ("function", aq.auth_query_function)] <> [("auth_dbname", n) | Just n <- [aq.auth_query_dbname]]
    , not (plainIdentifier name)
    ]
        <> [ "pgbouncer auth_query: the lookup user " <> aq.auth_query_user <> " is also in bouncer_users"
           | any (\u -> u.auth_user == aq.auth_query_user) cfg.bouncer_users
           ]
        <> [ "pgbouncer auth_query: auth_dbname " <> n <> " is not one of the declared databases"
           | Just n <- [aq.auth_query_dbname]
           , n `notElem` fmap (.bouncer_db_alias) cfg.bouncer_databases
           ]

authTypeTxt :: BouncerAuth -> Text
authTypeTxt Md5Auth = "md5"
authTypeTxt ScramAuth = "scram-sha-256"
authTypeTxt (AuthQueryAuth _) = "scram-sha-256"

configPath :: BouncerConfig -> FilePath
configPath cfg = cfg.bouncer_config_dir </> "pgbouncer.ini"

userlistPath :: BouncerConfig -> FilePath
userlistPath cfg = cfg.bouncer_config_dir </> "userlist.txt"

-------------------------------------------------------------------------------

{- | Renders @pgbouncer.ini@ and the @auth_file@ (@userlist.txt@): md5-hashed
passwords under 'Md5Auth', cleartext ones under 'ScramAuth' (see 'BouncerAuth').
-}
configFiles :: BouncerConfig -> Op
configFiles = configFilesAfter []

{- | 'configFiles' with the given nodes made dependencies of both files: the
ini and the auth file are each written only after them. 'setupUnit' passes
pgbouncer's install (feature @2ade0f8d@), for two reasons seen on a fresh
machine's first @run up@ (Debian trixie, the distribution's package; bookworm
and Ubuntu 24.04 through PGDG):

* the package ships @\/etc\/pgbouncer\/pgbouncer.ini@ as a conffile, so an
  install over an ini salmon already wrote stops at dpkg's prompt, which
  reads the detached stdin and fails (@end of file on stdin at conffile
  prompt@);
* the auth file is owned by @postgres@ ('userlistOwnership'), a user the
  package's dependencies create: written before the install, it fails with
  @getUserEntryForName: does not exist (no such user)@.

The shared directory is not ordered: creating @\/etc\/pgbouncer@ before the
package does is harmless.
-}
configFilesAfter :: [Op] -> BouncerConfig -> Op
configFilesAfter before cfg =
    op "pgbouncer-config" (deps [after iniFile, after userlistFile]) id
  where
    after file = foldl inject file before
    iniFile = FS.filecontentsInSharedDir $ FS.FileContents (configPath cfg) (renderIni cfg)
    userlistFile =
        (FS.filecontentsWith userlistOwnership fc){predecessors = deps [FS.sharedDir (FS.Directory (takeDirectory (userlistPath cfg)))]}
    -- 'IO' contents: rendered (and any password file read) at up/check time,
    -- and a file node gives no content-derived note for them.
    fc = FS.FileContents (userlistPath cfg) (render cfg.bouncer_users)
    render = case cfg.bouncer_auth of
        Md5Auth -> renderUserlist
        ScramAuth -> renderCleartextUserlist
        AuthQueryAuth aq -> renderAuthQueryUserlist cfg aq

{- | The auth file's owner and mode, under every 'BouncerAuth': readable by
pgbouncer's user alone, from the moment it exists ('FS.filecontentsWith';
writing it needs root, as writing to @\/etc\/pgbouncer@ already did). The
unit watches it with the keyed line ('Systemd.KeyedDigest', in 'setupUnit'),
never a plain SHA-256: the unit file is world-readable, and a plain digest
of the auth file lets any local user check guesses offline.

Every auth file holds something a client can log in with: cleartext under
'ScramAuth' and 'AuthQueryAuth', md5 hashes under 'Md5Auth' (an md5 entry
answers pgbouncer's md5 challenge, so it is password-equivalent there),
whatever the users' password source ('AuthUser' or 'AuthUserPasswordFile').
'Md5Auth' used to keep the process's default mode and the plain line; it
was tightened too (feature 68e61aeb), which rewrites an existing 'Md5Auth'
declaration's auth file (mode and owner, same bytes) and unit file (the
watch line), so each such bouncer restarts once.
-}
userlistOwnership :: FS.Ownership
userlistOwnership = FS.Ownership (Just "postgres") (Just "postgres") (Just 0o600)

renderIni :: BouncerConfig -> Text
renderIni cfg =
    Text.unlines $
        mconcat
            [
                [ "[databases]"
                ]
            , fmap renderDb cfg.bouncer_databases
            ,
                [ ""
                , "[pgbouncer]"
                , "listen_addr = " <> cfg.bouncer_listen_addr
                , "listen_port = " <> Text.pack (show cfg.bouncer_listen_port)
                , "auth_type = " <> authTypeTxt cfg.bouncer_auth
                , "auth_file = " <> Text.pack (userlistPath cfg)
                ]
            , authQueryLines
            ,
                [ "pool_mode = " <> poolModeTxt cfg.bouncer_pool_mode
                , "max_client_conn = " <> Text.pack (show cfg.bouncer_max_client_conn)
                , "default_pool_size = " <> Text.pack (show cfg.bouncer_default_pool_size)
                ]
            , ["server_login_retry = " <> Text.pack (show n) | Just n <- [cfg.bouncer_server_login_retry]]
            , ["admin_users = " <> Text.intercalate "," cfg.bouncer_admin_users | not (null cfg.bouncer_admin_users)]
            , ["stats_users = " <> Text.intercalate "," cfg.bouncer_stats_users | not (null cfg.bouncer_stats_users)]
            , ["ignore_startup_parameters = " <> Text.intercalate "," cfg.bouncer_ignore_startup_parameters | not (null cfg.bouncer_ignore_startup_parameters)]
            , maybe [] (\path -> ["", "%include " <> Text.pack path]) cfg.bouncer_routing_file
            ]
  where
    -- nothing unless 'AuthQueryAuth', so the other two render what they did
    authQueryLines = case cfg.bouncer_auth of
        AuthQueryAuth aq ->
            [ "auth_user = " <> aq.auth_query_user
            , "auth_query = " <> authQuerySql aq
            ]
                <> ["auth_dbname = " <> n | Just n <- [aq.auth_query_dbname]]
        _ -> []

    renderDb :: BouncerDatabase -> Text
    renderDb db = case db.bouncer_db_upstream of
        UpstreamDb host p dbname ->
            mconcat [db.bouncer_db_alias, " = host=", host, " port=", Text.pack (show p), " dbname=", dbname]
        UpstreamDbInOrder hosts p dbname ->
            mconcat [db.bouncer_db_alias, " = host=", Text.intercalate "," hosts, " port=", Text.pack (show p), " dbname=", dbname, " load_balance_hosts=disable"]

{- | @"user" "md5<hex(md5(password<>username))>"@ per entry, one per line —
pgbouncer's own md5 @auth_file@ format (matching Postgres's md5 auth scheme).
An 'AuthUserPasswordFile''s file is read here, so at @up@\/@check@ time; its
content goes to @openssl@ on standard input, never in argv.
-}
renderUserlist :: [AuthUser] -> IO Text
renderUserlist users = Text.unlines <$> mapM renderUser users
  where
    renderUser :: AuthUser -> IO Text
    renderUser u = do
        password <- userPassword u
        h <- md5AuthHash password u.auth_user
        pure $ mconcat ["\"", u.auth_user, "\" \"", h, "\""]

{- | @"user" "password"@ per entry, one per line, a double quote doubled: the
cleartext form of pgbouncer's @auth_file@, for 'ScramAuth'. Run at @up@ and
@check@ time (it is the file node's 'IO' contents), so the bytes are never
in a note. Throws, naming the user only, on a newline or a NUL, which the
format cannot hold.
-}
renderCleartextUserlist :: [AuthUser] -> IO Text
renderCleartextUserlist users = Text.unlines <$> mapM renderUser users
  where
    renderUser :: AuthUser -> IO Text
    renderUser u
        | unwritable u.auth_user = throwIO (userError "pgbouncer auth file: a user name holds a newline or a NUL, which the auth file cannot hold")
        | otherwise = do
            password <- userPassword u
            if unwritable password
                then throwIO (userError (Text.unpack (unwritablePassword u)))
                else pure $ mconcat ["\"", quoteField u.auth_user, "\" \"", quoteField password, "\""]
    unwritable = Text.any (`elem` ['\n', '\r', '\0'])
    unwritablePassword :: AuthUser -> Text
    unwritablePassword (AuthUser user _) =
        "pgbouncer auth file: the password of user " <> user <> " holds a newline or a NUL, which the auth file cannot hold"
    unwritablePassword (AuthUserPasswordFile user path) =
        "pgbouncer auth file: the password file of user " <> user <> " (" <> Text.pack path <> ") holds a newline or a NUL, which the auth file cannot hold (the file is read verbatim: a trailing newline counts)"
    quoteField = Text.replace "\"" "\"\""

{- | The auth file under 'AuthQueryAuth': 'renderCleartextUserlist' of
'bouncer_users' and, last, the lookup role with its password file. Throws
first, before reading any file, when 'authQueryProblems' says the config is
not one to render (so the auth file node fails at @up@ and pgbouncer is not
set up on it).
-}
renderAuthQueryUserlist :: BouncerConfig -> AuthQuery -> [AuthUser] -> IO Text
renderAuthQueryUserlist cfg aq users =
    case authQueryProblems cfg aq of
        [] -> renderCleartextUserlist (users <> [AuthUserPasswordFile aq.auth_query_user aq.auth_query_password_file])
        problems -> throwIO (userError (Text.unpack (Text.intercalate "; " problems)))

md5AuthHash :: Text -> Text -> IO Text
md5AuthHash password username = do
    -- the password goes in as UTF-8 bytes, not in the locale's encoding
    -- (which under LANG=C throws on a non-ASCII password); the digest is hex.
    -- A failing openssl throws, as 'readProcess' did, without its output.
    (code, out, _err) <- ProcessBytes.readProcessWithExitCode "openssl" ["dgst", "-md5", "-r"] (Text.encodeUtf8 (password <> username))
    case code of
        ExitSuccess -> pure ()
        ExitFailure n -> throwIO (userError ("openssl dgst -md5 exited " <> show n))
    pure $ "md5" <> Text.takeWhile (/= ' ') (Text.decodeUtf8Lenient out)

-------------------------------------------------------------------------------

{- | Installs pgbouncer, renders its config, and runs it as a systemd service.

The ini and the userlist are 'Systemd.systemdServiceWatching'\'s watched
files, without which a changed upstream or a rotated password is written to
disk and never reaches the running process: the unit is untouched, so the
service node is skipped. Note that acting on such a change is a restart,
which drops the clients this process exists to hold on to -- a node that
means to move traffic should @PAUSE@ the bouncers, change the config, and
@RESUME@ them, rather than let this node notice on its own.

'bouncer_routing_file' is the seam for exactly that: it is included by the
ini and is /not/ watched here, so the node that owns it can move traffic
through the admin console without this one restarting the service underneath
it. See @SreBox.PostgresPair@, which owns one.
-}
setup :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "pgbouncer") -> BouncerConfig -> Op
setup = setupWith Systemd.noHardening

{- | 'setup' with 'hardening' applied to its unit. Opt-in: a declaration that
switches from 'setup' to this one changes @pgbouncer.service@'s bytes, so
the next pass rewrites the unit and restarts the service (dropping its
clients), once.
-}
setupHardened :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "pgbouncer") -> BouncerConfig -> Op
setupHardened = setupWith hardening

{- | 'setup' with both tiers of @specs\/service-sandboxing.md@ on its unit:
'sandboxedHardening' (systemd's directives, Tier A) and pgbouncer started
inside bwrap with 'sandbox' (Tier B); see 'sandboxedSystemdConfig'. Opt-in,
like 'setupHardened': switching a declaration to it rewrites
@pgbouncer.service@ and restarts the service once. The @bwrap@ install is a
dependency of the setup node, next to pgbouncer's.
-}
setupSandboxed :: Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "bwrap") -> Track' (Binary "pgbouncer") -> BouncerConfig -> Op
setupSandboxed r systemctl bwrapBin pgbouncerBin cfg =
    setupUnit [justInstall bwrapBin] (sandboxedSystemdConfig cfg) r systemctl pgbouncerBin cfg

-- | 'setup' with the given sandboxing on its unit ('systemdConfigWith').
setupWith :: Systemd.Hardening -> Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "pgbouncer") -> BouncerConfig -> Op
setupWith h r systemctl pgbouncerBin cfg =
    setupUnit [] (systemdConfigWith h cfg) r systemctl pgbouncerBin cfg

{- | The service node for a given unit, watching the ini and the userlist; the
extra ops are dependencies of the setup node, after the config files and
pgbouncer's install (none for 'setup' and 'setupHardened').

The unit is 'Systemd.systemdServiceWatchingFresh' (feature 27f85646): its
unit file stands on the ini and the userlist, so the watch line is computed
from what this pass wrote. With 'Systemd.systemdServiceWatchingWith' the line
could be computed before them, and a fresh turn-up wrote a unit watching
files that did not exist yet: the /second/ @run up@ then rewrote the unit and
restarted PgBouncer, dropping its clients (seen on three qemu guests,
"Test.PatroniControlPlaneVmsSpec"). The move renders the same nodes, refs,
@help@, @notes@ and bytes; the graph gains one edge, and a running bouncer is
restarted by it only when its unit file is newer than its start.
-}
setupUnit :: [Op] -> Systemd.Config -> Reporter Systemd.Report -> Track' (Binary "systemctl") -> Track' (Binary "pgbouncer") -> BouncerConfig -> Op
setupUnit extra unitCfg r systemctl pgbouncerBin cfg =
    Systemd.systemdServiceWatchingFresh Systemd.KeyedDigest [configPath cfg, userlistPath cfg] r systemctl trackConfig unitCfg
  where
    trackConfig :: Track' Systemd.Config
    -- the files wait for the install ('configFilesAfter'); the install stays
    -- a dependency of the setup node too, as it was
    trackConfig = Track $ \_ -> op "pgbouncer-setup" (deps ([configFilesAfter [justInstall pgbouncerBin] cfg, justInstall pgbouncerBin] <> extra)) id

{- | PgBouncer's sandboxing profile (phase 2 of @specs/service-sandboxing.md@),
for 'setupHardened'. Data, so a caller amends it with a record update.

What pgbouncer needs, under the ini 'renderIni' writes: it /reads/ the ini,
the auth file and the routing file (wherever they are: read-only is enough),
/listens/ on TCP and on a unix socket, and /connects/ to its upstreams over
TCP. It writes no file: 'renderIni' sets no @logfile@ (it logs to stderr,
hence the journal) and no @pidfile@ (that is for @-d@, and the unit runs it
in the foreground). Hence:

* @ProtectSystem=strict@, @ProtectHome=yes@: the whole tree read-only, home
  directories hidden. No @ReadWritePaths=@ is needed, since nothing is
  written outside @\/tmp@.
* @PrivateTmp=yes@: 'renderIni' sets no @unix_socket_dir@, so pgbouncer puts
  its socket in its compiled-in default, @\/tmp@, which @strict@ would make
  read-only (a refused bind). With a private @\/tmp@ the bind succeeds but
  __the socket is only visible inside the service__: local clients must use
  TCP. A caller that needs the socket shared sets @harden_private_tmp =
  False@ and @harden_read_write_paths = ["\/tmp"]@ instead.
* @NoNewPrivileges=yes@, and @CapabilityBoundingSet=@ empty: the owner's
  decision (2026-09-26) that PgBouncer starts from no capabilities. It runs
  as @postgres@ and needs none, unless told to listen below port 1024, which
  this profile does not allow (it would need @CAP_NET_BIND_SERVICE@ in the
  bounding set and as an ambient capability).
* @RestrictAddressFamilies=AF_UNIX AF_INET AF_INET6@: its listeners and its
  upstream connections. No @AF_NETLINK@: a host-name upstream still
  resolves (Debian's pgbouncer resolves with c-ares; hand-run, see below).
* @ProtectHostname=yes@, @PrivateIPC=yes@: it uses neither.

It does not join a network namespace or take @PrivateNetwork=@: clients and
upstreams are on the host's network.

Hand-run as a system unit (systemd in a podman container, Debian's
pgbouncer 1.24.1): it starts, serves the admin console and pools a query to
a Postgres upstream; @resources\/module-notes.md@ says what was and was not run.
-}
hardening :: Systemd.Hardening
hardening =
    Systemd.noHardening
        { Systemd.harden_protect_system = Just Systemd.ProtectStrict
        , Systemd.harden_protect_home = True
        , Systemd.harden_private_tmp = True
        , Systemd.harden_no_new_privileges = True
        , Systemd.harden_capability_bounding_set = Just []
        , Systemd.harden_restrict_address_families = ["AF_UNIX", "AF_INET", "AF_INET6"]
        , Systemd.harden_protect_hostname = True
        , Systemd.harden_private_ipc = True
        }

-- | The unit 'setup' writes (@pgbouncer.service@), unhardened ('Systemd.noHardening').
systemdConfig :: BouncerConfig -> Systemd.Config
systemdConfig = systemdConfigWith Systemd.noHardening

-- | The unit 'setupHardened' writes: 'systemdConfig' with 'hardening'.
hardenedSystemdConfig :: BouncerConfig -> Systemd.Config
hardenedSystemdConfig = systemdConfigWith hardening

{- | Tier A for a pgbouncer that also runs under 'sandbox': 'hardening'
without @ProtectHostname=yes@, whose UTS namespace 'sandbox' takes over
(@--unshare-uts@).

Not a choice of taste. @ProtectHostname=yes@ has systemd mount
@\/proc\/sys\/kernel\/hostname@ and @domainname@ read-only over the
service's procfs, and the kernel refuses a fresh procfs (bwrap's @--proc@,
needed by @--unshare-pid@) to a user namespace in which some procfs is
partly covered: the unit fails with @bwrap: Can't mount proc on \/proc:
Operation not permitted@, restarts, and gives up. Found by bisecting the
profile's directives under systemd 257 (Debian trixie); the other seven
compose with bwrap. @resources\/module-notes.md@ says what was run.
-}
sandboxedHardening :: Systemd.Hardening
sandboxedHardening = hardening{Systemd.harden_protect_hostname = False}

{- | Tier B for pgbouncer: bwrap's 'Bwrap.defaultBwrapConfig' (the tree
read-only, a fresh @\/dev@ and @\/proc@, the host's network,
@--die-with-parent@, @--new-session@) and:

* @\/tmp@ bound read-write onto itself: bwrap's read-only root covers the
  @\/tmp@ systemd gives the service, where pgbouncer puts its unix socket
  (see 'hardening'). The bind gives that same @\/tmp@ back, so whether the
  socket is private or shared stays Tier A's decision (@PrivateTmp=@).
* @--unshare-pid@: its own PID namespace, which no systemd directive gives
  (the reason Tier B exists, in the spec): pgbouncer sees only its sandbox's
  processes and can signal nothing outside it. systemd follows the service
  by its cgroup, so stopping still works: @KillMode=process@ signals bwrap,
  whose death takes the sandbox down (@--die-with-parent@, and pgbouncer is
  in a PID namespace whose init is gone).
* @--unshare-uts@: its own hostname namespace, in place of
  @ProtectHostname=@ (see 'sandboxedHardening').

The network is the host's: clients and upstreams are reached as before.
-}
sandbox :: Bwrap.BwrapConfig
sandbox =
    Bwrap.defaultBwrapConfig
        { Bwrap.bwrap_binds = [Bwrap.BindMount "/tmp" "/tmp" Bwrap.ReadWrite]
        , Bwrap.bwrap_unshare_pid = True
        , Bwrap.bwrap_uts = Bwrap.OwnUts Nothing
        }

{- | The unit 'setupSandboxed' writes: 'sandboxedHardening', and @ExecStart=@
is pgbouncer's command line run by 'Bwrap.bwrapExecutable' under 'sandbox'.
-}
sandboxedSystemdConfig :: BouncerConfig -> Systemd.Config
sandboxedSystemdConfig = systemdConfigWrapped sandboxedHardening (Bwrap.wrapStart Bwrap.bwrapExecutable sandbox)

-- | @pgbouncer.service@ with the given sandboxing; 'Systemd.noHardening' is 'systemdConfig'.
systemdConfigWith :: Systemd.Hardening -> BouncerConfig -> Systemd.Config
systemdConfigWith h = systemdConfigWrapped h id

-- | 'systemdConfigWith', its @ExecStart=@ passed through a wrapper ('id' for none).
systemdConfigWrapped :: Systemd.Hardening -> (Systemd.Start -> Systemd.Start) -> BouncerConfig -> Systemd.Config
systemdConfigWrapped h wrap cfg = Systemd.Config Systemd.System "/etc/systemd/system" "pgbouncer.service" unit svc install
  where
    unit :: Systemd.Unit
    unit = Systemd.Unit "PgBouncer (from Salmon)" "network-online.target"

    svc :: Systemd.Service
    svc = Systemd.Service Systemd.Simple "postgres" "postgres" "0022" start Systemd.OnFailure Systemd.Process cfg.bouncer_config_dir h

    start :: Systemd.Start
    start = wrap $ Systemd.Start "/usr/sbin/pgbouncer" [Text.pack (configPath cfg)]

    install :: Systemd.Install
    install = Systemd.Install "multi-user.target"
