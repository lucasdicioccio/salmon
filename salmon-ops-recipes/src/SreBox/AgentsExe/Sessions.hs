{-# LANGUAGE DeriveGeneric #-}

{- | Sessions of agents-exe in containers of their own, on the machine it runs
on: what "SreBox.AgentsExe" adds when a declaration has 'Sessions'.

agents-exe starts, snapshots, restores and removes the containers itself, with
the Podman of its own account. What is here is what that needs from the
machine:

* __the account__ ('accountReady'): a range of subordinate ids, and a systemd user manager
  that runs without a login. Nothing else on the machine is that account's;
* __the images__ ('images'), in the account's own store, as @localhost\/salmon\/NAME@. One
  built again takes the name: new sessions start from it, the containers and
  snapshots of the others do not change;
* __what the account may connect to__ ('guardRules'): a container connects as
  the account that owns it, so this is a netfilter rule on the account;
* __a limit on disk__ ('trimScript', every ten minutes): the oldest snapshots
  and stopped containers go first, and only those that carry agents-exe's label
  and agents-exe's kind of name.

= What a session can reach

The internet, any resolver (port 53), and what 'sessions_reach' names. Not
this machine: a container's own loopback is not the machine's, and the machine's
other addresses are refused, as are private and link-local networks (a cloud's
metadata service is on one). Its files are the image's and its own; of the machine it sees one
read-only directory, with the tool in it.

agents-exe itself runs as the same account, so the same is refused to it,
except the machine's loopback. An LLM service on a private network has to be in
'sessions_reach', and the sessions reach it too.

A template of one's own (@agent_template@) can ask agents-exe for more: a
directory of the machine, or the machine's network. Nothing here looks for that.
-}
module SreBox.AgentsExe.Sessions (
    -- * Declaration
    Sessions (..),
    Image (..),
    sessionsProblems,

    -- * Pure parts
    imageTag,
    containerfileOf,
    sandboxValue,
    sessionArguments,
    amongItsContainers,
    guardRules,
    accountDropIn,
    toolScript,
    trimScript,
    freeRange,

    -- * Paths
    toolPath,
    trimPath,

    -- * Nodes
    Report (..),
    Account (..),
    accountReady,
    images,
    tool,
    accountUnitFile,
    trimmed,
) where

import Control.Monad (forM_, unless, void, when)
import Data.Aeson (FromJSON (..), ToJSON (..), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Char as Char
import Data.List (group, sort)
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import GHC.Generics (Generic)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, (</>))
import System.Posix.User (getUserEntryForName, userID)
import System.Process (proc)
import System.Process.ByteString (readCreateProcessWithExitCode)
import qualified Data.Text.Encoding as Text
import Text.Read (readMaybe)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.Debian.Package (Package (..), deb)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Podman as Podman
import Salmon.Builtin.Nodes.RunAs (Invoker (..), Mechanism (..), RunAs (..), absoluteCwd, cleanEnv, settingEnv, withCwdPolicy, withEnvPolicy)
import qualified Salmon.Builtin.Nodes.Systemd as Systemd
import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref (mkRef)
import Salmon.Reporter

-------------------------------------------------------------------------------

data Sessions
    = Sessions
    { sessions_images :: [Image]
    , sessions_running :: Int
    -- ^ containers at once; a session beyond that is refused until one is idle
    , sessions_memory_mb :: Int
    -- ^ for one container
    , sessions_cpus :: Double
    -- ^ for one container
    , sessions_disk_mb :: Int
    -- ^ what containers and snapshots may take together, beside the images
    , sessions_reach :: [Text]
    -- ^ @ADDRESS:PORT@ (IPv4) on this machine or a private network that
    -- sessions, and agents-exe, may connect to
    }
    deriving (Eq, Show, Generic)

-- | Built or pulled: one of 'image_build' and 'image_pull'.
data Image
    = Image
    { image_name :: Text
    , image_build :: Maybe Text
    -- ^ the text of a Containerfile
    , image_containerfile :: Maybe FilePath
    -- ^ the file 'image_build' is read from where the declaration is made
    , image_pull :: Maybe Text
    -- ^ with its registry, e.g. @docker.io\/library\/ubuntu:24.04@
    }
    deriving (Eq, Show, Generic)

instance FromJSON Sessions where
    parseJSON = Aeson.withObject "sessions" $ \o -> Aeson.genericParseJSON (options 9) (Aeson.Object (o <> defaults))
      where
        defaults =
            case Aeson.object ["running" .= (4 :: Int), "memory_mb" .= (2048 :: Int), "cpus" .= (2 :: Int), "disk_mb" .= (10000 :: Int), "reach" .= ([] :: [Text])] of
                Aeson.Object d -> d
                _ -> mempty
instance ToJSON Sessions where toJSON = Aeson.genericToJSON (options 9)
instance FromJSON Image where parseJSON = Aeson.genericParseJSON (options 6)
instance ToJSON Image where toJSON = Aeson.genericToJSON (options 6)

options :: Int -> Aeson.Options
options n = Aeson.defaultOptions{Aeson.fieldLabelModifier = drop n, Aeson.rejectUnknownFields = True, Aeson.omitNothingFields = True}

-- | What is wrong with it; empty when it can be applied.
sessionsProblems :: Sessions -> [Text]
sessionsProblems s =
    mconcat
        [ ["\"sessions\" has no image" | null s.sessions_images]
        , ["the image " <> quoted x <> " is declared twice" | (x : _ : _) <- group (sort (map (.image_name) s.sessions_images))]
        , concatMap imageProblems s.sessions_images
        , ["sessions cannot be " <> tshow s.sessions_running <> " at once" | s.sessions_running < 1]
        , ["a session cannot run in " <> tshow s.sessions_memory_mb <> " MB of memory" | s.sessions_memory_mb < 64]
        , ["a session cannot run on " <> tshow s.sessions_cpus <> " processors" | not (s.sessions_cpus >= 0.1 && s.sessions_cpus <= 1024)]
        , ["sessions cannot be kept in " <> tshow s.sessions_disk_mb <> " MB of disk" | s.sessions_disk_mb < 100]
        , ["what sessions may reach is ADDRESS:PORT with an IPv4 address, not " <> quoted x | x <- s.sessions_reach, isNothing (addressPort x)]
        ]
  where
    quoted t = "\"" <> t <> "\""
    imageProblems :: Image -> [Text]
    imageProblems i =
        ["the image's name " <> quoted i.image_name <> " is not lowercase letters, digits or dashes, starting with a letter" | not (nameOk i.image_name)]
            <> ["the containerfile of " <> quoted i.image_name <> " was not read" | isJust i.image_containerfile, isNothing i.image_build]
            <> ["the image " <> quoted i.image_name <> " needs one of \"containerfile\", \"build\" (its text) and \"pull\"" | isNothing i.image_containerfile, isJust i.image_build == isJust i.image_pull]
            <> ["the image " <> quoted i.image_name <> " is both built and pulled" | isJust i.image_containerfile, isJust i.image_pull]
            <> ["the containerfile of " <> quoted i.image_name <> " is empty" | Just t <- [i.image_build], Text.null (Text.strip t)]
            <> ["the image to pull as " <> quoted i.image_name <> " is not REGISTRY/NAME, with a tag or a digest: " <> quoted p | Just p <- [i.image_pull], not (pullOk p)]
    nameOk t = Text.length t <= 40 && maybe False (Char.isAsciiLower . fst) (Text.uncons t) && Text.all (\c -> Char.isAsciiLower c || Char.isDigit c || c == '-') t
    pullOk p =
        let (registry, rest) = Text.breakOn "/" p
            named = snd (Text.breakOnEnd "/" p)
         in Text.any (`elem` (".:" :: String)) registry
                && Text.length rest > 1
                && Text.any (== ':') named
                && Text.all (\c -> Char.isAscii c && (Char.isAlphaNum c || c `elem` ("./:@_-" :: String))) p

-- | @10.0.0.5:8000@
addressPort :: Text -> Maybe (Text, Int)
addressPort t = case Text.splitOn ":" t of
    [address, port]
        | [_, _, _, _] <- octets, all isJust (map octet octets), Just n <- number port, n >= 1, n <= 65535 -> Just (address, n)
      where
        octets = Text.splitOn "." address
    _ -> Nothing
  where
    octet x = number x >>= \n -> if n <= 255 then Just n else Nothing
    number x
        | Text.null x || Text.length x > 5 || Text.any (not . Char.isDigit) x || (Text.length x > 1 && Text.isPrefixOf "0" x) = Nothing
        | otherwise = readMaybe (Text.unpack x) :: Maybe Int

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------

-- | What the image is called in the account's store.
imageTag :: Text -> Text
imageTag name = "localhost/salmon/" <> name <> ":latest"

-- | A pulled image is one built from nothing else, so that both are one kind.
containerfileOf :: Image -> Text
containerfileOf i = case (i.image_build, i.image_pull) of
    (Just t, _) -> t
    (_, Just p) -> "FROM " <> p <> "\n"
    _ -> ""

-- | agents-exe's @sessionSandbox@ for an agent on this image.
sandboxValue :: Sessions -> Text -> Aeson.Value
sandboxValue s image =
    Aeson.object
        [ "image" .= imageTag image
        , "workdir" .= ("/work" :: Text)
        , "net" .= ("private" :: Text)
        , "resources" .= Aeson.object ["cpus" .= s.sessions_cpus, "memoryMb" .= s.sessions_memory_mb]
        ]

{- | What @agents-exe serve@ gets. Not its own @--session-sandbox-disk-quota-mb@:
that one counts the base image again in every snapshot, frees nothing of
another session, and at the limit leaves containers running instead.
-}
sessionArguments :: Text -> Sessions -> [Text]
sessionArguments name s =
    ["--session-sandbox", "podman", "--session-sandbox-images", "localhost/salmon/*"]
        <> ["--session-sandbox-max-running", tshow s.sessions_running, "--session-sandbox-host-id", name]

{- | The service's command, in a scope of the account's own user manager. A
process may enter a control group only from below one its user owns, so
@podman exec@ is refused from the control group of a system service. The
process, its view of the files and its unit are the same; what it starts for a
container (@conmon@, the network) is not in the unit, so a restart leaves it alone.
-}
amongItsContainers :: (FilePath, [Text]) -> (FilePath, [Text])
amongItsContainers (program, args) = ("/usr/bin/systemd-run", ["--user", "--scope", "--quiet", "--collect", "--", Text.pack program] <> args)

{- | The part of the guard's table that is about the account's own connections
(its containers' are made by its processes). A chain of its own, entered for that account only: what the
kernel sends for nobody has no account to compare.
-}
guardRules :: Text -> Sessions -> [Text]
guardRules name s =
    [ "    chain account {"
    , "        ct state established,related accept"
    , "        oifname \"lo\" ip daddr 127.0.0.0/8 accept"
    , "        oifname \"lo\" ip6 daddr ::1 accept"
    , "        meta l4proto { tcp, udp } th dport 53 accept"
    ]
        <> ["        ip daddr " <> address <> " tcp dport " <> tshow port <> " accept" | (address, port) <- mapMaybe addressPort s.sessions_reach]
        <> [ "        fib daddr type local reject"
           , "        ip daddr { 10.0.0.0/8, 100.64.0.0/10, 169.254.0.0/16, 172.16.0.0/12, 192.168.0.0/16 } reject"
           , "        ip6 daddr { fc00::/7, fe80::/10, fec0::/10 } reject"
           , "    }"
           , "    chain output {"
           , "        type filter hook output priority -10; policy accept;"
           , "        meta skuid \"" <> name <> "\" jump account"
           , "    }"
           ]

{- | What the unit gets that depends on the account's number. The first Podman
command of a boot makes the namespace all later ones join; it is run here
outside the unit's view of the file system, because that view ends with the
unit and the containers do not.
-}
accountDropIn :: Account -> Int -> Text
accountDropIn a uid =
    Text.unlines
        [ "# written by salmon (SreBox.AgentsExe); edits are overwritten"
        , "[Unit]"
        , "Wants=user@" <> tshow uid <> ".service"
        , "After=user@" <> tshow uid <> ".service"
        , "[Service]"
        , "Environment=XDG_RUNTIME_DIR=" <> run_
        , "Environment=DBUS_SESSION_BUS_ADDRESS=unix:path=" <> run_ <> "/bus"
        , "ReadWritePaths=" <> run_
        , "ExecStartPre=+/usr/sbin/runuser -u " <> a.account_name <> " -- /usr/bin/env --chdir=" <> home <> " HOME=" <> home <> " XDG_RUNTIME_DIR=" <> run_ <> " /usr/bin/podman unshare /bin/true"
        , -- agents-exe takes up to 30 s to save the containers that run
          "TimeoutStopSec=90"
        ]
  where
    run_ = Text.pack (runtimeOf uid)
    home = Text.pack a.account_home

runtimeOf :: Int -> FilePath
runtimeOf uid = "/run/user/" <> show uid

{- | The one tool of a session: a script, run in the session's container.
@describe@ and @check@ run on the machine, when agents-exe loads the agent.
The image needs @sh@; the script is run by @bash@ where there is one.
-}
toolScript :: Text
toolScript =
    Text.unlines
        [ "#!/bin/sh"
        , "# written by salmon (SreBox.AgentsExe); edits are overwritten"
        , "case \"$1\" in"
        , "describe)"
        , "  cat <<'JSON'"
        , "{ \"protocol\": 2, \"slug\": \"bash\","
        , "  \"description\": \"Runs a shell script in this conversation's own container, in /work, and returns its output and exit code. Files stay for the whole conversation; processes do not.\","
        , "  \"args\": [ { \"name\": \"script\", \"description\": \"The script.\","
        , "              \"type\": \"string\", \"backing_type\": \"string\", \"arity\": \"single\", \"mode\": \"stdin\" } ],"
        , "  \"check\": true,"
        , "  \"process\": { \"mode\": \"oneshot\", \"output\": { \"framing\": \"chunks\" } },"
        , "  \"runtime\": {"
        , "    \"environment\": { \"HOME\": \"/root\", \"LC_ALL\": \"C.UTF-8\" },"
        , "    \"timeout\": { \"start\": 1800, \"stop\": 5 } } }"
        , "JSON"
        , "  ;;"
        , "check) echo '{\"ok\": true}' ;;"
        , "run)"
        , "  # never on the machine itself"
        , "  [ \"${AGENT_SANDBOX:-}\" = 1 ] || { echo 'not in a container' >&2; exit 1; }"
        , "  dir=$(mktemp -d) || exit 1"
        , "  cat > \"$dir/script\""
        , "  cd \"${AGENT_SANDBOX_WORKDIR:-/work}\" || exit 1"
        , "  shell=$(command -v bash || command -v sh)"
        , "  { \"$shell\" \"$dir/script\" < /dev/null 2>&1; echo $? > \"$dir/code\"; } | head -c 131072"
        , "  printf '\\n[exit code: %s]\\n' \"$(cat \"$dir/code\" 2> /dev/null || echo 'none, the output was cut')\""
        , "  rm -rf \"$dir\""
        , "  ;;"
        , "esac"
        ]

{- | Brings the containers and snapshots under the limit. An older snapshot of
a session goes before any session's newest, and the oldest first. Podman
refuses, without @--force@, what a container still uses.

A session whose newest snapshot went keeps its conversation, and says that its
container cannot be started until somebody chooses "discard" in agents-exe's
recovery, which starts it again from the image.
-}
trimScript :: Account -> Sessions -> Text
trimScript a s =
    Text.unlines
        [ "#!/bin/sh"
        , "# written by salmon (SreBox.AgentsExe); edits are overwritten"
        , "limit=" <> tshow s.sessions_disk_mb
        , "HOME=" <> Text.pack a.account_home <> " XDG_RUNTIME_DIR=/run/user/$(id -u)"
        , "export HOME XDG_RUNTIME_DIR"
        , "cd \"$HOME\" || exit 1"
        , "store=$HOME/.local/share/containers/storage"
        , "[ -d \"$store\" ] || exit 0"
        , "label='label=agents-exe.host=" <> a.account_name <> "'"
        , "uuid='[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}'"
        , "snapshot=\"^localhost/agents-exe/$uuid:snap_[0-9a-f]{12}$\""
        , ""
        , "# MB, without the layers of the images that are no snapshot. When Podman does"
        , "# not answer nothing is known, so nothing is removed."
        , "used() {"
        , "  listed=$(podman images --format '{{.Repository}}:{{.Tag}} {{.ID}}') || exit 1"
        , "  ids=$(printf '%s\\n' \"$listed\" | while read -r ref id; do printf '%s\\n' \"$ref\" | grep -qE \"$snapshot\" || printf '%s\\n' \"$id\"; done | sort -u)"
        , "  layers="
        , "  if [ -n \"$ids\" ]; then"
        , "    layers=$(podman image inspect --format '{{index .GraphDriver.Data \"UpperDir\"}}:{{index .GraphDriver.Data \"LowerDir\"}}' $ids) || exit 1"
        , "    layers=$(printf '%s\\n' \"$layers\" | tr ':' '\\n' | grep '^/' | sort -u)"
        , "  fi"
        , "  podman unshare sh -c '"
        , "    all=$(du -sxm \"$1\" | cut -f1); shift; kept=0"
        , "    if [ $# -gt 0 ]; then kept=$(du -cxm \"$@\") || exit 1; kept=$(echo \"$kept\" | tail -n 1 | cut -f1); fi"
        , "    [ -n \"$all\" ] && [ -n \"$kept\" ] && echo $((all - kept))' sh \"$store\" $layers || exit 1"
        , "}"
        , ""
        , "now=$(used) || exit 1"
        , "[ \"$now\" -gt \"$limit\" ] || exit 0"
        , "echo \"sessions take $now MB, over $limit\""
        , ""
        , "{"
        , "  podman images --filter \"$label\" --format '{{.Repository}}:{{.Tag}}' | grep -E \"$snapshot\" | while read -r ref; do"
        , "    at=$(podman image inspect --format '{{.Created.Unix}}' \"$ref\" < /dev/null) || continue"
        , "    session=${ref#localhost/agents-exe/}"
        , "    echo \"${session%%:*} $at image $ref\""
        , "  done"
        , "  podman ps -a --filter \"$label\" --filter status=exited --format '{{.Names}}' | grep -E \"^agents-$uuid$\" | while read -r ref; do"
        , "    at=$(podman container inspect --format '{{.State.FinishedAt.Unix}}' \"$ref\" < /dev/null) || continue"
        , "    echo \"${ref#agents-} $at container $ref\""
        , "  done"
        , "} | sort -k2,2nr | awk '{ print (seen[$1]++ ? 0 : 1), $2, $3, $4 }' | sort -k1,1n -k2,2n | while read -r _ _ kind ref; do"
        , "  now=$(used < /dev/null) || exit 1"
        , "  [ \"$now\" -gt \"$limit\" ] || exit 0"
        , "  podman \"$kind\" rm \"$ref\" < /dev/null > /dev/null 2>&1 && echo \"removed the $kind $ref\""
        , "done"
        , "now=$(used) || exit 1"
        , "[ \"$now\" -le \"$limit\" ] || echo \"still $now MB: the rest is in use\""
        ]

{- | The first 65536 ids above every range of these files
(@\/etc\/subuid@, @\/etc\/subgid@).
-}
freeRange :: [Text] -> (Int, Int)
freeRange files = (start, start + 65535)
  where
    start = maximum (100000 : [from + count | l <- concatMap Text.lines files, [_, f, c] <- [Text.splitOn ":" l], Just from <- [number f], Just count <- [number c]])
    number = readMaybe . Text.unpack . Text.strip

-------------------------------------------------------------------------------

libDir :: Text -> FilePath
libDir name = "/usr/local/lib" </> Text.unpack name

-- | Alone in its directory: agents-exe mounts that, read-only, in every container.
toolPath :: Text -> FilePath
toolPath name = libDir name </> "tools" </> "bash"

-- in a directory of its own: @run down@ removes the directory with the file, and
-- the binary is beside it
trimPath :: Text -> FilePath
trimPath name = libDir name </> "trim" </> "sessions"

data Report
    = RunPodman !Podman.Report
    | RunSystemd !Systemd.Report
    deriving (Show)

-- | agents-exe's: a name, and the directory its files and its Podman's store are in.
data Account
    = Account
    { account_name :: Text
    , account_home :: FilePath
    }
    deriving (Eq, Show)

uidOf :: Account -> IO Int
uidOf a = fromIntegral . userID <$> getUserEntryForName (Text.unpack a.account_name)

{- | The account can run Podman without root, and without anybody logged in.

@run down@ takes the user manager away, and with it whatever container still
runs. The subordinate ids stay: files in the store belong to them, and
another account must not get them.
-}
accountReady :: Op -> Account -> Op
accountReady made a =
    op "agents-podman-account" (deps (made : map (deb . Package) packages)) $ \x ->
        x
            { help = a.account_name <> " can run rootless podman"
            , notes = ["a range of subordinate ids, kept by run down", "a systemd user manager without a login"]
            , ref = mkRef "agents-podman-account" a.account_name
            , check = do
                mine <- mapM hasRange [subuid, subgid]
                lingers <- doesFileExist ("/var/lib/systemd/linger" </> name)
                there <- doesDirectoryExist . runtimeOf =<< uidOf a
                pure (if and (lingers : there : mine) then Success else Failure "the account cannot run containers yet")
            , up = do
                (from, to) <- freeRange <$> mapM rangesIn [subuid, subgid]
                forM_ [(subuid, "--add-subuids"), (subgid, "--add-subgids")] $ \(file, option) -> do
                    mine <- hasRange file
                    unless mine $ must "usermod" [option, tshow from <> "-" <> tshow to, a.account_name]
                must "loginctl" ["enable-linger", a.account_name]
                uid <- uidOf a
                must "systemctl" ["start", "user@" <> tshow uid <> ".service"]
            , down = do
                lingers <- doesFileExist ("/var/lib/systemd/linger" </> name)
                when lingers $ do
                    must "loginctl" ["disable-linger", a.account_name]
                    uid <- uidOf a
                    must "systemctl" ["stop", "user@" <> tshow uid <> ".service"]
            }
  where
    name = Text.unpack a.account_name
    -- slirp4netns: the network of rootless containers before Podman 5
    packages = ["podman", "uidmap", "passt", "slirp4netns", "catatonit", "dbus-user-session"]
    subuid = "/etc/subuid"
    subgid = "/etc/subgid"
    rangesIn file = doesFileExist file >>= \there -> if there then Text.readFile file else pure ""
    hasRange file = any ((a.account_name <> ":") `Text.isPrefixOf`) . Text.lines <$> rangesIn file

{- | The images, in the account's store. @run down@ removes them; the snapshots
made from them keep their layers.
-}
images :: Reporter Report -> Op -> Account -> Sessions -> [Op]
images r ready a s = [amendNode (quietDown i) (build i) `inject` ready | i <- s.sessions_images]
  where
    build :: Image -> Op
    build i = Podman.buildImageFrom (contramap RunPodman r) podman (containerfileOf i) (imageTag i.image_name)
    podman =
        withCwdPolicy (absoluteCwd a.account_home) . withEnvPolicy (settingEnv [("HOME", a.account_home)] (cleanEnv ["PATH"])) $
            Invoker Debian.podman (RunAsUser ViaRunuser (User.User a.account_name)) ignoreTrack
    -- without the user manager there is no Podman to ask, on a second run down
    quietDown :: Image -> Extension -> Extension
    quietDown i x =
        x
            { notes = x.notes <> maybe [] (\p -> ["from " <> p]) i.image_pull
            , down = do
                lingers <- doesFileExist ("/var/lib/systemd/linger" </> Text.unpack a.account_name)
                when lingers x.down
            }

-- | The tool's file.
tool :: Text -> Op
tool name = FS.filecontentsWith FS.noOwnership{FS.ownershipMode = Just 0o755} (FS.FileContents (toolPath name) toolScript)

-- | 'accountDropIn' in the unit's directory of drop-ins.
accountUnitFile :: Op -> Account -> FilePath -> Op
accountUnitFile ready a path = FS.filecontents (FS.FileContents path (accountDropIn a <$> uidOf a)) `inject` ready

-- | 'trimScript', every ten minutes.
trimmed :: Reporter Report -> Op -> Account -> Sessions -> Op
trimmed r ready a s = Job.scheduledJob (contramap RunSystemd r) Debian.systemctl ignoreTrack job [Job.OnCalendar "*:0/10"] `inject` script `inject` ready
  where
    script = FS.filecontentsWith FS.noOwnership{FS.ownershipMode = Just 0o755} (FS.FileContents (trimPath a.account_name) (trimScript a s))
    job =
        (Job.job (a.account_name <> "-trim") [Text.pack (trimPath a.account_name)])
            { Job.jobDescription = "keeps the containers of " <> a.account_name <> " under their limit on disk (salmon)"
            , Job.jobUser = Just a.account_name
            }

must :: FilePath -> [Text] -> IO ()
must program args = do
    (code, _, err) <- readCreateProcessWithExitCode (proc program (map Text.unpack args)) ""
    unless (code == ExitSuccess) $
        ioError (userError (program <> " " <> Text.unpack (Text.unwords args) <> " failed: " <> Text.unpack (Text.takeEnd 500 (Text.decodeUtf8Lenient err))))
