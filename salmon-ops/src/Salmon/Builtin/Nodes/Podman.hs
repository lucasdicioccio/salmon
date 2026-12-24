module Salmon.Builtin.Nodes.Podman where

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), CommandIO (..), Invoker, checkExitCode, invokerRef, untrackedInvokerExec, untrackedInvokerOutput, withBinary, withBinaryIO, withInvokerStdin)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Op.KeptAtShutdown (keptAtShutdown)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

import Control.Monad (void, when)
import qualified Data.ByteString.Char8 as ByteString
import Data.Char (isHexDigit)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import System.IO.Error (catchIOError)
import Text.Read (readMaybe)

import Control.Exception (Exception, bracket, throwIO)
import GHC.IO.Exception (ExitCode (..))
import GHC.IO.Handle (Handle, hClose)
import System.IO (openTempFile)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Process (ProcessHandle, StdStream (CreatePipe), waitForProcess)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess (..), proc)

-------------------------------------------------------------------------------
data Report
    = PullImage !Registry !Image !Binary.Report
    | BuildImage !FilePath !TagName !Binary.Report
    | BuildImageFrom !TagName !Binary.Report
    | PushImage !(Maybe AuthFile) !TagName !Binary.Report
    | PushImageById !(Maybe AuthFile) !ImageId !TagName !Binary.Report
    | -- | The manifest digest a 'pushImageId' push wrote at the destination.
      PushedImageDigest !TagName !ManifestDigest
    | LoginRegistry !AuthFile !Registry !Username
    | LogoutRegistry !AuthFile !Registry !Binary.Report
    | RunContainer !Registry !Image !ContainerName !RunOptions !Binary.Report
    | CreateNetwork !NetworkName !Binary.Report
    | RemoveImage !Registry !Image !Binary.Report
    | RemoveBuiltImage !TagName !Binary.Report
    | RemoveContainer !ContainerName !Binary.Report
    | RemoveNetwork !NetworkName !Binary.Report
    -- todo: prune volumes, import for bootstrap
    deriving (Show)

-------------------------------------------------------------------------------
newtype Registry = Registry {getRegistry :: Text}
    deriving (Eq, Ord, Show)

newtype Image = Image {getImage :: Text}
    deriving (Eq, Ord, Show)

type TagName = Text

{- | An explicit @--authfile@ path (podman's isolated credential store,
distinct from Docker's @~\/.docker\/config.json@ and podman's own default
@\$XDG_RUNTIME_DIR\/containers\/auth.json@).

The whole point of threading one of these through explicitly, rather than
letting 'login'\/'push'\/'pullImage' fall back to the ambient default: two
salmon processes on the same user authenticating to the __same__ registry
under __different__ credentials (e.g. two tenants each with their own
Artifact Registry push token) would otherwise clobber each other's login by
sharing one global credential file. Pointing each process at its own
'AuthFile' path makes that impossible by construction — there is no shared
mutable state left to race on.
-}
newtype AuthFile = AuthFile {getAuthFile :: FilePath}
    deriving (Eq, Ord, Show)

-- | The username 'login' authenticates as (e.g. @oauth2accesstoken@ for GCP
-- Artifact Registry, where the password is a short-lived access token).
newtype Username = Username {getUsername :: Text}
    deriving (Eq, Ord, Show)

-- | A container needs a stable, caller-chosen identity: podman assigns a
-- random name otherwise, which would leave 'down' with nothing to target.
newtype ContainerName = ContainerName {getContainerName :: Text}
    deriving (Eq, Ord, Show)

{- | A user-defined podman network — needed for containers to resolve each
other by name (podman's implicit default network doesn't reliably do this,
at least in rootless mode; a network created via @podman network create@
does, via embedded DNS).
-}
newtype NetworkName = NetworkName {getNetworkName :: Text}
    deriving (Eq, Ord, Show)

type PortSpec = Text

data PortProtocol
    = TCPPort
    | UDPPort
    deriving (Eq, Ord, Show)

data PortMapping
    = PortMapping
    { portOnHost :: PortSpec
    , portInGuest :: PortSpec
    , portProtocol :: PortProtocol
    }
    deriving (Eq, Ord, Show)

-- | A container environment variable, e.g. for a connstring or a secret path.
type EnvVar = (Text, Text)

data VolumeMode
    = ReadOnly
    | ReadWrite
    deriving (Eq, Ord, Show)

data VolumeMount
    = VolumeMount
    { volumeHostPath :: FilePath
    , volumeGuestPath :: FilePath
    , volumeMode :: VolumeMode
    }
    deriving (Eq, Ord, Show)

{- | Everything besides image/name needed to start a container: published
ports, env vars (config/secrets), bind-mounted volumes, and an optional
podman network to join. 'noRunOptions' is the empty starting point.
-}
data RunOptions
    = RunOptions
    { runPorts :: [PortMapping]
    , runEnv :: [EnvVar]
    , runVolumes :: [VolumeMount]
    , runNetwork :: Maybe Text
    }
    deriving (Eq, Ord, Show)

noRunOptions :: RunOptions
noRunOptions = RunOptions [] [] [] Nothing

-------------------------------------------------------------------------------
pullImage :: Reporter Report -> Track' (Binary "podman") -> Registry -> Image -> Op
pullImage r podman reg img =
    withBinary podman podmanCommand (Pull reg img) $ \pull ->
        op "podman-pull" (deps []) $ \actions ->
            actions
                { help = "pulls a podman image"
                , ref = mkRef "podman-pull" (getRegistry reg, getImage img)
                , up = pull r'
                , down = Binary.untrackedExec podmanCommand (Rmi reg img) "" r''
                }
  where
    r' = contramap (PullImage reg img) r
    r'' = contramap (RemoveImage reg img) r

{- | How @podman build@ is told what to build, beyond the Containerfile and
the tag. 'defaultBuildOptions' is what 'buildImage' has always done.

* 'buildContext': the build context directory, i.e. what @COPY@\/@ADD@ paths
  are relative to. 'Nothing' is the Containerfile's own directory (the build
  runs /in/ that directory, with no context argument). A repository whose
  Containerfiles live in a subdirectory but are written for the repository
  root as context sets this to the root.
* 'buildTarget': the stage of a multi-stage Containerfile to stop at
  (@--target@). 'Nothing' builds the last stage. Several images built from
  one file are several nodes, one 'TagName' each.
* 'buildOutput': where the build's output goes while it runs (see
  'Binary.Routing'). 'Binary.captured', the default, holds it until the build
  ends, as before; 'Binary.streamed' reports it line by line under the node,
  which is what makes a long build something to follow. It changes nothing
  about the command, so it is not part of the node's description.
-}
data BuildOptions
    = BuildOptions
    { buildContext :: Maybe FilePath
    , buildTarget :: Maybe Text
    , buildOutput :: Binary.Routing
    }
    deriving (Eq, Ord, Show)

defaultBuildOptions :: BuildOptions
defaultBuildOptions = BuildOptions Nothing Nothing Binary.captured

{- | Builds an image from a Containerfile, with that file's own directory as
the build context and no @--target@: 'buildImageWith' 'defaultBuildOptions'.
-}
buildImage :: Reporter Report -> Track' (Binary "podman") -> FS.File "containerfile" -> TagName -> Op
buildImage r podman = buildImageWith r podman defaultBuildOptions

{- | 'buildImage' with an explicit build context and\/or a @--target@ stage
(see 'BuildOptions').

The 'ref' is the tag alone, as for 'buildImage': a tag is one effect site
whatever it was built from, so two declarations building the same tag from
different contexts or stages are a collision, not two nodes. The options
are spelled in 'notes' when they are not the default, which is what lets
such a collision -- or a re-declaration that only moves the target -- be
seen as a differing representative.
-}
buildImageWith :: Reporter Report -> Track' (Binary "podman") -> BuildOptions -> FS.File "containerfile" -> TagName -> Op
buildImageWith r podman opts containerfile tagname =
    FS.withFile containerfile $ \containerfilepath ->
        Binary.withBinaryWith opts.buildOutput podman podmanCommand (BuildWith opts containerfilepath tagname) $ \build ->
            op "podman-build" (deps []) $ \actions ->
                actions
                    { help = "builds a podman image in container path and tag it"
                    , notes = buildNotes opts
                    , ref = mkRef "podman-build" tagname
                    , up = build (r' containerfilepath)
                    , down = Binary.untrackedExec podmanCommand (RmiTag tagname) "" r''
                    }
  where
    r' containerfilepath = contramap (BuildImage containerfilepath tagname) r
    r'' = contramap (RemoveBuiltImage tagname) r

-- | Nothing for 'defaultBuildOptions', so a plain 'buildImage' node is
-- described exactly as it was before the options existed.
buildNotes :: BuildOptions -> [Text]
buildNotes opts =
    maybe [] (\c -> ["build context: " <> Text.pack c]) opts.buildContext
        <> maybe [] (\t -> ["target stage: " <> t]) opts.buildTarget

{- | An image built from the text of a Containerfile, in the store of
whoever the 'Invoker' is, and built again when the text is another one. There
is no build context: @COPY@ and @ADD@ take from other images, from the web
(@ADD URL@) or from the file itself (@COPY \<\<EOF@), not from a directory.
@FROM NAME@ alone is a pulled image under a name of one's own.

The text's hash is a label of the image ('containerfileLabel') and the check
reads it, so a text that has not changed is not built again: a newer base
image or package behind the same words is not noticed.

The new image takes the tag. Containers of the one before go on with it; it is
removed (an untagged image with the label, which no container uses) by this
build or a later one.
-}
buildImageFrom :: Reporter Report -> Invoker "podman" -> Text -> TagName -> Op
buildImageFrom r podman containerfile tagname =
    withInvokerStdin podman podmanCommand (BuildText hash tagname) (Text.encodeUtf8 containerfile) $ \build ->
        op "podman-build" nodeps $ \actions ->
            actions
                { help = "builds the image " <> tagname
                , notes = ["containerfile content-hash: " <> hash]
                , ref = invokerRef podman "podman-build" tagname
                , check = do
                    (code, out, _) <- untrackedInvokerOutput podman podmanCommand (ImageLabel containerfileLabel tagname) ""
                    pure $
                        if code == ExitSuccess && Text.strip (Text.decodeUtf8Lenient out) == hash
                            then Success
                            else Failure (tagname <> " is not the image of this containerfile")
                , up = do
                    build r'
                    -- what is left behind is found again by the next build
                    void (untrackedInvokerOutput podman podmanCommand (PruneLabelled containerfileLabel) "")
                , down = untrackedInvokerExec podman podmanCommand (RmiTag tagname) "" (contramap (RemoveBuiltImage tagname) r)
                }
  where
    hash = FS.hashBytes (Text.encodeUtf8 containerfile)
    r' = contramap (BuildImageFrom tagname) r

-- | The label 'buildImageFrom' keeps the hash of a Containerfile's text in.
containerfileLabel :: Text
containerfileLabel = "salmon.containerfile"

{- | The id of an image in the local store, as @podman image inspect
--format {{.Id}}@ prints it: 64 lowercase hex digits, no @sha256:@ prefix.

'mkImageId' is the only way to make one from text, so a declared id is
always in the form podman prints and the comparison is plain equality.
-}
newtype ImageId = ImageId {getImageId :: Text}
    deriving (Eq, Ord, Show)

{- | Reads an image id as podman, @podman images --no-trunc@ or a build log
may print it: surrounding space and a @sha256:@ prefix are dropped, case is
ignored. Anything that is not then 64 hex digits is refused, a short id
among them: it would never equal the full id the check reads, and a check
that can never succeed is better refused where it is declared.
-}
mkImageId :: Text -> Either Text ImageId
mkImageId raw
    | Text.length hex == 64 && Text.all isHexDigit hex = Right (ImageId hex)
    | otherwise = Left ("not a full image id (64 hex digits): " <> raw)
  where
    stripped = Text.toLower (Text.strip raw)
    hex = maybe stripped id (Text.stripPrefix "sha256:" stripped)

-- | What the local store says about a tag.
data ImageState
    = -- | @podman image exists@ said no (exit 1).
      ImageAbsent
    | -- | The id @podman image inspect@ printed.
      ImagePresent !ImageId
    | -- | podman did not answer (an exit other than 0\/1, an inspect that failed, an id that does not read as one).
      ImageUnanswered
    deriving (Eq, Show)

{- | @podman image exists TAG@, then, if it does,
@podman image inspect --format {{.Id}} TAG@. Asks the local store only:
nothing reaches a registry. Also what a dry run reads to record the ids it
will later declare with 'imageHasId'.
-}
probeImageId :: TagName -> IO ImageState
probeImageId tagname = do
    (existsCode, _, _) <- readCreateProcessWithExitCode (proc "podman" (imageExistsArgs tagname)) ""
    case existsCode of
        ExitSuccess -> do
            (code, out, _) <- readCreateProcessWithExitCode (proc "podman" (imageIdArgs tagname)) ""
            pure (imageStateFrom existsCode (Just (code, Text.pack (ByteString.unpack out))))
        _ -> pure (imageStateFrom existsCode Nothing)

imageExistsArgs :: TagName -> [String]
imageExistsArgs tagname = ["image", "exists", Text.unpack tagname]

imageIdArgs :: TagName -> [String]
imageIdArgs tagname = ["image", "inspect", "--format", "{{.Id}}", Text.unpack tagname]

{- | The state from the two commands' answers: @exists@'s exit code, and
@inspect@'s exit code and output when it was asked (only after @exists@ said 0).
-}
imageStateFrom :: ExitCode -> Maybe (ExitCode, Text) -> ImageState
imageStateFrom (ExitFailure 1) _ = ImageAbsent
imageStateFrom ExitSuccess (Just (ExitSuccess, out)) =
    either (const ImageUnanswered) ImagePresent (mkImageId out)
imageStateFrom _ _ = ImageUnanswered

{- | The verdict on a tag against the id it is declared to have: that id is
in place; another id, or no image, is a 'Failure' naming both; a podman
that cannot answer is 'Unknown'.
-}
interpretImageId :: TagName -> ImageId -> ImageState -> CheckResult
interpretImageId tagname expected st = case st of
    ImagePresent actual
        | actual == expected -> Success
        | otherwise -> Failure (tagname <> " is image " <> getImageId actual <> ", not " <> getImageId expected)
    ImageAbsent -> Failure ("no local image tagged " <> tagname <> " (expected " <> getImageId expected <> ")")
    ImageUnanswered -> Unknown

-- | 'imageHasId''s @up@ found the tag is not the declared image (or podman could not say).
data ImageIdMismatch = ImageIdMismatch !TagName !ImageId !ImageState
    deriving (Show)

instance Exception ImageIdMismatch

{- | Asserts that the local image tagged 'TagName' has the given 'ImageId'.
It changes nothing: it is a gate. A @push@ (or anything else) that must
only ever ship the image a dry run looked at depends on it, and is
@Blocked@ when the tag has moved since.

The @check@ is 'probeImageId' read by 'interpretImageId'. The @up@ probes
again and throws 'ImageIdMismatch' unless the id is the declared one, so a
tag with another id, no image, or a podman that cannot answer all fail the
node and block its dependants; it never builds, pulls or retags. @down@ is
nothing.

The 'ref' is the tag alone (@podman-image-id@): a tag has one id at a time,
so two declarations asserting different ids for one tag are a collision,
and the id is in 'notes' so the two are seen to differ. Declared beside a
'buildImage' of the same tag, it must depend on the build to be meaningful:
the order is build, then this, then the push.
-}
imageHasId :: TagName -> ImageId -> Op
imageHasId tagname expected =
    op "podman-image-id" nodeps $ \actions ->
        actions
            { help = "checks that " <> tagname <> " is the expected local image"
            , notes = ["image id: " <> getImageId expected]
            , ref = mkRef "podman-image-id" tagname
            , check = interpretImageId tagname expected <$> probeImageId tagname
            , up = do
                st <- probeImageId tagname
                when (st /= ImagePresent expected) $
                    throwIO (ImageIdMismatch tagname expected st)
            }

{- | Logs in to a registry, writing credentials to an explicit 'AuthFile'
rather than the ambient default (see 'AuthFile'’s own note on why that
isolation matters).

The password is read as @IO Text@ rather than a plain 'Text' so a
short-lived, freshly-fetched credential (a GCP access token, say) can be
obtained right when 'up' runs rather than baked into the graph when it was
built — and it is piped over stdin via @--password-stdin@, never passed as
a CLI argument, so it never shows up in @ps@ output or a process-start log
line.

There is deliberately no 'check': whether the credential already in
'AuthFile' is still valid is not answerable without hitting the registry
(and for a short-lived token, "still in the file" and "still valid" are
different questions anyway), so — like 'push' — this defaults to
'Salmon.Actions.UpDown.Immaterial' and simply re-authenticates on every
'up'. That is once per pass, and once per @run serve@ session: a token that
lasts an hour is not renewed by this node. 'loginExpiring' is the node for a
credential that says how long it lasts, and 'pushLoggingIn' the push that
does not rely on a login made earlier in the pass. 'down' runs @podman logout --authfile@ against the same file (only if that
file actually holds credentials for this registry -- logging out of nothing
is an error, and a failing 'down' blocks a whole sub-DAG) and then removes
the file, which logout itself leaves behind, emptied.
-}
login :: Reporter Report -> Track' (Binary "podman") -> AuthFile -> Registry -> Username -> IO Text -> Op
login r podman authfile reg user getPassword =
    loginNode r podman authfile reg user $ \authenticate ext ->
        ext{up = getPassword >>= authenticate}

{- | The node 'login' and 'loginExpiring' share: one effect site (the 'Ref'
is the auth file, the registry and the username), one @down@. The
continuation is handed the action that runs @podman login@ with a password
on its stdin and fills in what differs, which is when to run it.
-}
loginNode ::
    Reporter Report ->
    Track' (Binary "podman") ->
    AuthFile ->
    Registry ->
    Username ->
    ((Text -> IO ()) -> Extension -> Extension) ->
    Op
loginNode r podman authfile reg user fill =
    withBinaryIO podman logincommand (LoginCmd authfile reg user) $ \mkProc ->
        op "podman-login" (deps [enclosingdir]) $ \actions ->
            fill
                (authenticateWith r mkProc authfile reg user)
                actions
                    { help = Text.unwords ["logs in to", getRegistry reg, "via", Text.pack (getAuthFile authfile)]
                    , ref = mkRef "podman-login" (getAuthFile authfile, getRegistry reg, getUsername user)
                    , down = do
                        -- `podman logout` is an error ("not logged into ...",
                        -- exit 125) when there is nothing to log out of, and a
                        -- failing `down` blocks the teardown of everything this
                        -- node was declared on top of. So ask first -- the
                        -- credentials live in this node's own authfile, which
                        -- makes that a file read.
                        exists <- doesFileExist (getAuthFile authfile)
                        when exists $ do
                            creds <- ByteString.readFile (getAuthFile authfile)
                            when (ByteString.pack (Text.unpack (getRegistry reg)) `ByteString.isInfixOf` creds) $
                                Binary.untrackedExec podmanCommand (Logout authfile reg) "" r''
                            -- logout only empties the credentials, leaving the
                            -- file ({"auths":{}}) behind to block the enclosing
                            -- Filesystem.dir's own `down`. This node caused the
                            -- file to exist, so this node removes it.
                            removeFile (getAuthFile authfile)
                    }
  where
    r'' = contramap (LogoutRegistry authfile reg) r
    enclosingdir = FS.dir (FS.Directory (takeDirectory (getAuthFile authfile)))

-- | @podman login@ with the password on its stdin; throws if it is refused.
authenticateWith ::
    Reporter Report ->
    (() -> IO (Maybe Handle, Maybe Handle, Maybe Handle, ProcessHandle)) ->
    AuthFile ->
    Registry ->
    Username ->
    Text ->
    IO ()
authenticateWith r mkProc authfile reg user pw = do
    runReporter r (LoginRegistry authfile reg user)
    (mStdin, _, _, ph) <- mkProc ()
    case mStdin of
        Just hin -> Text.hPutStr hin pw >> hClose hin
        Nothing -> pure ()
    waitForProcess ph >>= checkExitCode "podman login"

-- | A password and how long it is good for from when it was handed out.
data Credential
    = Credential
    { credentialSecret :: !Text
    , credentialLifetime :: !NominalDiffTime
    }

{- | 'login' for a credential that says when it expires (an OAuth access
token: an hour, typically), which is what makes a @check@ possible.

'login' has none, so it runs once per pass and, under @run serve@, once per
session: its verdict is 'Salmon.Actions.UpDown.Immaterial', the node is
parked, the token lapses, and whatever next reads the auth file fails with
credentials that look present. Here the expiry is written beside the auth
file after a login that worked ('loginStampPath'), and 'interpretLoginStamp'
answers 'Success' while more than 'loginRefreshMargin' of it is left. So a
@run up@ logs in again only when it has to, and under @run serve@ the
credential is /tended/: the check starts failing two minutes before the
expiry and the loop logs in again.

What this does not do is renew anything /inside/ one pass: a node is
applied once, so a push that starts an hour after the login of the same
pass still reads a lapsed credential. 'pushLoggingIn' is for that.

A credential whose lifetime is not above the margin cannot be tended (the
check would fail the moment the login succeeded) and @up@ refuses it,
'CredentialTooShort'; use 'login' for one of those.

The same effect site as 'login', so the same 'Ref'.
-}
loginExpiring :: Reporter Report -> Track' (Binary "podman") -> AuthFile -> Registry -> Username -> IO Credential -> Op
loginExpiring r podman authfile reg user getCredential =
    loginNode r podman authfile reg user (expiring authfile getCredential)

{- | What 'loginExpiring' adds to the login node, given the action that
authenticates with a password. Exposed for tests, which have no registry to
log in to.

It goes on the login node /alone/. An 'fmap' over the 'Op' reaches every
node of its graph, the enclosing directory of the auth file included, and
that directory is a predecessor: carrying the stamp's check and the stamp's
write, it went first, found the stamp expired, and wrote a fresh one without
logging in -- after which the login's own check read the fresh stamp and the
login was skipped, leaving expired credentials in the auth file under a
stamp vouching for them.
-}
expiring :: AuthFile -> IO Credential -> (Text -> IO ()) -> Extension -> Extension
expiring authfile getCredential authenticate ext =
    ext
        { notes = ext.notes <> ["renewed before the credential's recorded expiry"]
        , check = do
            now <- getCurrentTime
            present <- doesFileExist (getAuthFile authfile)
            recorded <- if present then readStamp else pure Nothing
            pure (interpretLoginStamp now recorded)
        , up = do
            -- read before the credential is asked for: its lifetime counts
            -- from when it was handed out, so this errs on the early side
            asked <- getCurrentTime
            credential <- getCredential
            when (credential.credentialLifetime <= loginRefreshMargin) $
                throwIO (CredentialTooShort credential.credentialLifetime)
            authenticate credential.credentialSecret
            -- only ever written after a login that worked: 'authenticate'
            -- throws otherwise
            writeFile stamp (renderLoginStamp (addUTCTime credential.credentialLifetime asked))
        , down = FS.removeFileIfPresent stamp >> ext.down
        }
  where
    stamp = loginStampPath authfile

    readStamp :: IO (Maybe Text)
    readStamp = (Just <$> Text.readFile stamp) `catchIOError` const (pure Nothing)

data LoginError
    = -- | the credential's lifetime, which 'loginRefreshMargin' already covers
      CredentialTooShort !NominalDiffTime
    deriving (Show)

instance Exception LoginError

-- | Where the expiry of the credential in an auth file is recorded.
loginStampPath :: AuthFile -> FilePath
loginStampPath authfile = getAuthFile authfile <> ".expires"

-- | The stamp: the expiry in whole seconds since the epoch.
renderLoginStamp :: UTCTime -> String
renderLoginStamp expiry = show (floor (utcTimeToPOSIXSeconds expiry) :: Integer) <> "\n"

-- | How much of a credential's life must be left for it to be left alone.
loginRefreshMargin :: NominalDiffTime
loginRefreshMargin = 120

{- | Is the recorded login still good? 'Nothing' is no stamp, or no auth file
to go with it.
-}
interpretLoginStamp :: UTCTime -> Maybe Text -> CheckResult
interpretLoginStamp _ Nothing = Failure "not logged in to the registry"
interpretLoginStamp now (Just recorded) =
    case readMaybe (Text.unpack (Text.strip recorded)) :: Maybe Integer of
        Nothing -> Failure "the recorded token expiry is unreadable"
        Just seconds
            | diffUTCTime (posixSecondsToUTCTime (fromInteger seconds)) now > loginRefreshMargin -> Success
            | otherwise -> Failure "the registry token has expired, or is about to"

{- | Pushes a locally-tagged image to whatever registry its tag names.

Deliberately takes only the one 'TagName' rather than a separate
local-tag\/remote-ref pair: the simplest way to make @podman build@,
@podman push@, and a downstream consumer (e.g.
"Salmon.Builtin.Nodes.Gcp.CloudRun"'s @crsImage@) agree on what image is
meant is to tag the build with the fully-qualified remote reference (e.g.
@us-docker.pkg.dev\/project\/repo\/image:tag@) in the first place — see
'buildImage' — rather than push introducing a second name for the same
thing. The optional 'AuthFile' should be the same one passed to 'login';
'Nothing' falls back to podman's ambient default, which is fine for a
public registry but defeats the isolation 'login'\/'AuthFile' exist for.

There is no 'check': whether a remote registry already has the bytes this
tag would push is not answerable any cheaper than pushing, so like
'buildImage' this defaults to 'Salmon.Actions.UpDown.Immaterial'. 'down' is
a no-op — @podman@ has no "unpush", and deleting a remote artifact is a
registry-side operation (e.g. `Gcp.ArtifactRegistry`), not a podman one.
-}
push :: Reporter Report -> Track' (Binary "podman") -> Maybe AuthFile -> TagName -> Op
push r podman mAuthFile tagname =
    withBinary podman podmanCommand (Push mAuthFile tagname) $ \doPush ->
        op "podman-push" (deps []) $ \actions ->
            actions
                { help = "pushes " <> tagname <> " to its registry"
                , ref = mkRef "podman-push" (tagname, fmap getAuthFile mAuthFile)
                , up = doPush r'
                }
  where
    r' = contramap (PushImage mAuthFile tagname) r

{- | 'push' that logs in again first, in the same @up@.

A node is applied once per pass, so a 'login' the push depends on ran when
the pass reached it -- before the build, if the push also depends on one --
and an hour-long token can have lapsed by the time the push starts
(@unauthorized@, with credentials that look present). Nothing about the
login node can fix that from where it stands, whatever its check says: the
pass is past it. So the credential is asked for and the registry logged in to
right before the bytes go, which costs one @podman login@ beside a push.

It does not replace the login node: declare one on the same 'AuthFile' and
make this depend on it, as with 'push'. That node is what logs out and
removes the file on the way down; this one's @down@ is a no-op like
'push''s. Same effect site as @'push' (Just authfile)@, so the same 'Ref'.

Beside a 'loginExpiring' node the stamp is left as it was: it then
understates the credential in the file, which is the safe direction.
-}
pushLoggingIn :: Reporter Report -> Track' (Binary "podman") -> AuthFile -> Registry -> Username -> IO Text -> TagName -> Op
pushLoggingIn r podman authfile reg user getPassword tagname =
    withBinaryIO podman logincommand (LoginCmd authfile reg user) $ \mkProc ->
        withBinary podman podmanCommand (Push (Just authfile) tagname) $ \doPush ->
            op "podman-push" (deps []) $ \actions ->
                actions
                    { help = "pushes " <> tagname <> " to its registry"
                    , notes = ["logs in to " <> getRegistry reg <> " again before pushing"]
                    , ref = mkRef "podman-push" (tagname, Just (getAuthFile authfile))
                    , up = loggingInThen (getPassword >>= authenticateWith r mkProc authfile reg user) (doPush r')
                    }
  where
    r' = contramap (PushImage (Just authfile) tagname) r

{- | Log in, then act; a login that fails is the failure, and the action is
not attempted with whatever the auth file held before.
-}
loggingInThen :: IO () -> IO () -> IO ()
loggingInThen authenticate act = authenticate >> act

{- | A manifest digest as a registry names it and as @podman push
--digestfile@ writes it: @sha256:@ and 64 lowercase hex digits.

It is /not/ an 'ImageId': the id is the digest of the image's config, the
manifest digest that of the manifest the push wrote, which also depends on
the layers' compression and the manifest format. Only 'mkManifestDigest'
makes one from text.
-}
newtype ManifestDigest = ManifestDigest {getManifestDigest :: Text}
    deriving (Eq, Ord, Show)

{- | Reads a manifest digest as a registry, @skopeo@ or a digest file may
print it: surrounding space is dropped and case ignored; @sha256:@ is
required. Anything else is refused where it is declared (a bare 64-hex
string is refused too: it is more likely an image id passed by mistake,
which would never equal what a push writes).
-}
mkManifestDigest :: Text -> Either Text ManifestDigest
mkManifestDigest raw =
    case Text.stripPrefix "sha256:" stripped of
        Just hex
            | Text.length hex == 64 && Text.all isHexDigit hex -> Right (ManifestDigest stripped)
        _ -> Left ("not a manifest digest (sha256: and 64 hex digits): " <> raw)
  where
    stripped = Text.toLower (Text.strip raw)

-- | How 'pushImageId' pushes. 'defaultPushOptions' renders nothing extra.
data PushOptions = PushOptions
    { pushAuthFile :: !(Maybe AuthFile)
    -- ^ as for 'push': the auth file a 'login' wrote, or the ambient default
    , pushTlsVerify :: !Bool
    -- ^ 'False' is @--tls-verify=false@, for a plain-HTTP or self-signed
    -- registry (a local @registry:2@); the default is to verify
    , pushExpectedDigest :: !(Maybe ManifestDigest)
    -- ^ the manifest digest the push must have written; any other is a
    -- failure of the node ('PushedDigestMismatch')
    }
    deriving (Eq, Show)

defaultPushOptions :: PushOptions
defaultPushOptions = PushOptions{pushAuthFile = Nothing, pushTlsVerify = True, pushExpectedDigest = Nothing}

-- | What went wrong after a 'pushImageId' push itself succeeded.
data PushDigestError
    = -- | The digest file podman wrote did not read as a digest.
      PushDigestUnreadable !TagName !Text
    | -- | The destination, the declared digest, the digest podman pushed.
      PushedDigestMismatch !TagName !ManifestDigest !ManifestDigest
    deriving (Eq, Show)

instance Exception PushDigestError

{- | The verdict on what @--digestfile@ held after a push that exited 0:
the digest pushed, or why the node must fail. Pure, for the tests.
-}
verifyPushedDigest :: TagName -> Maybe ManifestDigest -> Text -> Either PushDigestError ManifestDigest
verifyPushedDigest dest mExpected raw = do
    pushed <- either (const (Left (PushDigestUnreadable dest raw))) Right (mkManifestDigest raw)
    case mExpected of
        Just expected | expected /= pushed -> Left (PushedDigestMismatch dest expected pushed)
        _ -> Right pushed

{- | Pushes the local image with the given 'ImageId' to the destination
reference, @podman push [--authfile F] [--tls-verify=false] --digestfile TMP
ID DEST@.

'push' names the image by its tag, so what it ships is whatever the tag
points at when the push starts; a caller that checked the id first (with
'imageHasId', or by hand) still has a window between that check and the
push in which the tag can move. Here the source /is/ the id, which is
content-addressed: either that image is pushed or, if it is no longer in
the local store, the push fails. The local tag is not read at all, so the
image need not be tagged with the destination.

After a push that exited 0, the manifest digest podman wrote is read back
from a temporary file, reported ('PushedImageDigest'), and, when
'pushExpectedDigest' is set, compared: another digest throws
'PushedDigestMismatch', and the node fails. That check is /after/ the
bytes went: the destination tag then names the unexpected manifest, which
the failure says; salmon does not retag or delete anything at the registry.

Same effect site as 'push' (the destination and the auth file), so the same
'Ref'; the id, and the expected digest if any, are in 'notes', so two
declarations pushing different images to one tag are seen to differ. No
@check@ (a registry's digest for the tag is not asked; like 'push', this is
'Salmon.Actions.UpDown.Immaterial'), and @down@ is nothing.
-}
pushImageId :: Reporter Report -> Track' (Binary "podman") -> PushOptions -> ImageId -> TagName -> Op
pushImageId r podman opts imageId dest =
    Binary.withBinaryArgAtUp podman podmanCommand $ \doPush ->
        op "podman-push" (deps []) $ \actions ->
            actions
                { help = "pushes image " <> Text.take 12 (getImageId imageId) <> " as " <> dest
                , notes = pushImageIdNotes opts imageId
                , ref = mkRef "podman-push" (dest, fmap getAuthFile opts.pushAuthFile)
                , up = withDigestFile $ \digestfile -> do
                    doPush (pushImageIdCommand opts imageId dest (Just digestfile)) r'
                    raw <- Text.readFile digestfile
                    pushed <- either throwIO pure (verifyPushedDigest dest opts.pushExpectedDigest raw)
                    runReporter r (PushedImageDigest dest pushed)
                }
  where
    r' = contramap (PushImageById opts.pushAuthFile imageId dest) r

-- | The command 'pushImageId' runs, given where the digest goes.
pushImageIdCommand :: PushOptions -> ImageId -> TagName -> Maybe FilePath -> PodmanCommand
pushImageIdCommand opts = PushId opts.pushAuthFile opts.pushTlsVerify

pushImageIdNotes :: PushOptions -> ImageId -> [Text]
pushImageIdNotes opts imageId =
    ["image id: " <> getImageId imageId]
        <> maybe [] (\d -> ["expected digest: " <> getManifestDigest d]) opts.pushExpectedDigest
        <> (if opts.pushTlsVerify then [] else ["registry TLS not verified"])

{- | A fresh, empty file for podman's @--digestfile@, removed afterwards
whatever happened.
-}
withDigestFile :: (FilePath -> IO a) -> IO a
withDigestFile act =
    bracket
        ( do
            tmp <- getTemporaryDirectory
            (path, h) <- openTempFile tmp "salmon-push.digest"
            hClose h
            pure path
        )
        (\path -> removeFile path `catchIOError` const (pure ()))
        act

{- | Runs a detached container under a caller-chosen 'ContainerName' (so
'down' has a stable target to remove), with the given ports/env/volumes/network.

The name is the effect site, as for 'down' (which removes whatever runs under
it). The @check@ asks podman for the container's state under that name
('probeContainer', 'interpretContainerState'): @running@ is in place and
skipped, no container (or a leftover that is not running) is to apply, and a
state podman is moving through (@paused@, @stopping@, @removing@) or a podman
that cannot answer is 'Unknown'. Only the name is compared: a running
container started from another image or with other options under the same
name reads as in place.

@up@ clears a leftover first: a container under the name that is not running
(@created@ by a run that failed at start, @exited@, @stopped@) is removed with
@podman rm@ (no @-f@, so one that started meanwhile is refused, not killed),
then @podman run@ as before. A running or paused container is left alone and
the run fails on the name, as it always did.
-}
runContainer :: Reporter Report -> Track' (Binary "podman") -> Registry -> Image -> ContainerName -> RunOptions -> Op
runContainer r podman reg img cname opts =
    withBinary podman podmanCommand (Run reg img cname opts) $ \run ->
        op "podman-run" (deps []) $ \actions ->
            actions
                { help = "runs a podman container"
                , ref = mkRef "podman-run" (getContainerName cname)
                , check = interpretContainerState cname <$> probeContainer cname
                , up = do
                    st <- probeContainer cname
                    when (isRemovableLeftover st) $
                        Binary.untrackedExec podmanCommand (RmStopped cname) "" r''
                    run r'
                , down = Binary.untrackedExec podmanCommand (Rm cname) "" r''
                , -- borderline, kept at shutdown too (owner's answer on #442)
                  dynamics = [keptAtShutdown]
                }
  where
    r' = contramap (RunContainer reg img cname opts) r
    r'' = contramap (RemoveContainer cname) r

-- | What podman says is under a container name.
data ContainerState
    = -- | @podman container exists@ said no (exit 1).
      ContainerAbsent
    | -- | @.State.Status@ as @podman container inspect@ printed it, stripped.
      ContainerStatus !Text
    | -- | podman did not answer either question (an exit other than 0\/1, a broken store).
      ContainerUnanswered
    deriving (Eq, Show)

{- | @podman container exists NAME@, then, if it does,
@podman container inspect --format {{.State.Status}} NAME@.
-}
probeContainer :: ContainerName -> IO ContainerState
probeContainer cname = do
    (existsCode, _, _) <- readCreateProcessWithExitCode (proc "podman" (containerExistsArgs cname)) ""
    case existsCode of
        ExitSuccess -> do
            (code, out, _) <- readCreateProcessWithExitCode (proc "podman" (containerStatusArgs cname)) ""
            pure (containerStateFrom existsCode (Just (code, Text.pack (ByteString.unpack out))))
        _ -> pure (containerStateFrom existsCode Nothing)

containerExistsArgs :: ContainerName -> [String]
containerExistsArgs cname = ["container", "exists", Text.unpack (getContainerName cname)]

containerStatusArgs :: ContainerName -> [String]
containerStatusArgs cname = ["container", "inspect", "--format", "{{.State.Status}}", Text.unpack (getContainerName cname)]

{- | The state from the two commands' answers: @exists@'s exit code, and
@inspect@'s exit code and output when it was asked (only after @exists@ said 0).
-}
containerStateFrom :: ExitCode -> Maybe (ExitCode, Text) -> ContainerState
containerStateFrom (ExitFailure 1) _ = ContainerAbsent
containerStateFrom ExitSuccess (Just (ExitSuccess, out))
    | Text.null status = ContainerUnanswered
    | otherwise = ContainerStatus status
  where
    status = Text.toLower (Text.strip out)
containerStateFrom _ _ = ContainerUnanswered

-- | States of a container that is not running and is not going anywhere: what a failed or ended run leaves behind.
leftoverStatuses :: [Text]
leftoverStatuses = ["configured", "created", "initialized", "exited", "stopped"]

-- | A container 'runContainer''s @up@ removes before running: there, and not running.
isRemovableLeftover :: ContainerState -> Bool
isRemovableLeftover (ContainerStatus s) = s `elem` leftoverStatuses
isRemovableLeftover _ = False

interpretContainerState :: ContainerName -> ContainerState -> CheckResult
interpretContainerState cname st = case st of
    ContainerAbsent -> Failure ("no podman container named " <> n)
    ContainerStatus "running" -> Success
    ContainerStatus s
        | s `elem` leftoverStatuses -> Failure ("the podman container " <> n <> " is " <> s <> ", not running")
        | otherwise -> Unknown
    ContainerUnanswered -> Unknown
  where
    n = getContainerName cname

-- | Creates a user-defined podman network under a caller-chosen 'NetworkName'
-- (idempotent: skipped via 'check' if @podman network exists@ already says yes,
-- since @podman network create@ itself errors on a duplicate name).
network :: Reporter Report -> Track' (Binary "podman") -> NetworkName -> Op
network r podman name =
    withBinary podman podmanCommand (CreateNetworkCmd name) $ \create ->
        op "podman-network" (deps []) $ \actions ->
            actions
                { help = "creates a podman network"
                , ref = mkRef "podman-network" (getNetworkName name)
                , check = skipIfNetworkExists name
                , up = create r'
                , down = Binary.untrackedExec podmanCommand (RemoveNetworkCmd name) "" r''
                }
  where
    r' = contramap (CreateNetwork name) r
    r'' = contramap (RemoveNetwork name) r

skipIfNetworkExists :: NetworkName -> IO CheckResult
skipIfNetworkExists name = do
    (code, _, _) <- readCreateProcessWithExitCode (proc "podman" ["network", "exists", Text.unpack (getNetworkName name)]) ""
    pure $ case code of
        ExitSuccess -> Success
        _ -> Failure ("no such podman network: " <> getNetworkName name)

-------------------------------------------------------------------------------
data PodmanCommand
    = Pull !Registry !Image
    | Run !Registry !Image !ContainerName !RunOptions
    | -- | 'BuildWith' 'defaultBuildOptions'.
      Build !FilePath !TagName
    | BuildWith !BuildOptions !FilePath !TagName
    | -- | the value of 'containerfileLabel', the tag; the Containerfile is on standard input
      BuildText !Text !TagName
    | -- | the value of a label of an image
      ImageLabel !Text !TagName
    | -- | untagged images with this label that no container uses
      PruneLabelled !Text
    | Push !(Maybe AuthFile) !TagName
    | -- | auth file, TLS verification, source id, destination, digest file
      PushId !(Maybe AuthFile) !Bool !ImageId !TagName !(Maybe FilePath)
    | Logout !AuthFile !Registry
    | CreateNetworkCmd !NetworkName
    | Rmi !Registry !Image
    | RmiTag !TagName
    | Rm !ContainerName
    | -- | @podman rm@ without @-f@: refused for a running container.
      RmStopped !ContainerName
    | RemoveNetworkCmd !NetworkName

podmanCommand :: Command "podman" PodmanCommand
podmanCommand = Command $ \cmd -> case cmd of
    (Pull r i) ->
        proc
            "podman"
            [ "pull"
            , (Text.unpack $ getRegistry r) </> (Text.unpack $ getImage i)
            ]
    (Build fullpath tagname) -> buildProc defaultBuildOptions fullpath tagname
    (BuildWith opts fullpath tagname) -> buildProc opts fullpath tagname
    -- --layers=false: no cache, whose untagged images nothing would remove
    (BuildText hash tagname) ->
        proc "podman" ["build", "--layers=false", "--label", Text.unpack (containerfileLabel <> "=" <> hash), "-t", Text.unpack tagname, "-"]
    (ImageLabel label tagname) ->
        proc "podman" ["image", "inspect", "--format", "{{index .Labels \"" <> Text.unpack label <> "\"}}", Text.unpack tagname]
    (PruneLabelled label) ->
        proc "podman" ["image", "prune", "--force", "--filter", "label=" <> Text.unpack label]
    (Push mAuthFile tagname) ->
        proc "podman" $
            -- --authfile is a flag of `podman push`, not a global option:
            -- podman rejects it before the subcommand with "unknown flag".
            ["push"]
                <> maybe [] (\af -> ["--authfile", getAuthFile af]) mAuthFile
                <> [Text.unpack tagname]
    (PushId mAuthFile tlsVerify imageId dest mDigestFile) ->
        proc "podman" $
            ["push"]
                <> maybe [] (\af -> ["--authfile", getAuthFile af]) mAuthFile
                <> (if tlsVerify then [] else ["--tls-verify=false"])
                <> maybe [] (\f -> ["--digestfile", f]) mDigestFile
                <> [Text.unpack (getImageId imageId), Text.unpack dest]
    (Logout authfile reg) ->
        proc "podman" ["logout", "--authfile", getAuthFile authfile, Text.unpack (getRegistry reg)]
    (Run r i cname opts) ->
        proc "podman" $
            mconcat
                [
                    [ "run"
                    , "-dt"
                    , "--name"
                    , Text.unpack (getContainerName cname)
                    ]
                , concatMap portArgs opts.runPorts
                , concatMap envArgs opts.runEnv
                , concatMap volumeArgs opts.runVolumes
                , maybe [] (\net -> ["--network", Text.unpack net]) opts.runNetwork
                , [(Text.unpack $ getRegistry r) </> (Text.unpack $ getImage i)]
                ]
      where
        portArgs :: PortMapping -> [String]
        portArgs pm =
            let
                proto = case pm.portProtocol of
                    TCPPort -> "tcp"
                    UDPPort -> "udp"
             in
                ["-p", mconcat [Text.unpack pm.portOnHost, ":", Text.unpack pm.portInGuest, "/", proto]]
        envArgs :: EnvVar -> [String]
        envArgs (k, v) = ["--env", mconcat [Text.unpack k, "=", Text.unpack v]]
        volumeArgs :: VolumeMount -> [String]
        volumeArgs vol =
            let
                mode = case vol.volumeMode of
                    ReadOnly -> "ro"
                    ReadWrite -> "rw"
             in
                ["-v", mconcat [vol.volumeHostPath, ":", vol.volumeGuestPath, ":", mode]]
    (Rmi r i) ->
        proc
            "podman"
            [ "rmi"
            , (Text.unpack $ getRegistry r) </> (Text.unpack $ getImage i)
            ]
    (CreateNetworkCmd name) ->
        proc "podman" ["network", "create", Text.unpack (getNetworkName name)]
    (RmiTag tagname) ->
        -- --ignore: `podman rmi` on an absent image is an error ("image not
        -- known"), and this is a `down`, where a failure blocks the teardown
        -- of everything the node was declared on top of. An image that is
        -- already gone is this node's effect being gone.
        proc "podman" ["rmi", "--ignore", Text.unpack tagname]
    (Rm cname) ->
        proc "podman" ["rm", "-f", Text.unpack (getContainerName cname)]
    (RmStopped cname) ->
        proc "podman" ["rm", Text.unpack (getContainerName cname)]
    (RemoveNetworkCmd name) ->
        proc "podman" ["network", "rm", Text.unpack (getNetworkName name)]

{- | @podman build@, in one of two shapes.

With no explicit context the build runs /in/ the Containerfile's directory,
naming the file by its basename and giving no context argument (podman then
takes the working directory) -- the shape this module always rendered.

With one, the working directory is left alone and both paths are passed as
given: @-f@ the Containerfile, the context as the positional argument. A
relative path is then relative to wherever the salmon process runs, for
both alike.
-}
buildProc :: BuildOptions -> FilePath -> TagName -> CreateProcess
buildProc opts fullpath tagname = case opts.buildContext of
    Nothing ->
        (proc "podman" (["build", "-t", Text.unpack tagname, "-f", takeFileName fullpath] <> target))
            { cwd = Just $ takeDirectory fullpath
            }
    Just context ->
        proc "podman" (["build", "-t", Text.unpack tagname, "-f", fullpath] <> target <> [context])
  where
    target = maybe [] (\t -> ["--target", Text.unpack t]) opts.buildTarget

-------------------------------------------------------------------------------

data LoginCommand
    = LoginCmd !AuthFile !Registry !Username

{- | @podman login@'s password has to arrive over stdin
(@--password-stdin@, never a CLI argument -- see 'login'), so this needs a
pipe created before the process starts and written to after, which the
plain 'Command' framework (a fixed 'CreateProcess' plus a fixed stdin
'System.Process.ByteString.ByteString' known up front) has no room for.
@CommandIO@'s @ioarg@ would normally carry caller-supplied handles (see
"Salmon.Builtin.Nodes.WireGuard"), but here there is nothing to redirect
*in* — only a pipe this command itself asks 'System.Process.createProcess'
to allocate — so 'logincommand' ignores its @()@ and 'login' reads the pipe
back out of the 'RunningCommand' tuple 'withBinaryIO' hands it.
-}
logincommand :: CommandIO "podman" LoginCommand ()
logincommand = CommandIO $ \(LoginCmd authfile reg user) () ->
    pure
        ( (proc "podman" ["login", "--authfile", getAuthFile authfile, "--username", Text.unpack (getUsername user), "--password-stdin", Text.unpack (getRegistry reg)])
            { std_in = CreatePipe
            }
        )

-------------------------------------------------------------------------------
-- some builtins

-------------------------------------------------------------------------------
dockerRegistry :: Registry
dockerRegistry = Registry "docker.io"

ubuntuLatest :: Image
ubuntuLatest = Image "ubuntu:latest"
