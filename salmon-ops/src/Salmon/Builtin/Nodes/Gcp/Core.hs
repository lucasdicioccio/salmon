{-# LANGUAGE OverloadedStrings #-}

module Salmon.Builtin.Nodes.Gcp.Core (
    -- * GCP identity
    Project (..),
    Zone (..),
    Region (..),

    -- * Ownership
    OwnerLabel (..),
    renderOwnerLabel,

    -- * gcloud binary
    gcloud,

    -- * The account gcloud acts as
    Account (..),
    declaredAccount,
    accountDigest,
    interpretAccount,
    activeAccountArgs,
    readActiveAccount,
    withAccount,

    -- * Application Default Credentials
    applicationDefaultCredentials,
    interpretAdc,
    printAccessToken,
    Report (..),
    GcloudCommand (..),
    gcloudCommand,

    -- * teardown
    downIfPresent,

    -- * presence: present, absent, or could not be asked
    Presence (..),
    isNotFound,
    describePresence,
    errorLine,
    presenceCheck,
    ensurePresent,
    downUnlessAbsent,

    -- * eventual consistency
    retryingIO,
    retryingWhen,
    afterEnableRetries,
    afterEnableDelay,

    -- * CLI helpers
    gcloudProc,
    quietly,
    disablePromptsLine,
    withProject,
    withZone,
    withRegion,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, throwIO, try)
import qualified Crypto.Hash.SHA256 as SHA256
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import GHC.IO.Exception (ExitCode (..))
import Numeric (showHex)
import System.IO.Error (userError)
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess, proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

{- | A label proving who made a resource: @key=value@ among the resource's own
labels, written by the call that creates it. A Cloud Run service is given
it by its deploy (@--update-labels@, so the labels somebody else put there
are left alone), a Compute instance by its create (@--labels@,
"Salmon.Builtin.Nodes.Gcp.Compute".@instanceOwner@).

A node declared with one treats the resource's name as an address rather than
as proof:

* a resource of that name __without__ the label is somebody else's. The
  @check@ says so, @up@ refuses to act on it, and @down@ leaves it
  where it is;
* a resource __with__ it is managed and deleted as usual;
* when the read that answers the question fails, @up@ and @down@ both
  throw rather than guess.

The key and the value are label text, so GCP's rules apply to both
(lowercase letters, digits, @-@ and @_@, at most 63 characters, the key
starting with a letter); the caller validates, this module does not. The
label ends up in argv, in the node's notes and in the resource's metadata: it
is a name, never a credential.
-}
data OwnerLabel = OwnerLabel
    { ownerKey :: Text
    , ownerValue :: Text
    }
    deriving (Eq, Show)

-- | @key=value@, as @--update-labels@ takes it.
renderOwnerLabel :: OwnerLabel -> Text
renderOwnerLabel o = o.ownerKey <> "=" <> o.ownerValue

-- | A GCP project identifier.
newtype Project = Project {projectId :: Text}
    deriving (Eq, Ord, Show)

-- | A GCP zone.
newtype Zone = Zone {zoneName :: Text}
    deriving (Eq, Ord, Show)

-- | A GCP region.
newtype Region = Region {regionName :: Text}
    deriving (Eq, Ord, Show)

-------------------------------------------------------------------------------

data Report
    = RunGcloud !GcloudCommand !Binary.Report
    | RunAdc !Binary.Report
    deriving (Show)

-- | The various gcloud invocations that 'Core' knows how to run.
data GcloudCommand
    = AdcPrintAccessToken
    | ConfigGetAccount
    deriving (Show)

-- | Builds a 'CreateProcess' for a gcloud invocation.
gcloudCommand :: Command "gcloud" GcloudCommand
gcloudCommand = Command $ \cmd -> case cmd of
    AdcPrintAccessToken ->
        gcloudProc ["auth", "application-default", "print-access-token"]
    ConfigGetAccount ->
        gcloudProc activeAccountArgs

-- | A provider for the @gcloud@ binary. For Phase 1 we assume @gcloud@ is on
-- @PATH@; callers can override with a real installer if they prefer.
gcloud :: Track' (Binary "gcloud")
gcloud = Track $ \_ ->
    op "gcloud" nodeps $ \actions ->
        actions
            { help = "gcloud CLI on PATH"
            , ref = mkRef "gcloud" ("gcloud" :: Text)
            }

{- | Validates Application Default Credentials.

Mind what this does /not/ say: every @gcloud@ invocation in this tree, and
'printAccessToken', acts as gcloud's /active account/, which is a separate
credential from the application-default one and may belong to somebody else.
This node passing says a client library could authenticate; it says nothing
about who the other GCP nodes will act as. 'declaredAccount' is the node
that does.
-}
applicationDefaultCredentials :: Reporter Report -> Track' (Binary "gcloud") -> Op
applicationDefaultCredentials r gcloudTrack =
    withBinary gcloudTrack gcloudCommand AdcPrintAccessToken $ \up ->
        op "gcp-adc" nodeps $ \actions ->
            actions
                { help = "validates GCP Application Default Credentials"
                , ref = mkRef "gcp-adc" ("application-default-credentials" :: Text)
                , up = up r'
                , check = checkAdc
                }
  where
    r' = contramap RunAdc r

    checkAdc :: IO CheckResult
    checkAdc = do
        (code, _out, _err) <-
            readCreateProcessWithExitCode
                (gcloudProc ["auth", "application-default", "print-access-token"])
                ""
        pure $ interpretAdc code

-- | The verdict drawn from @gcloud auth application-default
-- print-access-token@'s exit code, split out for testability.
interpretAdc :: ExitCode -> CheckResult
interpretAdc ExitSuccess = Success
interpretAdc (ExitFailure n) = Failure ("gcloud ADC not available (exit " <> Text.pack (show n) <> ")")

-------------------------------------------------------------------------------
-- The active account

-- | The account (a user's or a service account's email) gcloud should act as.
newtype Account = Account {accountEmail :: Text}
    deriving (Eq, Ord, Show)

{- | The arguments reading the account gcloud will act as. It is the
@core/account@ property, so it honours @CLOUDSDK_CORE_ACCOUNT@ and the active
configuration alike, which is exactly what every other invocation does.
-}
activeAccountArgs :: [String]
activeAccountArgs = ["config", "get-value", "account"]

-- | Append @--account@ to a gcloud argument list.
withAccount :: Account -> [String] -> [String]
withAccount a args = args <> ["--account", Text.unpack a.accountEmail]

{- | Asserts that gcloud's active account is the declared one, and refuses
otherwise.

Every GCP node shells out to @gcloud@, which acts as whichever account is
active on the machine; with several Google accounts logged in, a graph would
otherwise silently run as the wrong one. A recipe that knows who it means to
be puts this node under its other GCP nodes (where 'applicationDefaultCredentials'
used to stand alone), so a mismatch fails this node and blocks the rest
before anything is created.

It never /changes/ the active account: that is the operator's machine
configuration, shared with everything else on it. Its @up@ re-reads and
throws on anything but a match, saying what to run. Nothing is done on
@down@.

The address itself is not in the node's notes, which every pass prints
(@run tree@, the reporters, @serve@'s @/dag@): they carry 'accountDigest'
instead, so a changed declaration still changes the representative. The
reference is keyed on the address, but a 'Salmon.Op.Ref.Ref' is a hash of its
key and never shows it. The address is named only in the failure text, that
is on a mismatch or with no active account, where the operator needs it.
-}
declaredAccount :: Reporter Report -> Track' (Binary "gcloud") -> Account -> Op
declaredAccount _r gcloudTrack acct =
    withBinary gcloudTrack gcloudCommand ConfigGetAccount $ \_run ->
        op "gcp-account" nodeps $ \actions ->
            actions
                { help = "asserts the account gcloud acts as"
                , notes = ["declared account digest: " <> digest]
                , ref = mkRef "gcp-account" acct.accountEmail
                , up = refuseUnlessDeclared
                , check = checkAccount
                }
  where
    digest = accountDigest acct

    checkAccount :: IO CheckResult
    checkAccount = uncurry (interpretAccount acct) <$> readActiveAccount

    refuseUnlessDeclared :: IO ()
    refuseUnlessDeclared = do
        result <- checkAccount
        case result of
            Success -> pure ()
            Failure why ->
                throwIO . userError . Text.unpack $
                    why
                        <> "; refusing to act as another identity (gcloud config set account "
                        <> acct.accountEmail
                        <> ", or export CLOUDSDK_CORE_ACCOUNT)"
            other -> throwIO (userError ("could not establish gcloud's active account: " <> show other))

{- | What 'declaredAccount' shows of the account in its notes: @sha256:@ and
the first 16 hex digits of the SHA-256 of the address, stripped and
case-folded (two spellings of one address show the same digest). Changing
the declared account still changes what 'Salmon.Op.Dag.sameRepresentative'
compares, as the address in the note used to.

It keeps the address off the page, not out of reach: an address is easy to
guess and the digest is unkeyed, so anyone holding a candidate can confirm
it. The address is not a secret, and no secret goes through this.
-}
accountDigest :: Account -> Text
accountDigest acct =
    "sha256:" <> Text.take 16 (Text.concat (map hex (ByteString.unpack (SHA256.hash normalised))))
  where
    normalised = Text.encodeUtf8 (Text.toCaseFold (Text.strip acct.accountEmail))
    hex w =
        let s = showHex w ""
         in Text.pack (if length s == 1 then '0' : s else s)

-- | Runs @gcloud config get-value account@: its exit code and stdout.
readActiveAccount :: IO (ExitCode, ByteString)
readActiveAccount = do
    (code, out, _err) <- readCreateProcessWithExitCode (gcloudProc activeAccountArgs) ""
    pure (code, out)

{- | The verdict drawn from @gcloud config get-value account@.

With no account set, gcloud exits 0 and prints @(unset)@ on stderr, leaving
stdout empty (older releases printed it on stdout), so both spellings count
as none. Addresses are compared without regard to case, as Google does.
-}
interpretAccount :: Account -> ExitCode -> ByteString -> CheckResult
interpretAccount _ (ExitFailure n) _ =
    Failure ("could not read gcloud's active account (exit " <> Text.pack (show n) <> ")")
interpretAccount acct ExitSuccess out
    | Text.null active || active == "(unset)" =
        Failure ("gcloud has no active account, declared " <> acct.accountEmail)
    | Text.toCaseFold active == Text.toCaseFold (Text.strip acct.accountEmail) = Success
    | otherwise =
        Failure ("gcloud's active account is " <> active <> ", declared " <> acct.accountEmail)
  where
    active = Text.strip (Text.decodeUtf8With TextError.lenientDecode out)

{- | Fetches a fresh OAuth2 access token for gcloud's /active account/ (not
the application-default credentials; see 'declaredAccount' for pinning who
that is).

This is the credential a container registry expects for username
@oauth2accesstoken@ -- see "SreBox.Gcp.CloudRunDeploy", which feeds this
straight into "Salmon.Builtin.Nodes.Podman".@login@'s @IO Text@ password
argument so a fresh token is fetched right when @up@ runs rather than
baked into the graph when it was built (tokens like this are short-lived,
typically ~1h).
-}
printAccessToken :: IO Text
printAccessToken = do
    (code, out, err) <-
        readCreateProcessWithExitCode
            (gcloudProc ["auth", "print-access-token"])
            ""
    case code of
        ExitSuccess -> pure (Text.strip (Text.decodeUtf8 out))
        ExitFailure n ->
            throwIO (userError ("gcloud auth print-access-token failed (exit " <> show n <> "): " <> Text.unpack (Text.decodeUtf8With TextError.lenientDecode err)))

-------------------------------------------------------------------------------
-- Teardown

{- | Runs a teardown action only if the node's own check says the effect is
actually there.

@gcloud@ treats "delete something absent" as an error (@404@, @Service ...
could not be found@, or even @API has not been used in project ...@ when the
service was never enabled), and "Salmon.Actions.UpDown" contains a failing
@down@ by leaving that node standing and marking every /predecessor/
'Blocked'. A node that was never created therefore blocks the teardown of
everything it was declared on top of -- including, for a recipe that owns its
project, the project delete that would have swept it all. That is how four
half-built sandbox projects survived their own @run down@.

A node's check is deliberately never consulted /for/ teardown (it answers
"does my effect need creating", not "is it still there"), so this is the node
author's own business rather than something the driver can do. Erring toward
not-running is the safe direction here: 'Failure' means the effect is gone or
unreachable, and re-running @down@ costs nothing.
-}
downIfPresent :: IO CheckResult -> IO () -> IO ()
downIfPresent runCheck act = do
    result <- runCheck
    case result of
        Success -> act
        _ -> pure ()

-------------------------------------------------------------------------------
-- Presence

{- | What a @describe@ (or a listing) said about whether a resource is there.

A non-zero exit of @gcloud ... describe@ is not, on its own, an answer: a
token being renewed, a network error or a 5xx exit the same way as a
resource that does not exist. Read as "not found", such a failure makes
@up@ create a resource that exists (GCP answers "already exists" to every
retry and the node fails, blocking all behind it) and makes 'downIfPresent'
skip a delete silently. So only GCP saying the resource was not found
('isNotFound') is 'Absent'; any other failure is 'Undetermined'.
-}
data Presence
    = Present
    | Absent
    | -- | the question could not be asked; the text says why (public: an exit
      -- code and gcloud's first error line, which names resources, not secrets)
      Undetermined Text
    deriving (Eq, Show)

{- | Whether gcloud's standard error says the resource was not found: the
API's @404@ reason (@notFound@), its gRPC-style status (@NOT_FOUND@), or the
sentence gcloud prints for a Compute resource (@The resource '...' was not
found@).
-}
isNotFound :: ByteString -> Bool
isNotFound err = any (`ByteString.isInfixOf` err) ["was not found", "notFound", "NOT_FOUND"]

-- | 'Presence' from a @describe@'s exit code and standard error.
describePresence :: ExitCode -> ByteString -> Presence
describePresence ExitSuccess _ = Present
describePresence (ExitFailure n) err
    | isNotFound err = Absent
    | otherwise = Undetermined (Text.pack ("exit " <> show n) <> errorLine err)

-- | The first non-empty line of gcloud's standard error, prefixed by @": "@.
errorLine :: ByteString -> Text
errorLine err =
    case filter (not . Text.null) (map Text.strip (Text.lines (Text.decodeUtf8With TextError.lenientDecode err))) of
        (l : _) -> ": " <> l
        [] -> ""

{- | The 'CheckResult' for a 'Presence': 'Absent' is 'Failure' with the given
reason, 'Undetermined' is 'Unknown' (ran, could not tell), so that a check
that could not ask is never read as "go and create it".
-}
presenceCheck :: Text -> Presence -> CheckResult
presenceCheck _ Present = Success
presenceCheck absent Absent = Failure absent
presenceCheck _ (Undetermined _) = Unknown

{- | The @up@ of a node whose effect is "this resource exists": creates only
on 'Absent'. (The one-shot drivers run @up@ on 'Unknown' too, so the check
being 'Unknown' is not enough: @up@ has to ask again itself.)

Asks first, at most @attempts@ times @delay@ microseconds apart (the pace of
'retryingIO'): 'Present' is done; 'Undetermined' asks again, and throws once
the attempts are spent; 'Absent' runs @create@. A @create@ that throws is
followed by one more ask at once, so that "already exists" (a create racing
another, or one GCP applied while reporting an error) settles as 'Present';
otherwise it counts as an attempt, which keeps 'retryingIO''s patience with
a freshly enabled API. An exception from @ask@ itself is not retried.
-}
ensurePresent :: Int -> Int -> IO Presence -> IO () -> IO ()
ensurePresent attempts delay ask create = go attempts
  where
    go n = do
        presence <- ask
        case presence of
            Present -> pure ()
            Undetermined why
                | n <= 1 -> throwIO (userError ("could not tell whether the resource exists: " <> Text.unpack why))
                | otherwise -> threadDelay delay >> go (n - 1)
            Absent -> do
                result <- try create
                case result of
                    Right () -> pure ()
                    Left (e :: SomeException) -> do
                        settled <- ask
                        case settled of
                            Present -> pure ()
                            _
                                | n <= 1 -> throwIO e
                                | otherwise -> threadDelay delay >> go (n - 1)

{- | 'downIfPresent' for a 'Presence': 'Present' runs the teardown, 'Absent'
skips it, and 'Undetermined' throws rather than skipping silently, so that a
@down@ that could not tell fails loudly and leaves the node standing (its
predecessors blocked) instead of reporting a teardown that never happened.
-}
downUnlessAbsent :: IO Presence -> IO () -> IO ()
downUnlessAbsent ask act = do
    presence <- ask
    case presence of
        Present -> act
        Absent -> pure ()
        Undetermined why -> throwIO (userError ("could not tell whether the resource exists, not deleting: " <> Text.unpack why))

-------------------------------------------------------------------------------
-- Eventual consistency

{- | Runs an action, retrying on failure with a fixed delay, rethrowing the
last failure.

GCP grants access asynchronously, past the point where the thing granting it
reports success. Two cases hit this tree, both found by
@salmon-apps@'s @salmon-gcp-toy@ against a real project:

* a __freshly enabled API__ answers @PERMISSION_DENIED ... (or it may not
  exist)@ to the very next create, for up to about a minute, even for a
  project owner;
* a __freshly created service account__ is not yet resolvable by the service
  owning the resource a binding names it on.

So a node whose @up@ can run moments after such a grant retries rather than
failing the whole traversal, since a one-shot driver has no other way to
wait. A genuine permission error still fails the node, just later.
-}
retryingIO :: Int -> Int -> IO () -> IO ()
retryingIO = retryingWhen (const True)

{- | 'retryingIO' for the failures the predicate accepts only; any other is
rethrown at once. For an action that leaves something behind each time it
fails, or fails slowly: a Cloud Run deploy makes a revision per attempt.
-}
retryingWhen :: (SomeException -> Bool) -> Int -> Int -> IO () -> IO ()
retryingWhen worthIt attempts delay act = do
    result <- try act
    case result of
        Right () -> pure ()
        Left (e :: SomeException)
            | attempts <= 1 || not (worthIt e) -> throwIO e
            | otherwise -> threadDelay delay >> retryingWhen worthIt (attempts - 1) delay act

-- | Attempts for a create that may follow an API enablement: 6 over ~50s.
afterEnableRetries :: Int
afterEnableRetries = 6

-- | Delay between those attempts.
afterEnableDelay :: Int
afterEnableDelay = 10000000

-------------------------------------------------------------------------------
-- CLI helpers

{- | A @gcloud@ process with the given sub-command arguments, and @--quiet@.

Every invocation is non-interactive on purpose. No process a node starts
reads the pass's standard input (see "Salmon.Builtin.Nodes.Binary".'Binary.detachedStdin'),
so a prompt could never be answered anyway: without @--quiet@ gcloud prints
it, reads end-of-file, and the node fails with the prompt's text (\"Would you
like to enable and retry?\") for an error. With it, gcloud takes the default
or says plainly that input was required.
-}
gcloudProc :: [String] -> CreateProcess
gcloudProc args = proc "gcloud" (quietly args)

{- | Append @--quiet@ to a gcloud argument list unless it is already there.
It goes among gcloud's own flags: before a @--@, after which the words are
somebody else's (the remote command of a @gcloud compute ssh@).
-}
quietly :: [String] -> [String]
quietly args
    | "--quiet" `elem` flags = args
    | otherwise = flags <> ["--quiet"] <> rest
  where
    (flags, rest) = break (== "--") args

{- | The same for a script of @gcloud@ calls run by a shell, which
'gcloudProc' never sees: the line to put first.
-}
disablePromptsLine :: Text
disablePromptsLine = "export CLOUDSDK_CORE_DISABLE_PROMPTS=1"

-- | Append @--project@ to a gcloud argument list.
withProject :: Project -> [String] -> [String]
withProject p args = args <> ["--project", Text.unpack p.projectId]

-- | Append @--zone@ to a gcloud argument list.
withZone :: Zone -> [String] -> [String]
withZone z args = args <> ["--zone", Text.unpack z.zoneName]

-- | Append @--region@ to a gcloud argument list.
withRegion :: Region -> [String] -> [String]
withRegion rgn args = args <> ["--region", Text.unpack rgn.regionName]
