{-# LANGUAGE OverloadedStrings #-}

module Salmon.Builtin.Nodes.Gcp.CloudRun (
    IngressSetting (..),
    SecretBinding (..),
    renderSecretBinding,
    CloudRunOptions (..),
    defaultCloudRunOptions,
    OwnerLabel (..),
    renderOwnerLabel,
    Ownership (..),
    interpretOwnership,
    CloudRunService (..),
    cloudRunService,
    interpretServiceDescribe,
    interpretServicePresence,
    Rollout (..),
    interpretRollout,
    unmountedSecretVolumes,
    secretMountPaths,
    ApiNotReady (..),
    apiNotReady,
    worthRetrying,
    deployingWith,
    Report (..),
    CloudRunCommand (..),
    cloudRunCommand,
) where

import Control.Exception (Exception, SomeException, fromException, throwIO)
import Data.Aeson (Value (..), eitherDecodeStrict)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Foldable (toList)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import GHC.IO.Exception (ExitCode (..))
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (CreateProcess)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), CommandFailed (..), withBinary, withBinaryArgAtUp)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Gcp.Core (OwnerLabel (..), Project (..), Region (..), gcloudProc, renderOwnerLabel, withProject, withRegion)
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = RunCloudRunCommand !CloudRunCommand !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

-- | Ingress settings for a CloudRun service.
data IngressSetting
    = All
    | Internal
    | InternalAndLoadBalancing
    deriving (Eq, Show)

renderIngress :: IngressSetting -> Text
renderIngress All = "all"
renderIngress Internal = "internal"
renderIngress InternalAndLoadBalancing = "internal-and-cloud-load-balancing"

{- | One Secret Manager secret made visible to the container, either as a
file or as an environment variable.

The file form is what credentials want. An environment variable is readable
by anything that can list the process's environment and tends to end up in
logs and crash reports; a mounted file can be read once at start-up and has
a path that is not printed by accident.

Mounting has one wrinkle that has bitten everyone who has done this with
@libpq@: __Cloud Run's secret volumes are read-only and cannot be chmod'ed__,
and libpq refuses a client key whose mode is wider than @0600@. The way
through is to mount somewhere neutral and have the entrypoint copy the
files, which is what "SreBox.Gcp.PostgrestCloudRun" generates.
-}
data SecretBinding
    = -- | mounted at this absolute path
      SecretFile FilePath Text Text
    | -- | injected as this environment variable
      SecretEnvVar Text Text Text
    deriving (Eq, Show)

-- | gcloud's own @--set-secrets@ syntax: @TARGET=SECRET:VERSION@.
renderSecretBinding :: SecretBinding -> Text
renderSecretBinding (SecretFile path name version) =
    Text.pack path <> "=" <> name <> ":" <> version
renderSecretBinding (SecretEnvVar var name version) =
    var <> "=" <> name <> ":" <> version

{- | The knobs beyond "run this image", grouped so that adding one does not
break every record construction in the tree.
-}
data CloudRunOptions = CloudRunOptions
    { croSecrets :: [SecretBinding]
    , croCpu :: Maybe Text
    , croMemory :: Maybe Text
    , croConcurrency :: Maybe Int
    , croTimeoutSeconds :: Maybe Int
    , croPort :: Maybe Int
    , croAllowUnauthenticated :: Bool
    -- ^ whether the service answers unauthenticated callers. 'False' (the
    -- default) leaves the deploy alone rather than passing
    -- @--no-allow-unauthenticated@, so a service fronted by a load balancer
    -- or governed by an org policy is not fought with on every pass.
    , croInvokerIamCheckDisabled :: Bool
    -- ^ @--no-invoker-iam-check@: the service answers every caller without
    -- consulting IAM at all. This is the way to make a service public under
    -- an organization whose @iam.allowedPolicyMemberDomains@ policy forbids
    -- the @allUsers@ binding that 'croAllowUnauthenticated' asks for: there,
    -- @gcloud run deploy --allow-unauthenticated@ deploys fine, only warns
    -- that the binding was refused, and the service answers 403 to everyone.
    -- Being part of the service's spec rather than a separate IAM write, it
    -- either deploys or fails. 'False' (the default) leaves the deploy alone.
    , croMinInstances :: Maybe Int
    -- ^ @--min-instances@: how many instances stay up with no traffic.
    -- 'Nothing' (the default) leaves the deploy alone, which for a new
    -- service is Cloud Run's scale-to-zero. A service with a background loop
    -- (a scheduler tick, a lease) needs at least one, and needs
    -- 'croCpuAlwaysAllocated' with it: an idle instance is otherwise kept
    -- but given no CPU outside a request. Unsetting it does not put a
    -- service back to zero; say @Just 0@.
    , croCpuAlwaysAllocated :: Bool
    -- ^ @--no-cpu-throttling@: CPU is allocated for the instance's whole
    -- life rather than only while it handles a request ("instance-based
    -- billing"). 'False' (the default) leaves the deploy alone rather than
    -- passing @--cpu-throttling@, so turning this off again is not something
    -- a redeploy does.
    , croOwner :: Maybe OwnerLabel
    -- ^ a label that says this declaration made the service. 'Nothing' (the
    -- default) is the node this module always made: the name is the whole
    -- identity, a deploy lands on whatever service has it and @down@ deletes
    -- it. With a label, see 'OwnerLabel'.
    }
    deriving (Eq, Show)

-- 'OwnerLabel' and 'renderOwnerLabel' live in "Salmon.Builtin.Nodes.Gcp.Core"
-- (an instance carries one too) and are re-exported here.

-- | Whose a service of the declared name is, as far as its labels say.
data Ownership
    = -- | no service has the name
      Absent
    | -- | the service carries the label
      Ours
    | -- | a service has the name and not the label
      Foreign
    | -- | the listing failed or was not what this module reads
      Undetermined Text
    deriving (Eq, Show)

-- | Nothing set: the same deploy this module made before these knobs existed.
defaultCloudRunOptions :: CloudRunOptions
defaultCloudRunOptions =
    CloudRunOptions
        { croSecrets = []
        , croCpu = Nothing
        , croMemory = Nothing
        , croConcurrency = Nothing
        , croTimeoutSeconds = Nothing
        , croPort = Nothing
        , croAllowUnauthenticated = False
        , croInvokerIamCheckDisabled = False
        , croMinInstances = Nothing
        , croCpuAlwaysAllocated = False
        , croOwner = Nothing
        }

-- | A CloudRun service.
data CloudRunService = CloudRunService
    { crsName :: Text
    , crsProject :: Project
    , crsRegion :: Region
    , crsImage :: Text
    , crsEnv :: Map Text Text
    , crsServiceAccount :: Text
    , crsIngress :: IngressSetting
    , crsMaxInstances :: Maybe Int
    , crsOptions :: CloudRunOptions
    }
    deriving (Eq, Show)

{- | Deploys a CloudRun service from an image already pushed to Artifact
Registry.

A deploy is made once per @up@, unless gcloud says that the Cloud Run API
itself is not usable yet ('worthRetrying'): each deploy makes a revision, so
one whose container cannot start would leave six of them.

A deploy that sets secrets over a service that mounts some takes those mounts
off first ('RunDeployRemounting'), or gcloud leaves their volumes behind.
-}
cloudRunService :: Reporter Report -> Track' (Binary "gcloud") -> CloudRunService -> Op
cloudRunService r gcloudTrack svc =
    withBinaryArgAtUp gcloudTrack cloudRunCommand $ \deploy ->
        withBinary gcloudTrack cloudRunCommand (RunDelete svc) $ \delete ->
            op "gcp-cloudrun-service" nodeps $ \actions ->
                actions
                    { help = Text.unwords ["deploys CloudRun service", svc.crsName]
                    , notes =
                        [ "owned through the label " <> renderOwnerLabel owner <> ": a service of this name without it is neither deployed over nor deleted"
                        | Just owner <- [svc.crsOptions.croOwner]
                        ]
                    , ref = mkRef "gcp-cloudrun-service" (svc.crsProject.projectId, svc.crsRegion.regionName, svc.crsName)
                    , up = deployingWith Core.afterEnableRetries Core.afterEnableDelay refusingForeign readSecretMounts svc (\cmd -> deploy cmd (contramap (RunCloudRunCommand cmd) r))
                    , -- Presence, not the image: a service running an older
                      -- image than the one declared is still there to delete.
                      -- Checking the image here made `down` skip every service
                      -- whose tag had moved with the code since its deploy.
                      down = case svc.crsOptions.croOwner of
                        Nothing -> Core.downIfPresent (uncurry interpretServicePresence <$> describeService) (delete r')
                        Just owner -> deletingOurs owner (delete r')
                    , check = checkService
                    }
  where
    r' = contramap (RunCloudRunCommand (RunDeploy svc)) r

    -- Asked through a listing, not @describe@: a listing that finds nothing
    -- exits 0 with an empty array, where a failed @describe@ cannot be told
    -- from a service that is not there.
    readOwnership :: OwnerLabel -> IO (Ownership, ByteString)
    readOwnership owner = do
        (code, out, err) <-
            readCreateProcessWithExitCode
                (prepare cloudRunCommand (RunListNamed svc))
                ""
        pure (interpretOwnership owner svc.crsName code (Text.decodeUtf8With TextError.lenientDecode out), err)

    refusingForeign :: IO ()
    refusingForeign = case svc.crsOptions.croOwner of
        Nothing -> pure ()
        Just owner -> do
            (ownership, err) <- readOwnership owner
            case ownership of
                Absent -> pure ()
                Ours -> pure ()
                Foreign ->
                    throwIO . userError . Text.unpack $
                        "a CloudRun service named "
                            <> svc.crsName
                            <> " exists without the label "
                            <> renderOwnerLabel owner
                            <> "; refusing to deploy over a service this declaration did not make"
                Undetermined why
                    | apiNotReady err -> throwIO (ApiNotReady (undetermined <> ": the Cloud Run API is not enabled, or not yet"))
                    | otherwise -> throwIO (userError (Text.unpack undetermined))
                  where
                    undetermined = "could not establish whose CloudRun service " <> svc.crsName <> " is (" <> why <> "); not deploying"

    deletingOurs :: OwnerLabel -> IO () -> IO ()
    deletingOurs owner act = do
        (ownership, _err) <- readOwnership owner
        case ownership of
            Ours -> act
            Absent -> pure ()
            -- somebody else's: not this node's to remove, and nothing of
            -- this node's is left standing
            Foreign -> pure ()
            Undetermined why ->
                throwIO . userError . Text.unpack $
                    "could not establish whose CloudRun service " <> svc.crsName <> " is (" <> why <> "); not deleting"

    describeService :: IO (ExitCode, Text)
    describeService = do
        (code, out, _err) <-
            readCreateProcessWithExitCode
                (prepare cloudRunCommand (RunDescribe svc))
                ""
        pure (code, Text.decodeUtf8 out)

    -- Only a deploy that sets secrets replaces their mounts, so only that one
    -- asks. A describe that fails (no such service, most often) is no mount.
    readSecretMounts :: IO [Text]
    readSecretMounts
        | null svc.crsOptions.croSecrets = pure []
        | otherwise = do
            (code, out) <- describeService
            pure $ case (code, eitherDecodeStrict (Text.encodeUtf8 out)) of
                (ExitSuccess, Right v) -> secretMountPaths v
                _ -> []

    checkService :: IO CheckResult
    checkService = uncurry (interpretServiceDescribe svc) <$> describeService

{- | The verdict drawn from @gcloud run services describe --format=json@'s
exit code and output, split out for testability.

The service is satisfied only when what it runs is what was declared, in
these respects, the first four compared /exactly/ against the service's template (the
revision a deploy would create):

* __the image__, by equality: @img:1@ is not @img:10@, which a substring
  match called the same;
* __the service account__;
* __the plain environment variables__, as a set. @gcloud run deploy
  --set-env-vars@ /replaces/ the service's variables, so a variable the
  service has and the declaration does not is drift too, as is one that has
  a different value or is missing. Variables bound from Secret Manager
  ('croSecrets') have no @value@ and are the secrets' business, not
  compared here.
* __the scaling knobs, when declared__: 'croMinInstances' against the
  template's @autoscaling.knative.dev/minScale@ annotation (absent reads as
  0) and 'croCpuAlwaysAllocated' against @run.googleapis.com/cpu-throttling@
  being @false@. An undeclared knob is not compared, the same way it is not
  passed to the deploy, so whatever the service has is left alone.

* __the last deploy__ ('interpretRollout'): Cloud Run takes a new template
  first and starts its revision after, so the template alone says "deployed"
  while an older revision serves. One that failed is a 'Failure', one still
  going is 'Unknown', and a @status@ that does not say changes nothing.
* __secret volumes nothing mounts__, when the declaration has 'croSecrets':
  the next deploy removes them. Without 'croSecrets' it would not, so they
  are not reported.

The traffic is not read: a service pinned to an older revision stays pinned
through a deploy, which could then never satisfy this check.

Every drift is named in the 'Failure', which is what makes @run up@ deploy
again. The reason gives names, never an environment variable's value: those
go into reports. Output that is not the JSON this expects is 'Unknown' — the
check ran and could not tell — rather than a 'Failure' that would redeploy
every pass.
-}
interpretServiceDescribe :: CloudRunService -> ExitCode -> Text -> CheckResult
interpretServiceDescribe _ (ExitFailure n) _ =
    Failure ("CloudRun service not found (exit " <> Text.pack (show n) <> ")")
interpretServiceDescribe svc ExitSuccess outText =
    case eitherDecodeStrict (Text.encodeUtf8 outText) of
        Left _ -> Unknown
        Right v -> case templateOf v of
            Nothing -> Unknown
            Just tmpl
                | Just owner <- svc.crsOptions.croOwner
                , Map.lookup owner.ownerKey (labelsOf v) /= Just owner.ownerValue ->
                    Failure ("CloudRun service found without the label " <> renderOwnerLabel owner <> ": not made by this declaration")
                | otherwise -> case (drifts svc tmpl, interpretRollout v) of
                    ([], RolloutRunning) -> Unknown
                    (ds, rollout) -> verdict (ds <> failedRollout rollout <> leftovers v)
  where
    verdict [] = Success
    verdict ds = Failure ("CloudRun service found but differs from what is declared: " <> Text.intercalate "; " ds)

    failedRollout (RolloutFailed why) = [why <> "; `gcloud run services describe " <> svc.crsName <> "` has the message"]
    failedRollout _ = []

    leftovers v =
        [ "secret volumes that no container mounts: " <> Text.intercalate ", " names
        | not (null svc.crsOptions.croSecrets)
        , names@(_ : _) <- [unmountedSecretVolumes v]
        ]

-- | How the service's last deploy went, as far as its @status@ says.
data Rollout
    = -- | the newest revision is ready
      RolloutDone
    | -- | Cloud Run has not finished with it
      RolloutRunning
    | -- | it ended without a ready revision; the text is public
      RolloutFailed Text
    | -- | the @status@ is absent or does not say
      RolloutUnsaid
    deriving (Eq, Show)

{- | Reads a service's @status@ in the order gcloud does
(@api_lib\/run\/condition.py@): an @observedGeneration@ that is not the
@generation@ means the conditions are about an earlier deploy; then the
@Ready@ condition, @True@, @False@ or @Unknown@ (still going). A @Ready@
service whose newest revision is not the ready one still runs an older one.

A failure names the condition's @reason@, "one-word CamelCase" in the API's
documentation, and only when it is one. The @message@ next to it is free
text, which may quote a command line or whatever the container's start-up
was given, so it is never shown.
-}
interpretRollout :: Value -> Rollout
interpretRollout v
    | Just seen <- number =<< objectField "observedGeneration" status
    , Just wanted <- number =<< (objectField "generation" =<< objectField "metadata" v)
    , seen /= wanted =
        RolloutRunning
    | otherwise = case fmap Text.toLower . textField "status" =<< ready of
        Just "false" -> RolloutFailed ("the last deploy did not become ready (" <> reason <> ")" <> revisions)
        Just "unknown" -> RolloutRunning
        Just "true"
            | behind -> RolloutFailed ("the newest revision is not the ready one" <> revisions)
            | otherwise -> RolloutDone
        _
            | behind -> RolloutRunning
            | otherwise -> RolloutUnsaid
  where
    status = maybe Null id (objectField "status" v)
    ready = case objectField "conditions" status of
        Just (Array cs) -> case [c | c <- toList cs, textField "type" c == Just "Ready"] of
            (c : _) -> Just c
            [] -> Nothing
        _ -> Nothing
    reason = case textField "reason" =<< ready of
        Just t | isWord t -> t
        _ -> "no reason given"
    isWord t = not (Text.null t) && Text.length t <= 64 && Text.all (\c -> isAsciiLower c || isAsciiUpper c || isDigit c) t
    created = nonEmpty "latestCreatedRevisionName"
    latestReady = nonEmpty "latestReadyRevisionName"
    nonEmpty k = case textField k status of
        Just t | not (Text.null t) -> Just t
        _ -> Nothing
    behind = isJust created && isJust latestReady && created /= latestReady
    revisions = case (created, latestReady) of
        (Just c, Just y) | c /= y -> ": the newest revision is " <> c <> ", the last ready one " <> y
        (Just c, Nothing) -> ": the newest revision is " <> c <> ", and none was ever ready"
        _ -> ""
    number (Number n) = Just n
    number _ = Nothing

textField :: Text -> Value -> Maybe Text
textField k v = case objectField k v of
    Just (String t) -> Just t
    _ -> Nothing

arrayField :: Text -> Value -> [Value]
arrayField k v = case objectField k v of
    Just (Array xs) -> toList xs
    _ -> []

-- | The revision template's @spec@, 'Null' when there is none.
templateSpec :: Value -> Value
templateSpec v = maybe Null id (objectField "spec" v >>= objectField "template" >>= objectField "spec")

-- | The names of the template's volumes that hold a secret.
secretVolumes :: Value -> [Text]
secretVolumes v = [n | vol <- arrayField "volumes" (templateSpec v), isJust (objectField "secret" vol), Just n <- [textField "name" vol]]

-- | The secret volumes of a service that none of its containers mounts.
unmountedSecretVolumes :: Value -> [Text]
unmountedSecretVolumes v = filter (`notElem` mounted) (secretVolumes v)
  where
    mounted = [n | c <- arrayField "containers" (templateSpec v), m <- arrayField "volumeMounts" c, Just n <- [textField "name" m]]

{- | Where the container that a deploy changes mounts secret volumes. That is
the only container or, of several, the one with a port, as gcloud picks it
(@api_lib\/run\/container_resource.py@).
-}
secretMountPaths :: Value -> [Text]
secretMountPaths v = case arrayField "containers" (templateSpec v) of
    [c] -> paths c
    cs | (c : _) <- filter (not . null . arrayField "ports") cs -> paths c
    _ -> []
  where
    paths c =
        [ p
        | m <- arrayField "volumeMounts" c
        , Just n <- [textField "name" m]
        , n `elem` secretVolumes v
        , Just p <- [textField "mountPath" m]
        ]

{- | The part of @up@ that decides what to run and whether to run it again,
split out for testability: ask whose the service is (which throws when it is
somebody else's), read its secret mounts, deploy; all of it again, at most
@attempts@ times @delay@ microseconds apart, while 'worthRetrying'.
-}
deployingWith :: Int -> Int -> IO () -> IO [Text] -> CloudRunService -> (CloudRunCommand -> IO ()) -> IO ()
deployingWith attempts delay refuse readMounts svc deploy =
    Core.retryingWhen worthRetrying attempts delay $ do
        refuse
        mounts <- readMounts
        deploy (if null mounts then RunDeploy svc else RunDeployRemounting svc mounts)

-- | The Cloud Run API could not be asked, for a reason that passes ('apiNotReady').
newtype ApiNotReady = ApiNotReady Text

instance Show ApiNotReady where
    show (ApiNotReady why) = Text.unpack why

instance Exception ApiNotReady

-- | Whether a failed attempt is one that waiting mends: see 'apiNotReady'.
worthRetrying :: SomeException -> Bool
worthRetrying e
    | Just (ApiNotReady _) <- fromException e = True
    | Just failed <- fromException e = apiNotReady (commandFailed_stderr failed)
    | otherwise = False

{- | Whether gcloud's standard error says that the __Cloud Run API__ refused
the call itself, as it does for a while after it is enabled: it is disabled
or was never used (Google's own text says to wait and retry), or a @run.*@
permission is denied @(or it may not exist)@, which a project owner got from
a fresh API (@resources\/gcp-toy-validation.md@).

Not another API's disabled message nor another service's permission: those
reach a deploy through a revision that could not start (an image or a secret
it may not read), and each retry would make one more. For the same reason
nothing is worth a retry once gcloud speaks of a revision.
-}
apiNotReady :: ByteString -> Bool
apiNotReady err = not madeRevision && (disabled || denied)
  where
    said = Text.unwords (Text.words (Text.decodeUtf8With TextError.lenientDecode err))
    has = (`Text.isInfixOf` said)
    madeRevision = has "Revision '" || has "Creating Revision"
    disabled = has "/apis/api/run.googleapis.com/overview" || has "API [run.googleapis.com] not enabled on project"
    -- each piece is about one permission: what one said is not read as another's
    denied = or ["run." `Text.isPrefixOf` p && "(or it may not exist)" `Text.isInfixOf` p | p <- drop 1 (Text.splitOn "Permission '" said)]

-- | A service's own labels (@metadata.labels@), GCP's included.
labelsOf :: Value -> Map Text Text
labelsOf v = case objectField "metadata" v >>= objectField "labels" of
    Just (Object o) -> Map.fromList [(Key.toText k, t) | (k, String t) <- KeyMap.toList o]
    _ -> Map.empty

objectField :: Text -> Value -> Maybe Value
objectField k (Object o) = KeyMap.lookup (Key.fromText k) o
objectField _ _ = Nothing

{- | The verdict drawn from @gcloud run services list --filter
metadata.name=NAME --format=json@: its exit code and output, the declared
label and the declared name.

The filter is not trusted to be exact: only the entries whose
@metadata.name@ /is/ the name count, so a listing that matched more (a
substring, a prefix) does not make somebody else's service ours, nor ours
somebody else's.
-}
interpretOwnership :: OwnerLabel -> Text -> ExitCode -> Text -> Ownership
interpretOwnership _ _ (ExitFailure n) _ = Undetermined ("listing exited " <> Text.pack (show n))
interpretOwnership owner name ExitSuccess outText =
    case eitherDecodeStrict (Text.encodeUtf8 outText) of
        Right (Array entries) ->
            case [e | e <- toList entries, (objectField "metadata" e >>= objectField "name") == Just (String name)] of
                [] -> Absent
                named
                    | all ((== Just owner.ownerValue) . Map.lookup owner.ownerKey . labelsOf) named -> Ours
                    | otherwise -> Foreign
        _ -> Undetermined "the listing is not a JSON array"

-- | The revision template's @spec@: its first container and its service account.
data Template = Template
    { tmplImage :: Maybe Text
    , tmplServiceAccount :: Maybe Text
    , tmplEnv :: Map Text Text
    -- ^ the plain variables only
    , tmplAnnotations :: Map Text Text
    -- ^ the template's @metadata.annotations@, where the scaling knobs live
    }

templateOf :: Value -> Maybe Template
templateOf v = do
    tmpl <- field "spec" v >>= field "template"
    spec <- field "spec" tmpl
    let container = case field "containers" spec of
            Just (Array cs) | (c : _) <- toList cs -> Just c
            _ -> Nothing
        envEntries = case container >>= field "env" of
            Just (Array es) -> toList es
            _ -> []
        plain e = case (field "name" e, field "valueFrom" e) of
            (Just (String n), Nothing) -> Just (n, maybe "" id (textOf =<< field "value" e))
            _ -> Nothing
    pure
        Template
            { tmplImage = textOf =<< (container >>= field "image")
            , tmplServiceAccount = textOf =<< field "serviceAccountName" spec
            , tmplEnv = Map.fromList (mapMaybe plain envEntries)
            , tmplAnnotations = case field "metadata" tmpl >>= field "annotations" of
                Just (Object o) -> Map.fromList [(Key.toText k, t) | (k, String t) <- KeyMap.toList o]
                _ -> Map.empty
            }
  where
    field k (Object o) = KeyMap.lookup (Key.fromText k) o
    field _ _ = Nothing
    textOf (String t) = Just t
    textOf _ = Nothing

drifts :: CloudRunService -> Template -> [Text]
drifts svc t =
    concat
        [ [ "image is " <> shown got <> ", not " <> svc.crsImage
          | got <- [t.tmplImage]
          , got /= Just svc.crsImage
          ]
        , [ "service account is " <> shown got <> ", not " <> svc.crsServiceAccount
          | got <- [t.tmplServiceAccount]
          , got /= Just svc.crsServiceAccount
          ]
        , [ "environment variable " <> k <> " is " <> why
          | (k, why) <- envDrift
          ]
        , [ "min instances is " <> got <> ", not " <> Text.pack (show n)
          | Just n <- [svc.crsOptions.croMinInstances]
          , let got = Map.findWithDefault "0" "autoscaling.knative.dev/minScale" t.tmplAnnotations
          , got /= Text.pack (show n)
          ]
        , [ "CPU is throttled outside requests, not always allocated"
          | svc.crsOptions.croCpuAlwaysAllocated
          , Map.lookup "run.googleapis.com/cpu-throttling" t.tmplAnnotations /= Just "false"
          ]
        ]
  where
    shown = maybe "unset" id
    envDrift =
        [(k, "missing") | k <- Map.keys svc.crsEnv, not (Map.member k t.tmplEnv)]
            <> [(k, "not the declared value") | (k, v) <- Map.toList svc.crsEnv, Just got <- [Map.lookup k t.tmplEnv], got /= v]
            <> [(k, "set but not declared") | k <- Map.keys t.tmplEnv, not (Map.member k svc.crsEnv)]

-- | Whether the service exists at all, whatever it runs: what @down@ asks.
interpretServicePresence :: ExitCode -> Text -> CheckResult
interpretServicePresence (ExitFailure n) _ = Failure ("CloudRun service not found (exit " <> Text.pack (show n) <> ")")
interpretServicePresence ExitSuccess _ = Success

-------------------------------------------------------------------------------

data CloudRunCommand
    = RunDeploy CloudRunService
    | {- | the same deploy, over a service that mounts secrets at these paths:
      it takes the mounts off first. @--set-secrets@ replaces them all
      either way, but gcloud (596.0.2, @SecretVolumeChanges.Adjust@) takes
      the volumes they had for another container's, and leaves them in the
      service with nothing mounting them. Volumes that hold no secret, and
      their mounts, are not touched.
      -}
      RunDeployRemounting CloudRunService [Text]
    | RunDescribe CloudRunService
    | RunDelete CloudRunService
    | -- | the services of the region that have this one's name: none, or one
      RunListNamed CloudRunService
    deriving (Show)

{- | The @--set-secrets@ family. One flag carrying every binding, not one
flag per binding: gcloud treats a repeated @--set-secrets@ as a replacement
rather than an addition, so the per-binding form silently deploys with only
the last one.
-}
optionArgs :: CloudRunOptions -> [String]
optionArgs opts =
    concat
        [ if null opts.croSecrets
            then []
            else ["--set-secrets", Text.unpack (Text.intercalate "," (map renderSecretBinding opts.croSecrets))]
        , maybe [] (\v -> ["--cpu", Text.unpack v]) opts.croCpu
        , maybe [] (\v -> ["--memory", Text.unpack v]) opts.croMemory
        , maybe [] (\v -> ["--concurrency", show v]) opts.croConcurrency
        , maybe [] (\v -> ["--timeout", show v]) opts.croTimeoutSeconds
        , maybe [] (\v -> ["--port", show v]) opts.croPort
        , ["--allow-unauthenticated" | opts.croAllowUnauthenticated]
        , ["--no-invoker-iam-check" | opts.croInvokerIamCheckDisabled]
        , maybe [] (\v -> ["--min-instances", show v]) opts.croMinInstances
        , ["--no-cpu-throttling" | opts.croCpuAlwaysAllocated]
        , maybe [] (\o -> ["--update-labels", Text.unpack (renderOwnerLabel o)]) opts.croOwner
        ]

cloudRunCommand :: Command "gcloud" CloudRunCommand
cloudRunCommand = Command $ \cmd -> case cmd of
    RunDeploy svc -> deploying svc []
    RunDeployRemounting svc paths -> deploying svc ["--remove-volume-mount", Text.unpack (Text.intercalate "," paths)]
    RunDescribe svc ->
        gcloudProc $
            withProject svc.crsProject
                ( withRegion svc.crsRegion
                    [ "run"
                    , "services"
                    , "describe"
                    , Text.unpack svc.crsName
                    , "--format=json"
                    ]
                )
    RunDelete svc ->
        gcloudProc $
            withProject svc.crsProject
                ( withRegion svc.crsRegion
                    [ "run"
                    , "services"
                    , "delete"
                    , Text.unpack svc.crsName
                    , "--quiet"
                    ]
                )
    RunListNamed svc ->
        gcloudProc $
            withProject svc.crsProject
                ( withRegion svc.crsRegion
                    [ "run"
                    , "services"
                    , "list"
                    , "--filter"
                    , "metadata.name=" <> Text.unpack svc.crsName
                    , "--format=json"
                    ]
                )
  where
    deploying :: CloudRunService -> [String] -> CreateProcess
    deploying svc extra =
        gcloudProc $
            withProject svc.crsProject
                ( withRegion svc.crsRegion
                    ( [ "run"
                      , "deploy"
                      , Text.unpack svc.crsName
                      , "--image"
                      , Text.unpack svc.crsImage
                      , "--service-account"
                      , Text.unpack svc.crsServiceAccount
                      , "--ingress"
                      , Text.unpack (renderIngress svc.crsIngress)
                      ]
                        <> concatMap (\(k, v) -> ["--set-env-vars", Text.unpack k <> "=" <> Text.unpack v]) (Map.toList svc.crsEnv)
                        <> maybe [] (\n -> ["--max-instances", show n]) svc.crsMaxInstances
                        <> optionArgs svc.crsOptions
                        <> extra
                    )
                )
