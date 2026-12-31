{-# LANGUAGE OverloadedStrings #-}

module Salmon.Builtin.Nodes.Gcp.SshAccess (
    SshEndpoint (..),
    ProbePolicy (..),
    defaultProbePolicy,
    sshAvailable,
    sshAvailableWithin,
    probeSsh,
    sshProbeArgs,
    waitSshReachable,
    waitReachableWith,
    SshUnreachable (..),
    MetadataSshCa (..),
    installMetadataCaKey,

    -- * A new instance's host key, through GCP's API
    GuestHostKey (..),
    readGuestHostKey,
    interpretGuestHostKeys,
    guestAttributesMetadata,
    Report (..),
    SshAccessCommand (..),
    sshAccessCommand,
) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception, throwIO)
import Control.Monad (void, when)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.IO.Exception (ExitCode (..))
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as TextError
import System.Process.ByteString (readCreateProcessWithExitCode)
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Gcp.Core (Project (..), Zone (..), errorLine, gcloudProc, withProject, withZone)
import Salmon.Builtin.Nodes.Keys.Certificate (PublicKey, hostKeyTypes, parsePublicKey)
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = RunSshAccessCommand !SshAccessCommand !Binary.Report
    | RunSshProbe !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

-- | An SSH endpoint to probe.
data SshEndpoint = SshEndpoint
    { sshUser :: Maybe Text
    -- ^ 'Nothing' connects as whatever @ssh@ defaults to (the local user),
    -- which is rarely the principal a signed certificate was issued for.
    , sshHost :: Text
    , sshPort :: Int
    , sshClientOpts :: Ssh.ClientOpts
    -- ^ the key to authenticate with, and where to keep host keys -- the
    -- same options the upload and the remote call will use, or the probe is
    -- not answering the question they are about to ask.
    }
    deriving (Eq, Show)

-- | How long 'sshAvailable'\'s 'up' keeps probing before giving up.
data ProbePolicy = ProbePolicy
    { probeAttempts :: Int
    , probeDelayMicros :: Int
    }
    deriving (Eq, Show)

-- | 30 attempts, 10s apart: a fresh VM's sshd is normally up well inside that.
defaultProbePolicy :: ProbePolicy
defaultProbePolicy = ProbePolicy 30 10000000

data SshUnreachable = SshUnreachable
    { unreachableHost :: Text
    , unreachableAttempts :: Int
    , unreachableLastError :: Text
    }
    deriving (Show)

instance Exception SshUnreachable

-- | 'sshAvailableWithin' 'defaultProbePolicy'.
sshAvailable :: Reporter Report -> SshEndpoint -> Op
sshAvailable = sshAvailableWithin defaultProbePolicy

{- | Verifies that an SSH endpoint is reachable, and /waits/ for it to be.

The 'up' is what makes this node a gate rather than an observation. With a
no-op 'up', a failing 'check' is simply followed by that no-op succeeding,
and everything depending on this node proceeds against an unreachable host
-- the opposite of what the node exists for. So 'up' re-probes on
'ProbePolicy' and throws 'SshUnreachable' if the host never answers, which
is what makes the one-shot drivers report dependants 'Blocked'.

Host keys are accepted on first sight (@StrictHostKeyChecking=accept-new@):
the host being probed is typically a VM created moments earlier, whose key
nothing could have known in advance, and under @BatchMode@ the default
policy would fail the probe forever. A /changed/ key is still refused.
-}
sshAvailableWithin :: ProbePolicy -> Reporter Report -> SshEndpoint -> Op
sshAvailableWithin policy _r endpoint =
    op "gcp-ssh-available" nodeps $ \actions ->
        actions
            { help = Text.unwords ["checks SSH is reachable on", endpoint.sshHost]
            , ref = mkRef "gcp-ssh-available" (endpoint.sshUser, endpoint.sshHost, endpoint.sshPort)
            , check = either (Failure . ("SSH not reachable: " <>)) (const Success) <$> probeSsh endpoint
            , up = waitSshReachable policy endpoint >>= either throwIO pure
            }

-------------------------------------------------------------------------------
-- The same probe without a node.

{- | One probe: @ssh -o ConnectTimeout=5 -o BatchMode=yes ... true@ against
the endpoint. 'Right' when it ran @true@ remotely, else 'Left' with the host
and ssh's own stderr (stripped), which is the "why not".

This is exactly what 'sshAvailableWithin'\'s 'check' runs, for a caller that
wants the answer without building an 'Op' (and without a driver to run it).
It waits no longer than ssh's own connect timeout, plus however long an
accepted connection takes to run @true@.
-}
probeSsh :: SshEndpoint -> IO (Either Text ())
probeSsh endpoint = do
    (code, _out, err) <- readCreateProcessWithExitCode (proc "ssh" (sshProbeArgs endpoint)) ""
    pure $ case code of
        ExitSuccess -> Right ()
        ExitFailure _ -> Left (endpoint.sshHost <> ": " <> Text.strip (Text.decodeUtf8With TextError.lenientDecode err))

-- | The argv 'probeSsh' passes to @ssh@ (pure, so it can be pinned).
sshProbeArgs :: SshEndpoint -> [String]
sshProbeArgs endpoint =
    [ "-o"
    , "ConnectTimeout=5"
    , "-o"
    , "BatchMode=yes"
    ]
        <> Ssh.clientArgs endpoint.sshClientOpts
        <> [ "-p"
           , show endpoint.sshPort
           , Text.unpack (maybe endpoint.sshHost (\u -> u <> "@" <> endpoint.sshHost) endpoint.sshUser)
           , "true"
           ]

{- | Probes until the endpoint answers or the 'ProbePolicy' runs out: what
'sshAvailableWithin'\'s 'up' does, returning the failure instead of
throwing it. 'Left' carries the host, the attempts spent and the last ssh
error. The wait is bounded by roughly
@probeAttempts * (5s connect timeout + probeDelayMicros)@.

A host key that no longer matches is forgotten from the endpoint's
known-hosts file (when it names one) and retried at once, as in the node.
A policy of zero (or fewer) attempts probes nothing and is 'Left'.
-}
waitSshReachable :: ProbePolicy -> SshEndpoint -> IO (Either SshUnreachable ())
waitSshReachable policy endpoint =
    waitReachableWith policy endpoint.sshHost onMismatch (probeSsh endpoint)
  where
    onMismatch = case endpoint.sshClientOpts.optKnownHosts of
        Just hosts -> Just (forgetHostKey hosts endpoint.sshHost)
        Nothing -> Nothing

{- | The retry loop behind 'waitSshReachable', over any single-attempt
probe; exported so the loop can be tested without ssh. The second argument
is the host named in 'SshUnreachable'; the third is what to run on a host
key mismatch before retrying at once ('Nothing' treats a mismatch like any
other failure). No delay follows the last attempt.
-}
waitReachableWith :: ProbePolicy -> Text -> Maybe (IO ()) -> IO (Either Text ()) -> IO (Either SshUnreachable ())
waitReachableWith policy host onMismatch probe = go policy.probeAttempts ""
  where
    go :: Int -> Text -> IO (Either SshUnreachable ())
    go remaining lastErr
        | remaining <= 0 =
            pure (Left (SshUnreachable host policy.probeAttempts lastErr))
        | otherwise = do
            result <- probe
            case result of
                Right () -> pure (Right ())
                Left err
                    -- A host key that no longer matches never resolves by
                    -- waiting: this is a machine rebuilt at an address salmon
                    -- reserved, so "same address, new host" is the expected
                    -- case rather than an attack. Forget the recorded key and
                    -- retry at once; if the mismatch somehow persists, the
                    -- ordinary budget still runs out and still fails.
                    | Ssh.isHostKeyMismatch err
                    , Just forget <- onMismatch -> do
                        forget
                        go (remaining - 1) err
                    | otherwise -> do
                        when (remaining > 1) $ threadDelay policy.probeDelayMicros
                        go (remaining - 1) err

-- ssh-keygen -R rewrites the file in place, and succeeds when there was
-- nothing to remove.
forgetHostKey :: FilePath -> Text -> IO ()
forgetHostKey hosts host =
    void $ readCreateProcessWithExitCode (proc "ssh-keygen" ["-R", Text.unpack host, "-f", hosts]) ""

-------------------------------------------------------------------------------

-- | Configuration for injecting an SSH CA public key via project metadata.
data MetadataSshCa = MetadataSshCa
    { sshCaProject :: Project
    , sshCaPublicKey :: FilePath
    }
    deriving (Eq, Show)

-- | Installs an SSH CA public key into project metadata so that GCE instances
-- trust it.
installMetadataCaKey :: Reporter Report -> Track' (Binary "gcloud") -> MetadataSshCa -> Op
installMetadataCaKey r gcloudTrack cfg =
    withBinary gcloudTrack sshAccessCommand (MetadataAddSshCa cfg) $ \up ->
        op "gcp-metadata-ssh-ca" nodeps $ \actions ->
            actions
                { help = Text.unwords ["installs SSH CA public key into project metadata"]
                , ref = mkRef "gcp-metadata-ssh-ca" (cfg.sshCaProject.projectId, cfg.sshCaPublicKey)
                , up = up r'
                }
  where
    r' = contramap (RunSshAccessCommand (MetadataAddSshCa cfg)) r

-------------------------------------------------------------------------------

{- | An instance whose host key is wanted.

The guest makes its host keys at its first boot, and the private halves never
leave it. On an instance created with 'guestAttributesMetadata', Google's
guest agent (or cloud-init, which does the same on GCE) then writes the
/public/ halves to the instance's guest attributes, under @hostkeys\/@, and
anybody with @compute.instances.getGuestAttributes@ reads them from the API,
over TLS and for that instance by project, zone and name: no part of the
network between here and the instance is believed. It is what @gcloud compute
ssh@ itself uses.

Who could lie: a process on the instance (any user there may write guest
attributes) and whoever controls the project. Neither is the impostor on the
network this is about, and the second owns the machine anyway.
-}
data GuestHostKey = GuestHostKey
    { guestProject :: Project
    , guestZone :: Zone
    , guestInstance :: Text
    }
    deriving (Eq, Show)

-- | The instance metadata that has the guest publish its host keys. Only a
-- first boot does it: set on an existing instance, it brings nothing.
guestAttributesMetadata :: (Text, Text)
guestAttributesMetadata = ("enable-guest-attributes", "TRUE")

-- | The instance's host key, of the first of 'hostKeyTypes' it has.
readGuestHostKey :: GuestHostKey -> IO (Either Text PublicKey)
readGuestHostKey g = do
    (code, out, err) <- readCreateProcessWithExitCode (prepare sshAccessCommand (GetGuestHostKeys g)) ""
    pure $ case code of
        ExitSuccess -> interpretGuestHostKeys out
        ExitFailure _ ->
            Left ("gcloud could not read them" <> errorLine err <> " (an instance created without " <> fst guestAttributesMetadata <> " never publishes its host keys)")

{- | The key in what @get-guest-attributes --format=json@ prints: a list of
@{"namespace", "key", "value"}@, the key being the ssh key type and the value
its base64. The API's own shape (the list under @queryValue.items@) is read
too. An entry that is not a whole key of the type it claims is a refusal, not
a reason to take the next one.
-}
interpretGuestHostKeys :: ByteString -> Either Text PublicKey
interpretGuestHostKeys out = do
    items <- maybe (Left "gcloud's answer is not the JSON expected") Right (Aeson.decodeStrict out >>= entries)
    case listToMaybe [ty <> " " <> v | ty <- hostKeyTypes, (k, v) <- items, k == ty] of
        Nothing -> Left "the instance has published no host key yet"
        Just line -> parsePublicKey line
  where
    entries (Aeson.Array xs) = Just [(k, v) | Aeson.Object o <- toList xs, text "namespace" o == Just "hostkeys", Just k <- [text "key" o], Just v <- [text "value" o]]
    entries (Aeson.Object o)
        | Just (Aeson.Object q) <- KeyMap.lookup "queryValue" o = KeyMap.lookup "items" q >>= entries
    entries _ = Nothing
    text k o = case KeyMap.lookup k o of
        Just (Aeson.String t) -> Just (Text.strip t)
        _ -> Nothing

-------------------------------------------------------------------------------

data SshAccessCommand
    = MetadataAddSshCa MetadataSshCa
    | GetGuestHostKeys GuestHostKey
    deriving (Show)

sshAccessCommand :: Command "gcloud" SshAccessCommand
sshAccessCommand = Command $ \cmd -> case cmd of
    MetadataAddSshCa cfg ->
        gcloudProc $
            withProject cfg.sshCaProject
                [ "compute"
                , "project-info"
                , "add-metadata"
                , "--metadata-from-file"
                , "ssh-ca=" <> cfg.sshCaPublicKey
                ]
    GetGuestHostKeys g ->
        gcloudProc $
            withProject g.guestProject $
                withZone
                    g.guestZone
                    [ "compute"
                    , "instances"
                    , "get-guest-attributes"
                    , Text.unpack g.guestInstance
                    , "--query-path=hostkeys/"
                    , "--format=json"
                    ]
