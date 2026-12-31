{- | Turns up a GCE instance and then runs a Salmon binary on it over SSH,
composing the builtins under "Salmon.Builtin.Nodes.Gcp" with the existing
'Self.uploadAndCallSelfAsSudo' machinery -- the piece @specs/gcloud-support.md@
section 6 calls "the objective" and which nothing before this module actually
wired up.

The SSH trust model is plan section 5's Option B (project-metadata SSH-CA):
we generate an SSH CA once with "Salmon.Builtin.Nodes.Keys" (so its private
key is treated like any other salmon-managed secret, per section 14, rather
than a bare 'FilePath' the caller has to have produced out of band), push the
CA's public key into project metadata with
'Salmon.Builtin.Nodes.Gcp.SshAccess.installMetadataCaKey', and sign a
short-lived client certificate for the connecting user with 'Keys.signKey'.
'Keys.signKey' writes that certificate next to the client's private key as
@\<key\>-cert.pub@, which is exactly the name @ssh -i \<key\>@ auto-loads, so
'SshAccess.sshAvailable' probing with that private key exercises the same
certificate the eventual @ssh@ call to run the self binary will use.

Dependency shape: the self-upload-and-call step depends on 'sshAvailable'
succeeding (and on every 'vmp_beforeCall' node, which in turn depends on it) (plan section 4's own recommendation, not followed by its section
6 pseudocode) rather than only on the instance's GCE-level @RUNNING@ status,
because @RUNNING@ says nothing about sshd being reachable yet.

The machine at the other end is believed on sight unless 'vmp_hostTrust' says
'TrustHostCertificates'.
-}
module SreBox.Gcp.VmProvision (
    VmProvisionConfig (..),
    provisionedVm,
    provisionedVmReadingHost,
    provisionedVmReading,
    handOff,
    clientOpts,
    Report (..),

    -- * Knowing the host before the first connection
    HostTrust (..),
    HostCertificates (..),
    HostKeySource (..),
    hostCertificates,
    withGuestAttributes,

    -- * Making the instance trust the CA
    caTrustStartupScript,
    caTrustStartupScriptFile,
    withStartupScriptFile,
) where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as Text

import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Nodes.Binary (Binary)
import qualified Salmon.Builtin.Nodes.Deferred as Deferred
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.SshAccess as SshAccess
import Salmon.Builtin.Nodes.Gcp.Core (Project (..), Zone (..))
import Salmon.Builtin.Nodes.Keys (SSHKeyPair (..))
import qualified Salmon.Builtin.Nodes.Keys as Keys
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import qualified Salmon.Builtin.Nodes.SshHostCertificate as HostCert
import System.FilePath (takeDirectory, (</>))
import Salmon.Builtin.Nodes.Keys.Certificate (parsePublicKey)
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = RunCompute !Compute.Report
    | RunSshAccess !SshAccess.Report
    | RunKeys !Keys.Report
    | RunSelf !Self.Report
    | -- | 'provisionedVmReadingHost': the hand-off's own nested walk.
      RunHandOff !Deferred.Report
    deriving (Show)

-------------------------------------------------------------------------------

{- | Everything needed to bring up a GCE VM over SSH and hand it the rest of
its setup as a @directive@, run by a re-uploaded copy of the calling binary.

The SSH endpoint (host/port/user) is supplied by the caller rather than
derived from the 'Compute.Instance', mirroring
@specs/gcloud-support.md@ section 6's own signature: an ephemeral instance's
address generally is not known until after 'up' runs. A caller that knows the
host (a declared internal address, a second pass handed the address by its
driver) writes it in 'vmp_sshHost' and uses 'provisionedVm'; one that does not
(a reserved external address, which GCP picks) gives a read of it to
'provisionedVmReadingHost' instead.
-}
data VmProvisionConfig directive = VmProvisionConfig
    { vmp_name :: Text
    -- ^ a unique name for this provisioning declaration, used as the 'Ref' key.
    , vmp_instance :: Compute.Instance
    , vmp_ca :: SSHKeyPair
    -- ^ the CA whose public key is pushed into project metadata. Nothing on
    -- an instance reads that key by itself: the instance has to boot with a
    -- startup script that does, which is 'caTrustStartupScript' (written to
    -- a file by 'caTrustStartupScriptFile', a node for 'vmp_prerequisites',
    -- and named in 'vmp_instance' by 'withStartupScriptFile').
    , vmp_clientIdentity :: SSHKeyPair
    -- ^ the key salmon connects with, signed by 'vmp_ca'.
    , vmp_sshUser :: Text
    , vmp_sshHost :: Text
    , vmp_sshPort :: Int
    , vmp_hostTrust :: HostTrust
    -- ^ what makes the machine that answers the right one. 'AcceptNewHostKey'
    -- is what this recipe always did, and renders what it did.
    , vmp_prerequisites :: [Op]
    -- ^ nodes that must be up /before the instance is created/ -- a
    -- startup-script file the instance's metadata points at, a firewall rule
    -- its sshd needs, the address it claims. They inject into the instance
    -- rather than into this recipe's root, because a root only orders itself
    -- after both, which would let the instance boot first.
    , vmp_beforeCall :: Ssh.ClientOpts -> [Op]
    -- ^ nodes that must be up /after ssh answers and before the self binary
    -- runs/ -- files the remote directive will read once it is there
    -- (migrations, generated secrets), uploaded with the same signed key
    -- and known-hosts file this recipe connects with, which is why they are
    -- handed the 'Ssh.ClientOpts' rather than left to find them. Each one
    -- depends on the ssh probe and the remote call depends on each of them.
    -- @const []@ when nothing needs to precede the call.
    , vmp_remoteDir :: FilePath
    -- ^ where the self binary is uploaded on the VM.
    , vmp_selfPath :: Self.SelfPath
    , vmp_directiveTrack :: Track' directive
    , vmp_directive :: directive
    }

{- | How the ssh connections of this recipe know the machine at the other end.

It matters most at the first one: it carries the binary and its directive,
which may hold what the machine is to keep secret.
-}
data HostTrust
    = -- | whatever host key answers first is believed, and remembered
      -- (@StrictHostKeyChecking=accept-new@). An impostor on the path to a
      -- new machine is not noticed; a machine made again at the address is
      -- let in too.
      AcceptNewHostKey
    | -- | only a machine holding a certificate of the CA, for this
      -- instance's name; no connection is made on any other terms
      TrustHostCertificates HostCertificates
    deriving (Eq, Show)

{- | The instance makes its host key and keeps the private half. The public
half reaches this machine by 'hc_hostKey', is signed here, and the
certificate goes to the instance over a connection that accepts that key only
("Salmon.Builtin.Nodes.SshHostCertificate").

Nothing secret is ever in metadata or in a startup script, which everybody
who may read the project's instances, and every process on the instance, can
read: what is there is the CA's /public/ key.
-}
data HostCertificates = HostCertificates
    { hc_ca :: SSHKeyPair
    -- ^ the CA for hosts. It may be 'vmp_ca' (a user's certificate does not
    -- pass for a host's) or one of its own.
    , hc_name :: Text
    -- ^ the certificate's only principal, and the name the host is checked
    -- under. Never the address: addresses are given to other machines.
    , hc_dir :: FilePath
    -- ^ where the public key, the certificate and the known-hosts file of
    -- the instance are kept, all of them public
    , hc_validity :: Keys.HostCertValidity
    , hc_hostKey :: HostKeySource
    , hc_policy :: SshAccess.ProbePolicy
    -- ^ how long a new instance is given to publish its key, then to let
    -- the login in
    }
    deriving (Eq, Show)

-- | Where the instance's public host key is learnt.
data HostKeySource
    = -- | from its guest attributes, through GCP's API
      -- ('SshAccess.readGuestHostKey'). The instance is created with the
      -- metadata this needs; one that exists without it never publishes.
      GuestAttributes
    | -- | from a file with the public key, which somebody checked: for an
      -- instance that exists already (its serial console prints the
      -- fingerprints at first boot)
      HostPublicKeyFile FilePath
    deriving (Eq, Show)

{- | Certificates by this CA, with the choices most callers want: the key from
the guest attributes, the name being the instance's internal DNS name
(@NAME.ZONE.c.PROJECT.internal@, which no other instance has at the same
time), the files under @hosts\/@ next to the CA.
-}
hostCertificates :: SSHKeyPair -> Compute.Instance -> HostCertificates
hostCertificates ca inst =
    HostCertificates
        { hc_ca = ca
        , -- a domain-scoped project is @example.com:name@
          hc_name = Text.replace ":" "." (Text.intercalate "." [inst.instanceName, inst.instanceZone.zoneName, "c", inst.instanceProject.projectId, "internal"])
        , hc_dir = ca.sshKeyDir </> "hosts"
        , hc_validity = Keys.defaultHostCertValidity
        , hc_hostKey = GuestAttributes
        , hc_policy = SshAccess.defaultProbePolicy
        }

{- | The instance with the metadata 'GuestAttributes' needs. 'provisionedVm'
applies it by itself; a caller that declares the same instance a second time
does it too, so that both declarations create the same machine.
-}
withGuestAttributes :: Compute.Instance -> Compute.Instance
withGuestAttributes inst =
    inst{Compute.instanceMetadata = uncurry Map.insert SshAccess.guestAttributesMetadata inst.instanceMetadata}

{- | The startup script that makes an instance trust the CA 'provisionedVm'
publishes -- the piece 'SshAccess.installMetadataCaKey' deliberately does not
do: it puts the CA's public key in project metadata, and nothing on a GCE
instance reads that key by itself.

Given the login user (the principal the client certificate names, i.e.
'vmp_sshUser'), the script: waits for the @ssh-ca@ project attribute and
writes it to @\/etc\/ssh\/salmon_ca.pub@; points sshd's @TrustedUserCAKeys@ at
it; creates the user (without OS Login a principal has to be a local
account); gives it passwordless sudo ('Self.uploadAndCallSelfAsSudoWith' runs
the uploaded binary under sudo); makes sure @rsync@ is there for the upload;
and restarts sshd. Idempotent, because a startup script runs on every boot.

The wait loop is load-bearing. The key is published just before the instance
is created, and "just before" is not "already visible from inside the guest":
a bare @curl -f@ that meets a 404 aborts the whole script under @set -e@,
leaving a machine with no CA, no login user and an sshd that was never
restarted -- one nobody can log into, fixable only by a reset. That is the
reason this lives here rather than in each consumer's copy.

The user is spliced into shell unquoted, so it must be a plain account name;
it comes from the declaration, never from input.
-}
caTrustStartupScript :: Text -> Text
caTrustStartupScript user =
    Text.unlines
        [ "#!/bin/bash"
        , "set -eux"
        , "for attempt in $(seq 1 30); do"
        , "  if curl -fsS -H 'Metadata-Flavor: Google' \\"
        , "      http://metadata.google.internal/computeMetadata/v1/project/attributes/ssh-ca \\"
        , "      > /etc/ssh/salmon_ca.pub; then break; fi"
        , "  echo \"ssh-ca not in metadata yet (attempt $attempt)\"; sleep 2"
        , "done"
        , "test -s /etc/ssh/salmon_ca.pub"
        , "chmod 644 /etc/ssh/salmon_ca.pub"
        , "grep -qxF 'TrustedUserCAKeys /etc/ssh/salmon_ca.pub' /etc/ssh/sshd_config \\"
        , "  || echo 'TrustedUserCAKeys /etc/ssh/salmon_ca.pub' >> /etc/ssh/sshd_config"
        , "id -u " <> user <> " >/dev/null 2>&1 || useradd -m -s /bin/bash " <> user
        , "printf '%s ALL=(ALL) NOPASSWD:ALL\\n' " <> user <> " > /etc/sudoers.d/" <> user
        , "chmod 440 /etc/sudoers.d/" <> user
        , "command -v rsync >/dev/null || { apt-get update -qq && apt-get install -y rsync; }"
        , "systemctl restart ssh || systemctl restart sshd"
        ]

{- | 'caTrustStartupScript' written to a local file, as a node: @gcloud@ takes
a startup script by path (@--metadata-from-file@), so the file has to exist
before the instance is created. Belongs in 'vmp_prerequisites'.
-}
caTrustStartupScriptFile :: FilePath -> Text -> Op
caTrustStartupScriptFile path user =
    FS.filecontents (FS.FileContents path (caTrustStartupScript user))

{- | Points an instance's @startup-script@ metadata at a local file, replacing
whichever one it named and leaving every other metadata file alone.
-}
withStartupScriptFile :: FilePath -> Compute.Instance -> Compute.Instance
withStartupScriptFile path inst =
    inst{Compute.instanceMetadataFiles = Map.insert "startup-script" path inst.instanceMetadataFiles}

{- | How this recipe's ssh, rsync and probe all authenticate: the signed
client key, and a known-hosts file kept beside it rather than in the calling
user's @~\/.ssh@.

The second half matters as much as the first. These machines are disposable
and their addresses are not: rebuild a VM behind a reserved IP and every
later connection fails with @REMOTE HOST IDENTIFICATION HAS CHANGED@ against
the entry the /previous/ machine left behind. Keeping the file next to the
key scopes that record to this recipe (and lets
'SshAccess.sshAvailable' clear a stale entry when it sees one), instead of
leaving a landmine in a file the operator shares with everything else.

Under 'TrustHostCertificates' that file is not used: the host is known by the CA
alone, strictly, and nothing is ever forgotten or accepted.
-}
clientOpts :: VmProvisionConfig directive -> Ssh.ClientOpts
clientOpts cfg = case cfg.vmp_hostTrust of
    AcceptNewHostKey -> login{Ssh.optKnownHosts = Just (takeDirectory key </> "known_hosts")}
    TrustHostCertificates hc -> HostCert.caClientOpts (caKnownHostsPath hc) hc.hc_name login
  where
    key = Keys.privateKeyPath cfg.vmp_clientIdentity
    login = Ssh.noClientOpts{Ssh.optIdentity = Just key, Ssh.optExtra = port}
    -- the upload and the remote call have no port of their own to give ssh
    port = case cfg.vmp_hostTrust of
        TrustHostCertificates _ | cfg.vmp_sshPort /= 22 -> [("Port", show cfg.vmp_sshPort)]
        _ -> []

caKnownHostsPath :: HostCertificates -> FilePath
caKnownHostsPath hc = hc.hc_dir </> Text.unpack hc.hc_name <> ".known_hosts"

hostCertificate :: HostCertificates -> Keys.HostCertificate
hostCertificate hc =
    Keys.HostCertificate
        { Keys.hostCertCa = Keys.SSHCertificateAuthority hc.hc_ca
        , Keys.hostCertIdentifier = Keys.KeyIdentifier ("host-" <> hc.hc_name)
        , Keys.hostCertPrincipals = [Keys.Principal hc.hc_name]
        , Keys.hostCertValidity = hc.hc_validity
        , Keys.hostCertPublicKey = hc.hc_dir </> Text.unpack hc.hc_name <> ".pub"
        }

{- | Creates the instance, installs SSH-CA trust, waits for SSH to answer,
then uploads and runs a copy of the calling binary against 'vmp_directive'.
-}
provisionedVm ::
    forall directive.
    (FromJSON directive, ToJSON directive) =>
    Reporter Report ->
    Track' (Binary "gcloud") ->
    Track' (Binary "ssh-keygen") ->
    VmProvisionConfig directive ->
    Op
provisionedVm r gcloudTrack keygenTrack cfg =
    op "gcp-vm-provision" (deps [handOff r cfg (vm : signedClient : hostIdentity)]) $ \actions ->
        actions
            { help = provisionHelp cfg
            , ref = mkRef "gcp-vm-provision" cfg.vmp_name
            }
  where
    (vm, signedClient, hostIdentity) = machine r gcloudTrack keygenTrack cfg

{- | 'provisionedVm' for a host that is not known when the graph is declared
-- an instance behind a reserved external address, which GCP picks -- so that
one pass creates the machine /and/ provisions it.

The host is a read (@'Compute.readAddress' addr@, typically) done once the
instance is up, and everything that has to name the machine -- the ssh probe,
the 'vmp_beforeCall' uploads, the remote call -- is a
"Salmon.Builtin.Nodes.Deferred" sub-graph built from what the read found.
The instance, the CA and the signed client key name nothing and stay
ordinary nodes, declared and ordered as in 'provisionedVm'.

Of the config, 'vmp_sshHost' is overwritten with the host read (give it
anything), and the completion function is applied after that: it is where a
'vmp_beforeCall' that needs the host is set, since one written in the config
would have to close over a host nobody has yet.

Three things follow from the hand-off being a nested walk, beyond what
'Salmon.Builtin.Nodes.Deferred.deferred' says of any:

* The node that makes the read answer has to be up before the instance is:
  the address belongs in 'vmp_prerequisites', where an instance claiming it
  by name needs it anyway.
* The 'vmp_beforeCall' nodes are walked /down/ by this node's @down@ along
  with the probe and the call, dependencies included. Whatever they stand on
  that is also declared elsewhere should be injected into this recipe's node
  rather than into them.
* A read that finds nothing fails this node's @up@ (nothing is provisioned
  at a guess) and makes its @down@ a no-op.
-}
provisionedVmReadingHost ::
    forall directive.
    (FromJSON directive, ToJSON directive) =>
    Reporter Report ->
    Track' (Binary "gcloud") ->
    Track' (Binary "ssh-keygen") ->
    -- | the ssh host, once the instance is up; e.g. @Compute.readAddress addr@
    IO (Maybe Text) ->
    -- | completes the config with the host just read
    (Text -> VmProvisionConfig directive -> VmProvisionConfig directive) ->
    VmProvisionConfig directive ->
    Op
provisionedVmReadingHost r gcloudTrack keygenTrack readHost complete =
    provisionedVmReading r gcloudTrack keygenTrack readHost id complete

{- | 'provisionedVmReadingHost' for a hand-off that needs more than the host
from the pass: the read returns a value, the host is taken from it, and the
completion function gets all of it. @salmon-tunnel@'s GCP edge reads the
reserved address /and/ the kits' public keys, the latter going into the
directive the edge runs. Everything 'provisionedVmReadingHost' says holds;
it is this function with @id@ for the host.
-}
provisionedVmReading ::
    forall directive a.
    (FromJSON directive, ToJSON directive) =>
    Reporter Report ->
    Track' (Binary "gcloud") ->
    Track' (Binary "ssh-keygen") ->
    -- | what the hand-off needs, once the instance is up; 'Nothing' fails it
    IO (Maybe a) ->
    -- | the ssh host in it
    (a -> Text) ->
    -- | completes the config with what was read
    (a -> VmProvisionConfig directive -> VmProvisionConfig directive) ->
    VmProvisionConfig directive ->
    Op
provisionedVmReading r gcloudTrack keygenTrack readIt hostOf complete cfg =
    op "gcp-vm-provision" (deps [foldl inject late (vm : signedClient : hostIdentity)]) $ \actions ->
        actions
            { help = provisionHelp cfg
            , notes = ["ssh host read once the instance is up"]
            , ref = mkRef "gcp-vm-provision" cfg.vmp_name
            }
  where
    (vm, signedClient, hostIdentity) = machine r gcloudTrack keygenTrack cfg

    late :: Op
    late =
        Deferred.deferred
            (contramap RunHandOff r)
            Deferred.Deferred
                { Deferred.deferredName = "gcp-vm-provision:" <> cfg.vmp_name
                , Deferred.deferredHelp =
                    Text.unwords ["reads the address of", cfg.vmp_instance.instanceName, "then waits for ssh and runs the self binary on it"]
                , Deferred.deferredRead = readIt
                , Deferred.deferredGraph = \x -> handOff r (complete x cfg{vmp_sshHost = hostOf x}) []
                }

provisionHelp :: VmProvisionConfig directive -> Text
provisionHelp cfg =
    Text.unwords ["provisions GCE VM", cfg.vmp_instance.instanceName, "over SSH and runs the self binary on it"]

{- | The half that names no host: the instance (after the CA is published and
every 'vmp_prerequisites' node), the client key signed by that CA, and under
'TrustHostCertificates' what lets the host be known (its key read once the
instance is there, the certificate for it, the CA's known-hosts line).
-}
machine ::
    Reporter Report ->
    Track' (Binary "gcloud") ->
    Track' (Binary "ssh-keygen") ->
    VmProvisionConfig directive ->
    (Op, Op, [Op])
machine r gcloudTrack keygenTrack cfg = (vm, signedClient, hostIdentity)
  where
    rCompute = contramap RunCompute r
    rSshAccess = contramap RunSshAccess r
    rKeys = contramap RunKeys r

    -- The CA's public key has to be in project metadata *before* the
    -- instance boots: the instance's startup script reads it from there to
    -- set sshd's TrustedUserCAKeys, and a boot that happens first trusts
    -- nobody until the next one.
    vm :: Op
    vm =
        foldl
            inject
            (Compute.gceInstance rCompute gcloudTrack inst)
            (sshCa : cfg.vmp_prerequisites)

    inst :: Compute.Instance
    inst = case cfg.vmp_hostTrust of
        TrustHostCertificates hc | hc.hc_hostKey == GuestAttributes -> withGuestAttributes cfg.vmp_instance
        _ -> cfg.vmp_instance

    hostIdentity :: [Op]
    hostIdentity = case cfg.vmp_hostTrust of
        AcceptNewHostKey -> []
        TrustHostCertificates hc ->
            [ Keys.signHostKey rKeys keygenTrack (hostCertificate hc) `inject` (hostKey hc `inject` vm)
            , HostCert.caKnownHosts (HostCert.CaKnownHosts hc.hc_name (Keys.publicKeyPath hc.hc_ca) (caKnownHostsPath hc))
                `inject` Keys.sshKey rKeys keygenTrack hc.hc_ca
            ]

    hostKey :: HostCertificates -> Op
    hostKey hc =
        HostCert.hostKeyFile
            HostCert.HostKeyFile
                { HostCert.hkfHost = cfg.vmp_instance.instanceName
                , HostCert.hkfSource = source
                , HostCert.hkfRead = readIt
                , HostCert.hkfPolicy = policy
                , HostCert.hkfPath = (hostCertificate hc).hostCertPublicKey
                }
      where
        (source, readIt, policy) = case hc.hc_hostKey of
            GuestAttributes ->
                ( "the instance's guest attributes, through GCP's API"
                , SshAccess.readGuestHostKey (SshAccess.GuestHostKey cfg.vmp_instance.instanceProject cfg.vmp_instance.instanceZone cfg.vmp_instance.instanceName)
                , hc.hc_policy
                )
            -- a file is there or it is not
            HostPublicKeyFile path -> (Text.pack path, Keys.readKeyFile parsePublicKey path, SshAccess.ProbePolicy 1 0)

    caKey :: Op
    caKey = Keys.sshKey rKeys keygenTrack cfg.vmp_ca

    sshCa :: Op
    sshCa =
        SshAccess.installMetadataCaKey
            rSshAccess
            gcloudTrack
            (SshAccess.MetadataSshCa cfg.vmp_instance.instanceProject (Keys.publicKeyPath cfg.vmp_ca))
            `inject` caKey

    signedClient :: Op
    signedClient =
        Keys.signKey
            rKeys
            keygenTrack
            (Keys.SSHCertificateAuthority cfg.vmp_ca)
            (Keys.KeyIdentifier cfg.vmp_sshUser)
            [Keys.Principal cfg.vmp_sshUser]
            cfg.vmp_clientIdentity

{- | The half that names the host ('vmp_sshHost'): the ssh probe, standing on
the nodes given, then the upload of the self binary and every
'vmp_beforeCall' node (each waiting for the probe), then the remote call,
which waits for all of them.

The node returned is the call itself, so these are edges of the call and not
of something beside it: a probe that never answers blocks the upload and the
call, and under @run serve@ the call cannot start while an upload is still in
flight. Exported for the test that says so (@Test.DeferredSpec@).
-}
handOff ::
    forall directive.
    (FromJSON directive, ToJSON directive) =>
    Reporter Report ->
    VmProvisionConfig directive ->
    [Op] ->
    Op
handOff r cfg sshNeeds = packagesKept $ foldl inject (trackedGraph call) (uploaded : sshReady : beforeCall)
  where
    rSshAccess = contramap RunSshAccess r
    rSelf = contramap RunSelf r

    sshReady :: Op
    sshReady =
        foldl
            inject
            ( SshAccess.sshAvailable
                rSshAccess
                (SshAccess.SshEndpoint (Just cfg.vmp_sshUser) cfg.vmp_sshHost cfg.vmp_sshPort (clientOpts cfg))
            )
            ([foldl inject (installed hc) sshNeeds | TrustHostCertificates hc <- [cfg.vmp_hostTrust]] <> sshNeeds)

    installed :: HostCertificates -> Op
    installed hc =
        HostCert.installedHostCertificate
            HostCert.Installation
                { HostCert.insRemote = Ssh.Remote cfg.vmp_sshUser cfg.vmp_sshHost
                , HostCert.insPort = cfg.vmp_sshPort
                , HostCert.insClient = Ssh.noClientOpts{Ssh.optIdentity = Just (Keys.privateKeyPath cfg.vmp_clientIdentity)}
                , HostCert.insName = hc.hc_name
                , HostCert.insCertificate = hostCertificate hc
                , HostCert.insKnownHosts = caKnownHostsPath hc
                , HostCert.insPolicy = hc.hc_policy
                }

    beforeCall :: [Op]
    beforeCall = [step `inject` sshReady | step <- cfg.vmp_beforeCall (clientOpts cfg)]

    -- The key this recipe just had signed lives at a path of its own
    -- choosing, which ssh has no reason to offer otherwise: hence the
    -- client options on both the upload and the call.
    upload :: Tracked' Self.RemoteSelf
    upload =
        Self.uploadSelfWith
            (clientOpts cfg)
            rSelf
            cfg.vmp_remoteDir
            (Self.Remote cfg.vmp_sshUser cfg.vmp_sshHost)
            cfg.vmp_selfPath

    -- The copy stands on the directory it goes into ('Self.uploadDirectory'),
    -- an ssh call too: declared again here standing on the probe (the same
    -- node, by its ref), else it would be the probe's sibling and could run
    -- before the VM answers.
    uploaded :: Op
    uploaded =
        foldl
            inject
            (trackedGraph upload `inject` sshReady)
            [ d `inject` sshReady
            | d <- Self.uploadDirectory (clientOpts cfg) rSelf (Self.Remote cfg.vmp_sshUser cfg.vmp_sshHost) cfg.vmp_remoteDir
            ]

    call :: Tracked' (Self.RemoteCall directive)
    call =
        Self.callSelfAsSudoWith
            (clientOpts cfg)
            rSelf
            Ssh.preExistingRemoteMachine
            upload.obj
            cfg.vmp_directiveTrack
            CLI.Up
            cfg.vmp_directive
