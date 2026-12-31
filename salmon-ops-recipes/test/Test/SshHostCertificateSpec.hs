{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Knowing an ssh host before the first connection:
"Salmon.Builtin.Nodes.Keys".@signHostKey@,
"Salmon.Builtin.Nodes.Keys.Certificate",
"Salmon.Builtin.Nodes.SshHostCertificate", the reading of a GCE instance's
host key ("Salmon.Builtin.Nodes.Gcp.SshAccess") and what
"SreBox.Gcp.VmProvision" makes of them.

/Layer 0/ ('tests'): argv, parsers, verdicts, options, the graph with and
without the option; the signing cases run the real @ssh-keygen@ in a
temporary directory.

/Layer 2/ ('sandboxTests'): a real sshd, in a podman container of
@debian:trixie@ with a port published on 127.0.0.1 for each daemon a case
starts; the client is this machine's ssh. Two groups:

* daemons with the identities an impostor could have, each asked for by the
  recipe's own options. Each case first reaches the same daemon with the
  checking off, so a refusal is about the identity and nothing else;
* the whole recipe, 'VmProvision.provisionedVm', against a container that is
  the VM and a @gcloud@ that is a script on the PATH: "creating" the instance
  makes its host key and starts its sshd, and the guest attributes answer
  with that key (or with another, which is the case of an impostor). The
  answer's shape is written from Google's documentation: __no real gcloud and
  no GCP is involved__.

Needs @podman@, @ssh@ and @rsync@, else skipped loudly.
-}
module Test.SshHostCertificateSpec (tests, sandboxTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, evaluate, onException, try)
import Control.Monad (forM_, unless, void)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.Aeson as Aeson
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Base16 as Base16
import qualified Data.ByteString.Base64 as Base64
import qualified Data.ByteString.Lazy as LByteString
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.IO as Text
import Data.Word (Word64)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (readProcessWithExitCode)
import System.Process.ListLike (CmdSpec (..), cmdspec)
import Test.Tasty (DependencyType (AllFinish), TestTree, sequentialTestGroup, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck

import qualified Salmon.Actions.UpDown as UpDown
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps, ignoreTrack, opAct, realNoop)
import Salmon.Builtin.Nodes.Binary (prepare)
import qualified Salmon.Builtin.Nodes.Gcp.Compute as Compute
import qualified Salmon.Builtin.Nodes.Gcp.Core as Core
import Salmon.Builtin.Nodes.Gcp.SshAccess (GuestHostKey (..), ProbePolicy (..), SshEndpoint (..), interpretGuestHostKeys, probeSsh, sshAccessCommand)
import qualified Salmon.Builtin.Nodes.Gcp.SshAccess as SshAccess
import qualified Salmon.Builtin.Nodes.Keys as Keys
import Salmon.Builtin.Nodes.Keys.Certificate
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Builtin.Nodes.SshHostCertificate
import Salmon.Op.Actions (Act (..), Actions (..))
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (silent)
import qualified SreBox.Gcp.VmProvision as VmProvision

import Test.Harness (capture, freeTcpPort, requireExecutable, runDown, runUp, runUpCapturing, withPrependedPath, withTempDir, writeExecutable)

tests :: TestTree
tests =
    testGroup
        "ssh host certificates"
        [ testGroup
            "commands and options"
            [ testCase "ssh-keygen signs a host key: -h, the names, the validity, the public key" hostArgv
            , testCase "a user's key is signed as it was" userArgv
            , testCase "gcloud is asked for that instance's host keys" guestArgv
            , testCase "the recipe's connections are strict, under the instance's name" strictArgv
            , testCase "the installation: a certificate, then a configuration sshd accepts, then a reload" scriptOrder
            ]
        , testGroup
            "the host key GCP answers with"
            [ testCase "the ed25519 key among several, whatever the order" guestPrefers
            , testCase "the API's own shape is read too" guestApiShape
            , testCase "none yet, another namespace, not JSON, a key that is not one: refused" guestRefusals
            ]
        , testGroup
            "signing (ssh-keygen)"
            [ testCase "signed once; again nothing; another host key, CA, name or a short remainder: again" signLifecycle
            , testCase "what is read of a certificate is what ssh-keygen was told" readBack
            , testCase "a pattern, no name, or a renewal longer than the validity: refused, nothing signed" signRefusals
            , testCase "no report, help, notes or error holds a byte of the CA's private key" nothingSecret
            ]
        , testGroup
            "the files"
            [ testCase "the host key's file follows what is read; a read that fails is not an answer" keyFile
            , testCase "the known-hosts file trusts one CA for one name, and follows the CA" knownHostsFile
            , testCase "down leaves no file, and so no directory, behind" downLeavesNothing
            ]
        , testGroup
            "VmProvision"
            [ testCase "without the option, every node and every ssh option is what it was" defaultUnchanged
            , testCase "with it: the key is read after the instance, signed, installed, and only then the probe" graphOrder
            , testCase "with the host read late, what names no host stays declared" lateShape
            , testCase "the instance is created with guest attributes on, and nothing else changes" guestMetadata
            , testCase "a key from a file asks nothing of the instance's metadata" fileSource
            , testCase "the default name is the instance's own, of a domain-scoped project too" defaultName
            ]
        , testGroup
            "properties"
            [ testProperty "a public key is read back from what is written, comment or not" prop_keyRoundTrip
            , testProperty "a key cut short, or with more behind it, is refused" prop_keyWhole
            , testProperty "a certificate is read back from its bytes" prop_certRoundTrip
            , testProperty "a certificate cut short, or with more behind it, is refused" prop_certWhole
            , testProperty "nothing written makes the parsers fail otherwise than by refusing, without quoting it" prop_parsersTotal
            , testProperty "a certificate is left alone exactly when all of it is wanted" prop_problemExact
            , testProperty "a name that is accepted is one word, no pattern, and starts no option" prop_names
            , testProperty "a known-hosts line is one line, for one name" prop_lines
            , testProperty "whatever the login's options, ssh is told strict first and never accept-new" prop_strictWins
            , testProperty "what GCP answers is one whole key or a refusal" prop_guestTotal
            ]
        ]

-------------------------------------------------------------------------------
-- Fixtures

ca, caOther :: FilePath -> Keys.SSHKeyPair
ca dir = Keys.SSHKeyPair Keys.ED25519 (dir </> "ca") "host-ca"
caOther dir = Keys.SSHKeyPair Keys.ED25519 (dir </> "other") "host-ca"

vmHost :: Text
vmHost = "toy-vm.europe-west1-b.c.toy-project.internal"

certFor :: FilePath -> Keys.HostCertificate
certFor dir =
    Keys.HostCertificate
        { Keys.hostCertCa = Keys.SSHCertificateAuthority (ca dir)
        , Keys.hostCertIdentifier = Keys.KeyIdentifier "host-toy"
        , Keys.hostCertPrincipals = [Keys.Principal vmHost]
        , Keys.hostCertValidity = Keys.defaultHostCertValidity
        , Keys.hostCertPublicKey = dir </> "hosts" </> Text.unpack vmHost <> ".pub"
        }

args :: CmdSpec -> [String]
args (RawCommand _ as) = as
args other = error ("not an argv: " <> show other)

-- | A well-formed ed25519 public key of these bytes (nobody has its private half).
ed25519 :: ByteString -> PublicKey
ed25519 raw = PublicKey "ssh-ed25519" (str "ssh-ed25519" <> str raw)

str :: ByteString -> ByteString
str b = be 4 (fromIntegral (ByteString.length b)) <> b

be :: Int -> Word64 -> ByteString
be n w = ByteString.pack [fromIntegral (w `shiftR` (8 * s)) | s <- [n - 1, n - 2 .. 0]]

sh :: FilePath -> [String] -> IO String
sh exe as = do
    (code, out, err) <- readProcessWithExitCode exe as ""
    unless (code == ExitSuccess) $ ioError (userError (unwords (exe : take 6 as) <> " exited " <> show code <> ": " <> err))
    pure out

keygen :: FilePath -> IO ()
keygen path = void (sh "ssh-keygen" ["-q", "-t", "ed25519", "-N", "", "-C", "test", "-f", path])

verdictOf :: Op -> IO UpDown.CheckResult
verdictOf o = maybe (assertFailure "the op has no node") (\a -> a.extension.check) (opAct o)

isFailure :: UpDown.CheckResult -> Bool
isFailure (UpDown.Failure _) = True
isFailure _ = False

-------------------------------------------------------------------------------
-- Commands and options

hostArgv :: IO ()
hostArgv =
    assertEqual
        "argv"
        ["-s", "/w/ca/host-ca", "-h", "-I", "host-toy", "-n", Text.unpack vmHost, "-V", "-1h:+30d", "/w/hosts/" <> Text.unpack vmHost <> ".pub"]
        (args (cmdspec (prepare Keys.sshsignHost (certFor "/w"))))

userArgv :: IO ()
userArgv =
    assertEqual
        "argv"
        ["-s", "/w/ca/host-ca", "-I", "me", "-n", "root,demo", "/w/id"]
        (args (cmdspec (prepare Keys.sshsign (Keys.SignKey (Keys.SSHCertificateAuthority (ca "/w"), Keys.KeyIdentifier "me", [Keys.Principal "root", Keys.Principal "demo"], "/w/id")))))

guestArgv :: IO ()
guestArgv =
    assertEqual
        "argv"
        ["compute", "instances", "get-guest-attributes", "toy-vm", "--query-path=hostkeys/", "--format=json", "--zone", "z-b", "--project", "p", "--quiet"]
        (args (cmdspec (prepare sshAccessCommand (SshAccess.GetGuestHostKeys (GuestHostKey (Core.Project "p") (Core.Zone "z-b") "toy-vm")))))

strictArgv :: IO ()
strictArgv = do
    let cfg = certified "/w" (vmConfig "/w" "198.51.100.7")
        opts = VmProvision.clientOpts cfg
        values = optionValues (Ssh.clientArgs opts)
    assertEqual "no field that means accept-new" Nothing opts.optKnownHosts
    assertEqual "the client's key" (Just "/w/keys/client") opts.optIdentity
    forM_
        [ ("StrictHostKeyChecking", "yes")
        , ("UserKnownHostsFile", "/w/ca/hosts/" <> Text.unpack vmHost <> ".known_hosts")
        , ("GlobalKnownHostsFile", "/dev/null")
        , ("KnownHostsCommand", "none")
        , ("VerifyHostKeyDNS", "no")
        , ("NoHostAuthenticationForLocalhost", "no")
        , ("ControlPath", "none")
        , ("HostKeyAlias", Text.unpack vmHost)
        ]
        $ \(k, v) -> assertEqual k (Just v) (lookup k values)
    assertEqual "the port only when it is not ssh's" Nothing (lookup "Port" values)
    assertEqual "and then it is said" (Just "2222") (lookup "Port" (optionValues (Ssh.clientArgs (VmProvision.clientOpts cfg{VmProvision.vmp_sshPort = 2222}))))

-- | The @-o@ options in order: ssh keeps the first of a name, as 'lookup' does.
optionValues :: [String] -> [(String, String)]
optionValues ("-o" : kv : rest) = (takeWhile (/= '=') kv, drop 1 (dropWhile (/= '=') kv)) : optionValues rest
optionValues (_ : rest) = optionValues rest
optionValues [] = []

scriptOrder :: IO ()
scriptOrder = do
    let path = remoteCertificatePath (ed25519 "x")
        s = installScript path
        at t = maybe (error ("not in the script: " <> Text.unpack t)) id (offset t s)
        offset t whole = let (before, found) = Text.breakOn t whole in if Text.null found then Nothing else Just (Text.length before)
    assertEqual "where sshd looks" "/etc/ssh/ssh_host_ed25519_key-cert.pub" path
    assertBool "the certificate is read before it is in place" (at "ssh-keygen -L" < at "mv -f \"$t\"")
    assertBool "the configuration is tried before it is in place" (at "sshd -t -f" < at "mv -f \"$c\"")
    assertBool "and the whole before the reload" (at "\nsshd -t\n" < at "systemctl reload")

-------------------------------------------------------------------------------
-- The host key GCP answers with

attribute :: Text -> Text -> Text -> Aeson.Value
attribute ns k v = Aeson.object ["namespace" Aeson..= ns, "key" Aeson..= k, "value" Aeson..= v]

valueOf :: PublicKey -> Text
valueOf = Text.drop 1 . Text.dropWhile (/= ' ') . renderPublicKey

encoded :: (Aeson.ToJSON a) => a -> ByteString
encoded = LByteString.toStrict . Aeson.encode

guestPrefers :: IO ()
guestPrefers = do
    let key = ed25519 (ByteString.replicate 32 7)
        rsa = attribute "hostkeys" "ssh-rsa" "not even looked at"
        ed = attribute "hostkeys" "ssh-ed25519" (valueOf key)
    assertEqual "last" (Right key) (interpretGuestHostKeys (encoded [rsa, ed]))
    assertEqual "first" (Right key) (interpretGuestHostKeys (encoded [ed, rsa]))

guestApiShape :: IO ()
guestApiShape = do
    let key = ed25519 (ByteString.replicate 32 7)
    assertEqual
        ""
        (Right key)
        (interpretGuestHostKeys (encoded (Aeson.object ["queryValue" Aeson..= Aeson.object ["items" Aeson..= [attribute "hostkeys" "ssh-ed25519" (valueOf key)]]])))

guestRefusals :: IO ()
guestRefusals = do
    let key = ed25519 (ByteString.replicate 32 7)
        refused what out = assertBool (what <> ": " <> show (interpretGuestHostKeys out)) (isLeft (interpretGuestHostKeys out))
    refused "none" "[]"
    refused "nothing at all" ""
    refused "an error page" "<html>"
    refused "somebody else's namespace" (encoded [attribute "guest" "ssh-ed25519" (valueOf key)])
    refused "a type that is no host's" (encoded [attribute "hostkeys" "ssh-dss" (valueOf key)])
    refused "the bytes of another type" (encoded [attribute "hostkeys" "ssh-rsa" (valueOf key)])
    refused "a line of known hosts smuggled in" (encoded [attribute "hostkeys" "ssh-ed25519" (valueOf key <> "\n* " <> renderPublicKey key)])
    refused "a broken preferred key is not passed over for the next" $
        encoded [attribute "hostkeys" "ssh-ed25519" "AAAA", attribute "hostkeys" "ecdsa-sha2-nistp256" (valueOf (PublicKey "" (str "ecdsa-sha2-nistp256" <> str "nistp256" <> str "q")))]

-------------------------------------------------------------------------------
-- Signing

withHostKey :: (FilePath -> Keys.HostCertificate -> IO a) -> IO a
withHostKey act = withTempDir $ \dir -> do
    createDirectoryIfMissing True (dir </> "hosts")
    keygen (dir </> "vmkey")
    copyFile (dir </> "vmkey.pub") (certFor dir).hostCertPublicKey
    act dir (certFor dir)

signNode :: Keys.HostCertificate -> Op
signNode = Keys.signHostKey silent ignoreTrack

signLifecycle :: IO ()
signLifecycle = requireExecutable "ssh-keygen" $ withHostKey $ \dir hc -> do
    let read' = Text.readFile (Keys.hostCertificatePath hc)
        again what hc' = do
            before <- read'
            verdict <- verdictOf (signNode hc')
            assertBool (what <> ": noticed, " <> show verdict) (isFailure verdict)
            assertBool (what <> ": signed") =<< runUp (signNode hc')
            after <- read'
            assertBool (what <> ": another certificate") (before /= after)
            assertEqual (what <> ": then in place") UpDown.Success =<< verdictOf (signNode hc')
    assertBool "to begin with, there is none" . isFailure =<< verdictOf (signNode hc)
    assertBool "signed" =<< runUp (signNode hc)
    assertEqual "in place" UpDown.Success =<< verdictOf (signNode hc)
    first <- read'
    assertBool "a second pass" =<< runUp (signNode hc)
    assertEqual "changes nothing" first =<< read'
    -- the machine was made again under its name
    keygen (dir </> "vmkey2")
    copyFile (dir </> "vmkey2.pub") hc.hostCertPublicKey
    again "another host key" hc
    again "another name" hc{Keys.hostCertPrincipals = [Keys.Principal "other.internal"]}
    again "another CA" hc{Keys.hostCertPrincipals = [Keys.Principal "other.internal"], Keys.hostCertCa = Keys.SSHCertificateAuthority (caOther dir)}
    -- signed for 30 days, and now wanted for 40 more
    again "a remainder that is too short" hc{Keys.hostCertValidity = Keys.HostCertValidity 60 40}

readBack :: IO ()
readBack = requireExecutable "ssh-keygen" $ withHostKey $ \_ hc -> do
    assertBool "signed" =<< runUp (signNode hc)
    cert <- either (assertFailure . Text.unpack) pure =<< Keys.readKeyFile parseCertificate (Keys.hostCertificatePath hc)
    host <- either (assertFailure . Text.unpack) pure =<< Keys.readKeyFile parsePublicKey hc.hostCertPublicKey
    signer <- either (assertFailure . Text.unpack) pure =<< Keys.readKeyFile parsePublicKey (Keys.publicKeyPath hc.hostCertCa.sshcaKey)
    assertEqual "the key" host cert.certKey
    assertEqual "the CA" signer.publicKeyBlob cert.certSigner
    assertEqual "a host's" HostCertificateType cert.certType
    assertEqual "its name" [vmHost] cert.certPrincipals
    assertEqual "its identifier" "host-toy" cert.certKeyId
    assertEqual "30 days and the hour before" (30 * 86400 + 3600) (cert.certValidBefore - cert.certValidAfter)
    -- the same key signed for a user is told apart
    void (sh "ssh-keygen" ["-q", "-s", Keys.privateKeyPath hc.hostCertCa.sshcaKey, "-I", "u", "-n", "root", hc.hostCertPublicKey])
    user <- either (assertFailure . Text.unpack) pure =<< Keys.readKeyFile parseCertificate (Keys.hostCertificatePath hc)
    assertEqual "a user's" UserCertificate user.certType
    assertBool "is not left in place of a host's" . isFailure =<< verdictOf (signNode hc)

signRefusals :: IO ()
signRefusals = requireExecutable "ssh-keygen" $ withHostKey $ \_ hc ->
    forM_
        [ ("a pattern", hc{Keys.hostCertPrincipals = [Keys.Principal "*"]})
        , ("two names in one", hc{Keys.hostCertPrincipals = [Keys.Principal "a,*"]})
        , ("no name", hc{Keys.hostCertPrincipals = []})
        , ("a renewal as long as the validity", hc{Keys.hostCertValidity = Keys.HostCertValidity 10 10})
        , ("no validity", hc{Keys.hostCertValidity = Keys.HostCertValidity 0 0})
        ]
        $ \(what, bad) -> do
            ok <- runUp (signNode bad)
            assertBool (what <> " is refused") (not ok)
            assertBool (what <> ": nothing signed") . not =<< doesFileExist (Keys.hostCertificatePath bad)

nothingSecret :: IO ()
nothingSecret = requireExecutable "ssh-keygen" $ withHostKey $ \_ hc -> do
    (r, readReports) <- capture
    trace <- runUpCapturing (Keys.signHostKey r ignoreTrack hc)
    reports <- readReports
    -- and a signing that fails: the public key is no key
    writeFile hc.hostCertPublicKey "not a key\n"
    failing <- runUpCapturing (Keys.signHostKey r ignoreTrack hc)
    private <- readFile (Keys.privateKeyPath hc.hostCertCa.sshcaKey)
    let said = show trace <> show reports <> show failing
        body = concat [l | l <- lines private, not ("-----" `isPrefixOf` l)]
        pieces = [take 24 (drop n body) | n <- [0, 24 .. length body - 24]]
        digest = Text.unpack (Text.decodeUtf8 (Base16.encode (SHA256.hash (Text.encodeUtf8 (Text.pack private)))))
    assertBool "the signing was run" ("Done" `isInfixOf` show trace)
    assertBool "the second one failed" ("Failed" `isInfixOf` show failing)
    assertBool "enough of a key to look for" (length pieces > 8)
    -- the first 8 say the format and the public half
    assertEqual "pieces of the CA's private key said" [] (filter (`isInfixOf` said) (drop 8 pieces))
    assertBool "nor a digest of it" (not (digest `isInfixOf` said))

-------------------------------------------------------------------------------
-- The files

keyFile :: IO ()
keyFile = withTempDir $ \dir -> do
    let key n = ed25519 (ByteString.replicate 32 n)
        node answer =
            hostKeyFile
                HostKeyFile
                    { hkfHost = "toy-vm"
                    , hkfSource = "a test"
                    , hkfRead = pure answer
                    , hkfPolicy = ProbePolicy 2 0
                    , hkfPath = dir </> "k" </> "vm.pub"
                    }
        written = Text.readFile (dir </> "k" </> "vm.pub")
    assertBool "read" =<< runUp (node (Right (key 1)))
    assertEqual "one line" (renderPublicKey (key 1) <> "\n") =<< written
    assertEqual "still that key" UpDown.Success =<< verdictOf (node (Right (key 1)))
    assertBool "a machine made again is noticed" . isFailure =<< verdictOf (node (Right (key 2)))
    assertEqual "no answer is no verdict" UpDown.Unknown =<< verdictOf (node (Left "no route"))
    assertBool "and no success" . not =<< runUp (node (Left "no route"))
    assertEqual "nor a change" (renderPublicKey (key 1) <> "\n") =<< written
    assertBool "read again" =<< runUp (node (Right (key 2)))
    assertEqual "the new key" (renderPublicKey (key 2) <> "\n") =<< written

knownHostsFile :: IO ()
knownHostsFile = withTempDir $ \dir -> do
    let key n = ed25519 (ByteString.replicate 32 n)
        node = caKnownHosts (CaKnownHosts vmHost (dir </> "ca.pub") (dir </> "h" </> "known"))
    assertBool "no CA, no trust" . not =<< runUp node
    Text.writeFile (dir </> "ca.pub") (renderPublicKey (key 1) <> " me@here\n")
    assertBool "written" =<< runUp node
    assertEqual "" ("@cert-authority " <> vmHost <> " " <> renderPublicKey (key 1) <> "\n") =<< Text.readFile (dir </> "h" </> "known")
    assertEqual "in place" UpDown.Success =<< verdictOf node
    Text.writeFile (dir </> "ca.pub") (renderPublicKey (key 2) <> "\n")
    assertBool "another CA is noticed" . isFailure =<< verdictOf node

downLeavesNothing :: IO ()
downLeavesNothing = requireExecutable "ssh-keygen" $ withTempDir $ \dir -> do
    keygen (dir </> "vmkey")
    let hc = certFor dir
        key = hostKeyFile (HostKeyFile "toy-vm" "a file" (Keys.readKeyFile parsePublicKey (dir </> "vmkey.pub")) (ProbePolicy 1 0) hc.hostCertPublicKey)
        signed = signNode hc `inject` key
        known = caKnownHosts (CaKnownHosts vmHost (Keys.publicKeyPath (ca dir)) (dir </> "hosts" </> "known_hosts")) `inject` Keys.sshKey silent ignoreTrack (ca dir)
    assertBool "up" =<< runUp (signed `inject` known)
    assertEqual "three files" 3 . length =<< listDirectory (dir </> "hosts")
    void (runDown (signed `inject` known))
    assertBool "hosts/ is gone" . not =<< doesDirectoryExist (dir </> "hosts")

-------------------------------------------------------------------------------
-- VmProvision

vmConfig :: FilePath -> Text -> VmProvision.VmProvisionConfig ()
vmConfig dir host =
    VmProvision.VmProvisionConfig
        { VmProvision.vmp_name = "toy-vm"
        , VmProvision.vmp_instance = inst
        , VmProvision.vmp_ca = Keys.SSHKeyPair Keys.ED25519 (dir </> "keys") "ca"
        , VmProvision.vmp_clientIdentity = Keys.SSHKeyPair Keys.ED25519 (dir </> "keys") "client"
        , VmProvision.vmp_sshUser = "deployer"
        , VmProvision.vmp_sshHost = host
        , VmProvision.vmp_sshPort = 22
        , VmProvision.vmp_hostTrust = VmProvision.AcceptNewHostKey
        , VmProvision.vmp_prerequisites = []
        , VmProvision.vmp_beforeCall = const []
        , VmProvision.vmp_remoteDir = "tmp"
        , VmProvision.vmp_selfPath = Self.SelfPath (dir </> "self")
        , VmProvision.vmp_directiveTrack = Track (const realNoop)
        , VmProvision.vmp_directive = ()
        }

inst :: Compute.Instance
inst =
    Compute.Instance
        { Compute.instanceName = "toy-vm"
        , Compute.instanceProject = Core.Project "toy-project"
        , Compute.instanceZone = Core.Zone "europe-west1-b"
        , Compute.instanceMachineType = Compute.Custom "e2-micro"
        , Compute.instanceBootDisk = Compute.BootDisk 10 Nothing (Just "ubuntu-2404-lts-amd64") (Just "ubuntu-os-cloud")
        , Compute.instanceNetwork = "default"
        , Compute.instanceSubnet = "default"
        , Compute.instanceServiceAccount = Nothing
        , Compute.instanceMetadata = Map.fromList [("enable-oslogin", "FALSE")]
        , Compute.instanceMetadataFiles = mempty
        , Compute.instanceExternalAddress = Compute.ReservedExternal "toy-ip"
        , Compute.instanceInternalAddress = Compute.EphemeralInternal
        , Compute.instanceTags = []
        , Compute.instancePower = Compute.PoweredOn
        , Compute.instanceScopes = Compute.DefaultScopes
        , Compute.instanceScopeChange = Compute.RefuseScopeChange
        , Compute.instanceMachineTypeChange = Compute.RefuseMachineTypeChange
        , Compute.instanceRunLimit = Compute.NoRunLimit
        , Compute.instanceOwner = Nothing
        , Compute.instanceGpu = Compute.NoGpu
        , Compute.instanceTermination = Compute.defaultTermination
        }

certificates :: FilePath -> VmProvision.HostCertificates
certificates dir = VmProvision.hostCertificates (ca dir) inst

certified :: FilePath -> VmProvision.VmProvisionConfig d -> VmProvision.VmProvisionConfig d
certified dir cfg = cfg{VmProvision.vmp_hostTrust = VmProvision.TrustHostCertificates (certificates dir)}

dagOf :: Op -> Dag.Dag Extension
dagOf = Dag.foldDag Dag.sameRepresentative . evalDeps

provision, provisionLate :: VmProvision.VmProvisionConfig () -> Op
provision = VmProvision.provisionedVm silent ignoreTrack ignoreTrack
provisionLate = VmProvision.provisionedVmReadingHost silent ignoreTrack ignoreTrack (pure Nothing) (const id)

{- | Every node of the declared graph as it shows (shorthand, ref, help,
notes, what it stands on), then the ssh options.
-}
rendering :: VmProvision.VmProvisionConfig () -> Op -> Text
rendering cfg o =
    Text.unlines $
        sort
            [ Text.pack (show (a.shorthand, if tagged a then "keyed" else show rf, untagged a.extension.help, a.extension.notes, sort (map name (foldMap toList (Map.lookup rf deps)))))
            | (rf, a) <- Map.toList nodes
            ]
            <> [Text.pack (show (Ssh.clientArgs (VmProvision.clientOpts cfg)))]
  where
    dag = dagOf o
    deps = Dag.dagDependencies dag
    nodes = Dag.dagNodes dag
    name rf = maybe "" (.shorthand) (Map.lookup rf nodes)
    -- the remote call's directive is tagged under this machine's key, and its
    -- ref with it: not the same on two machines
    tagged :: Act Extension -> Bool
    tagged a = "hmac-sha256" `Text.isInfixOf` a.extension.help
    untagged = fst . Text.breakOn "hmac-sha256"

defaultUnchanged :: IO ()
defaultUnchanged = do
    let cfg = vmConfig "/w" "198.51.100.7"
        digest = Text.decodeUtf8 . Base16.encode . SHA256.hash . Text.encodeUtf8
    assertEqual
        "the ssh options"
        ["-i", "/w/keys/client", "-o", "IdentitiesOnly=yes", "-o", "UserKnownHostsFile=/w/keys/known_hosts", "-o", "StrictHostKeyChecking=accept-new"]
        (Ssh.clientArgs (VmProvision.clientOpts cfg))
    assertEqual "nothing about certificates" [] [a.shorthand | a <- Map.elems (Dag.dagNodes (dagOf (provision cfg))), a.shorthand `elem` identityNodes]
    -- both hashes were taken on master before the option existed
    assertEqual "provisionedVm" "d5c9e503d01e20663bea9f0869adcd72e8077ac64c605d71261fe15f9f2c2f04" (digest (rendering cfg (provision cfg)))
    assertEqual "provisionedVmReadingHost" "b1d5a5602c8db0ba8c2dbe54e0ec6af318f6341f5f42017f6d2b9403754b645f" (digest (rendering cfg (provisionLate cfg)))

identityNodes :: [Text]
identityNodes = ["ssh-host-key-file", "ssh-ca-sign-host", "ssh-ca-known-hosts", "ssh-host-certificate"]

graphOrder :: IO ()
graphOrder = do
    let dag = dagOf (provision (certified "/w" (vmConfig "/w" "198.51.100.7")))
        nodesCalled n = [rf | (rf, a) <- Map.toList (Dag.dagNodes dag), a.shorthand == n]
        reach seen [] = seen
        reach seen (x : xs)
            | x `elem` seen = reach seen xs
            | otherwise = reach (x : seen) (foldr (:) xs (Map.findWithDefault mempty x (Dag.dagDependencies dag)))
        standsOn a b =
            forM_ (nodesCalled a) $ \from ->
                assertBool (Text.unpack (a <> " stands on " <> b)) (any (`elem` reach [] [from]) (nodesCalled b))
    forM_ identityNodes $ \n -> assertEqual (Text.unpack n) 1 (length (nodesCalled n))
    assertEqual "nothing collides" 0 (length (Dag.dagConflicts dag))
    "ssh-host-key-file" `standsOn` "gcp-instance"
    "ssh-ca-sign-host" `standsOn` "ssh-host-key-file"
    "ssh-host-certificate" `standsOn` "ssh-ca-sign-host"
    "ssh-host-certificate" `standsOn` "ssh-ca-known-hosts"
    "ssh-host-certificate" `standsOn` "ssh-ca-sign"
    "gcp-ssh-available" `standsOn` "ssh-host-certificate"
    "rsync:sendfile" `standsOn` "ssh-host-certificate"
    -- every ssh call, the mkdir and the remote call
    assertBool "there are two calls" (length (nodesCalled "ssh:call") == 2)
    "ssh:call" `standsOn` "ssh-host-certificate"

lateShape :: IO ()
lateShape = do
    let names = [a.shorthand | a <- Map.elems (Dag.dagNodes (dagOf (provisionLate (certified "/w" (vmConfig "/w" "")))))]
    forM_ ["ssh-host-key-file", "ssh-ca-sign-host", "ssh-ca-known-hosts"] $ \n -> assertBool (Text.unpack n) (n `elem` names)
    assertBool "the installation names the host: inside the deferred node" ("ssh-host-certificate" `notElem` names)

guestMetadata :: IO ()
guestMetadata = do
    let create i = args (cmdspec (prepare Compute.computeCommand (Compute.InstancesCreate i)))
        plain = create inst
        with = create (VmProvision.withGuestAttributes inst)
    assertBool "asked for" ("enable-guest-attributes=TRUE" `elem` with)
    assertBool "not without the option" (not (any ("guest-attributes" `isInfixOf`) plain))
    assertEqual "the rest is what it was" plain (without with)
    assertEqual "once is enough" with (create (VmProvision.withGuestAttributes (VmProvision.withGuestAttributes inst)))
  where
    without ("--metadata" : "enable-guest-attributes=TRUE" : rest) = rest
    without (x : rest) = x : without rest
    without [] = []

fileSource :: IO ()
fileSource = do
    let hc = (certificates "/w"){VmProvision.hc_hostKey = VmProvision.HostPublicKeyFile "/k/vm.pub"}
        dag = dagOf (provision (vmConfig "/w" "h"){VmProvision.vmp_hostTrust = VmProvision.TrustHostCertificates hc})
    assertEqual "where it is read" [["from: /k/vm.pub"]] [a.extension.notes | a <- Map.elems (Dag.dagNodes dag), a.shorthand == "ssh-host-key-file"]

defaultName :: IO ()
defaultName = do
    assertEqual "" vmHost (certificates "/w").hc_name
    let scoped = VmProvision.hostCertificates (ca "/w") inst{Compute.instanceProject = Core.Project "example.com:toy"}
    assertEqual "" "toy-vm.europe-west1-b.c.example.com.toy.internal" scoped.hc_name
    assertBool "a name a certificate may be for" (validHostName scoped.hc_name)

-------------------------------------------------------------------------------
-- Properties

genBytes :: Gen ByteString
genBytes = ByteString.pack <$> (choose (0, 80) >>= vector)

genKey :: Gen PublicKey
genKey = do
    ty <- elements hostKeyTypes
    let name = Text.encodeUtf8 ty
    fields <- if ty == "ssh-ed25519" then (: []) <$> genBytes else (\a b -> [a, b]) <$> genBytes <*> genBytes
    pure (PublicKey ty (str name <> foldMap str fields))

genName :: Gen Text
genName = do
    c <- elements plain
    cs <- resize 40 (listOf (elements (plain <> ".-_")))
    pure (Text.pack (c : cs))
  where
    plain = ['a' .. 'z'] <> ['0' .. '9']

genWord :: Gen Word64
genWord = oneof [choose (0, 4102444800), arbitrary]

genCert :: Gen Certificate
genCert = do
    key <- genKey
    kind <- elements [UserCertificate, HostCertificateType]
    keyId <- genName
    names <- resize 4 (listOf genName)
    Certificate key kind keyId names <$> genWord <*> genWord <*> genBytes

-- | The bytes of a certificate file saying this (its signature is nonsense).
encodeCert :: ByteString -> Certificate -> ByteString
encodeCert nonce c =
    mconcat
        [ str (Text.encodeUtf8 (certName c))
        , str nonce
        , ByteString.drop (4 + Text.length c.certKey.publicKeyType) c.certKey.publicKeyBlob
        , be 8 0
        , be 4 (case c.certType of UserCertificate -> 1; HostCertificateType -> 2)
        , str (Text.encodeUtf8 c.certKeyId)
        , str (foldMap (str . Text.encodeUtf8) c.certPrincipals)
        , be 8 c.certValidAfter
        , be 8 c.certValidBefore
        , str ""
        , str ""
        , str ""
        , str c.certSigner
        , str "signature"
        ]

certName :: Certificate -> Text
certName c = c.certKey.publicKeyType <> "-cert-v01@openssh.com"

certFile :: Certificate -> ByteString -> Text
certFile c bytes = certName c <> " " <> Text.decodeUtf8 (Base64.encode bytes) <> " comment\n"

prop_keyRoundTrip :: Property
prop_keyRoundTrip = forAll genKey $ \k -> forAll (elements ["", " ", " me@here", " two words", "\n", "\r\n"]) $ \end ->
    parsePublicKey (renderPublicKey k <> end) === Right k

prop_keyWhole :: Property
prop_keyWhole = forAll genKey $ \k ->
    let b = k.publicKeyBlob
     in forAll (choose (0, ByteString.length b - 1)) $ \n ->
            forAll (genBytes `suchThat` (not . ByteString.null)) $ \more ->
                conjoin
                    [ counterexample "cut" (isLeft (parsePublicKey (renderPublicKey k{publicKeyBlob = ByteString.take n b})))
                    , counterexample "longer" (isLeft (parsePublicKey (renderPublicKey k{publicKeyBlob = b <> more})))
                    ]

prop_certRoundTrip :: Property
prop_certRoundTrip = forAll genCert $ \c -> forAll genBytes $ \nonce ->
    parseCertificate (certFile c (encodeCert nonce c)) === Right c

prop_certWhole :: Property
prop_certWhole = forAll genCert $ \c -> forAll genBytes $ \nonce ->
    let b = encodeCert nonce c
     in forAll (choose (0, ByteString.length b - 1)) $ \n ->
            forAll (genBytes `suchThat` (not . ByteString.null)) $ \more ->
                conjoin
                    [ counterexample "cut" (isLeft (parseCertificate (certFile c (ByteString.take n b))))
                    , counterexample "longer" (isLeft (parseCertificate (certFile c (b <> more))))
                    ]

prop_parsersTotal :: Property
prop_parsersTotal = forAll (Text.pack <$> oneof [arbitrary, prefixed]) $ \t ->
    let refused what r = counterexample (what <> " quotes it") (either (\why -> Text.length t < 12 || not (Text.strip t `Text.isInfixOf` why)) (const True) r)
     in conjoin [refused "key" (void (parsePublicKey t)), refused "certificate" (void (parseCertificate t))]
  where
    prefixed = (\ty s -> Text.unpack ty <> " " <> s) <$> elements (hostKeyTypes <> map (<> "-cert-v01@openssh.com") hostKeyTypes) <*> arbitrary

{- | Start from a certificate that is wanted and change what the generator
says: only the untouched one is left alone.
-}
prop_problemExact :: Property
prop_problemExact =
    forAll genCert $ \c0 -> forAll genKey $ \signer -> forAll (choose (0, 2000000000)) $ \now -> forAll (choose (0, 10000000)) $ \remaining ->
        forAll (elements [0 .. 7 :: Int]) $ \change ->
            let good = c0{certType = HostCertificateType, certSigner = signer.publicKeyBlob, certValidAfter = now, certValidBefore = now + remaining + 1}
                wanted = Wanted good.certKey signer good.certPrincipals remaining
                changed = case change of
                    1 -> good{certType = UserCertificate}
                    2 -> good{certSigner = good.certSigner <> "x"}
                    3 -> good{certPrincipals = "elsewhere" : good.certPrincipals}
                    4 -> good{certValidAfter = now + 1}
                    5 -> good{certValidBefore = now}
                    6 -> good{certValidBefore = now + remaining - min 1 remaining}
                    7 -> good{certKey = good.certKey{publicKeyBlob = good.certKey.publicKeyBlob <> "x"}}
                    _ -> good
                verdict = certificateProblem now wanted changed
             in counterexample (show verdict) (isNothing verdict === (change == 0))

prop_names :: Property
prop_names = forAll (oneof [genName, Text.pack <$> arbitrary, spiked]) $ \t ->
    classify (validHostName t) "accepted" $
        validHostName t ==>
            conjoin
                [ counterexample "one word" (Text.words t === [t])
                , counterexample "a pattern or a list" (not (Text.any (`elem` ("*?!,|@#%$/\\" :: String)) t))
                , counterexample "an option" (Text.take 1 t =/= "-")
                , counterexample "lowercase" (Text.toLower t === t)
                ]
  where
    spiked = (\a b c -> a <> c <> b) <$> genName <*> genName <*> elements ["*", "?", "!", ",", " ", "\n", "/", "A", ""]

prop_lines :: Property
prop_lines = forAll genName $ \name -> forAll genKey $ \k ->
    conjoin
        [ Text.words (caLine name k) === ("@cert-authority" : name : Text.words (renderPublicKey k))
        , Text.words (pinnedLine name k) === (name : Text.words (renderPublicKey k))
        , length (Text.lines (caLine name k)) === 1
        , length (Text.lines (pinnedLine name k)) === 1
        ]

prop_strictWins :: Property
prop_strictWins = forAll genOpts $ \opts -> forAll genName $ \name ->
    forAll (elements [False, True]) $ \pinned ->
        let strict = if pinned then pinnedClientOpts else caClientOpts
            values = optionValues (Ssh.clientArgs (strict "/w/known" name opts))
         in conjoin
                [ lookup "StrictHostKeyChecking" values === Just "yes"
                , lookup "UserKnownHostsFile" values === Just "/w/known"
                , lookup "GlobalKnownHostsFile" values === Just "/dev/null"
                , lookup "HostKeyAlias" values === Just (Text.unpack name)
                , -- and what the login said that is not about hosts is kept
                  (strict "/w/known" name opts).optIdentity === opts.optIdentity
                , counterexample "the login's own options" (all (`elem` values) opts.optExtra)
                ]
  where
    genOpts =
        Ssh.ClientOpts
            <$> elements [Nothing, Just "/k/id"]
            <*> elements [Nothing, Just "/home/me/.ssh/known_hosts"]
            <*> listOf (elements [("StrictHostKeyChecking", "no"), ("StrictHostKeyChecking", "accept-new"), ("UserKnownHostsFile", "/dev/null"), ("HostKeyAlias", "elsewhere"), ("Compression", "yes")])

prop_guestTotal :: Property
prop_guestTotal = forAll (listOf genAttribute) $ \items ->
    let out = encoded [attribute ns k v | (ns, k, v) <- items]
     in case interpretGuestHostKeys out of
            Left _ -> property True
            Right key ->
                conjoin
                    [ counterexample "a type a host may have" (key.publicKeyType `elem` hostKeyTypes)
                    , parsePublicKey (renderPublicKey key) === Right key
                    , counterexample "one that was there" (any (\(ns, k, v) -> ns == "hostkeys" && k == key.publicKeyType && take 1 (Text.words v) == [valueOf key]) items)
                    ]
  where
    genAttribute = do
        ns <- elements ["hostkeys", "hostkeys", "guest"]
        key <- genKey
        k <- elements (key.publicKeyType : key.publicKeyType : "other" : hostKeyTypes)
        v <- oneof [pure (valueOf key), pure (valueOf key <> " x"), Text.pack <$> arbitrary]
        pure (ns, k, v)

-------------------------------------------------------------------------------
-- Layer 2: a real sshd

data Env = Env
    { envContainer :: String
    , envPorts :: Map.Map Int Int
    -- ^ in the container, on 127.0.0.1
    , envDir :: FilePath
    }

sandboxTests :: TestTree
sandboxTests =
    withResource acquire release $ \getEnv ->
        let on name act =
                testCase name $
                    getEnv >>= \e -> case e of
                        Left why -> hPutStrLn stderr ("SKIPPED: " <> why <> "; this Layer 2 test needs it to run for real")
                        Right env -> act env
         in sequentialTestGroup
                "ssh host certificates (Layer 2, a real sshd in podman)"
                AllFinish
                [ on "a host with its certificate is let in at the first connection, and nothing is learnt" rightHost
                , on "an impostor with another key and no certificate is refused" impostorKey
                , on "a certificate of another CA is refused" impostorCa
                , on "a certificate for another name is refused, at the same address" impostorName
                , on "a certificate that ran out is refused" impostorExpired
                , on "a copied certificate without the host's private key is refused" impostorCopy
                , on "VmProvision: a new VM is provisioned without one unverified connection; a second pass changes nothing" provisioned
                , on "VmProvision: what answers is not the VM GCP describes: nothing is sent to it" provisionedImpostor
                , on "without the option, that impostor is believed (why there is one)" acceptNewImpostor
                , on "VmProvision: a VM made again under its name is known by its new key" recreated
                , on "a renewed certificate replaces the one installed" renewed
                , on "a certificate lost on the host is noticed and put back" lost
                , on "an sshd configuration that is refused is left as it was" badConfiguration
                ]

acquire :: IO (Either String Env)
acquire = do
    missing <- filterMissing ["podman", "ssh", "ssh-keygen", "rsync"]
    case missing of
        (tool : _) -> pure (Left ("`" <> tool <> "` not found on PATH"))
        [] -> do
            ports <- mapM (\guest -> (\p -> (guest, read (Text.unpack p))) <$> freeTcpPort) (22 : [2201 .. 2206])
            port <- freeTcpPort
            tmp <- getCanonicalTemporaryDirectory
            dir <- createTempDirectory tmp "salmon-host-cert"
            let name = "salmon-ops-recipes-test-hostcert-" <> Text.unpack port
                env = Env name (Map.fromList ports) dir
            ( do
                    void . sh "podman" $
                        ["run", "-d", "--name", name]
                            <> concat [["-p", "127.0.0.1:" <> show host <> ":" <> show guest] | (guest, host) <- ports]
                            <> ["docker.io/library/debian:trixie", "sleep", "infinity"]
                    inside env "apt-get update -qq && DEBIAN_FRONTEND=noninteractive apt-get install -y -qq --no-install-recommends openssh-server sudo rsync > /dev/null"
                    inside env $
                        "useradd -m -s /bin/bash deployer && echo 'deployer ALL=(ALL) NOPASSWD: ALL' > /etc/sudoers.d/deployer"
                            <> " && mkdir -p /run/sshd && echo 'TrustedUserCAKeys /etc/ssh/salmon_ca.pub' >> /etc/ssh/sshd_config"
                            <> " && cp /etc/ssh/sshd_config /root/sshd_config.stock"
                    -- one login for the daemons of the first group
                    keygen (dir </> "client")
                    send env (dir </> "client.pub") "/etc/ssh/clients"
                )
                `onException` release (Right env)
            pure (Right env)
  where
    filterMissing tools = map fst . filter (isNothing . snd) . zip tools <$> mapM findExecutable tools

release :: Either String Env -> IO ()
release (Left _) = pure ()
release (Right env) = do
    void (readProcessWithExitCode "podman" ["rm", "-f", "-t", "0", env.envContainer] "")
    void (readProcessWithExitCode "rm" ["-rf", env.envDir] "")

inside :: Env -> String -> IO ()
inside env script = void (insideOut env script)

insideOut :: Env -> String -> IO String
insideOut env script = sh "podman" ["exec", env.envContainer, "sh", "-c", "set -e; " <> script]

-- | A file of this machine at a path in the container, root's, mode 0600.
send :: Env -> FilePath -> FilePath -> IO ()
send env from to = do
    contents <- readFile from
    (code, _, err) <- readProcessWithExitCode "podman" ["exec", "-i", env.envContainer, "sh", "-c", "umask 077; cat > " <> to] contents
    unless (code == ExitSuccess) (ioError (userError ("sending " <> to <> ": " <> err)))

hostPort :: Env -> Int -> Int
hostPort env guest = Map.findWithDefault (error "a port that is not published") guest env.envPorts

-- the first group: daemons with chosen identities

{- | An sshd on this port of the container with a host key made here and the
certificate the callback leaves next to it, if any.
-}
daemon :: Env -> FilePath -> Int -> (FilePath -> IO ()) -> IO ()
daemon env dir port certify = do
    let key = dir </> "host-" <> show port
        at = "/srv/" <> show port
    keygen key
    certify key
    inside env ("mkdir -p " <> at)
    send env key (at <> "/key")
    send env (key <> ".pub") (at <> "/key.pub")
    hasCert <- doesFileExist (key <> "-cert.pub")
    if hasCert then send env (key <> "-cert.pub") (at <> "/key-cert.pub") else pure ()
    writeFile (dir </> "conf") . unlines $
        ["Port " <> show port, "HostKey " <> at <> "/key", "PidFile " <> at <> "/pid", "AuthorizedKeysFile /etc/ssh/clients", "StrictModes no", "UsePAM yes"]
            <> ["HostCertificate " <> at <> "/key-cert.pub" | hasCert]
    send env (dir </> "conf") (at <> "/conf")
    inside env ("chmod 644 /etc/ssh/clients; [ ! -e " <> at <> "/pid ] || kill $(cat " <> at <> "/pid); /usr/sbin/sshd -f " <> at <> "/conf")

certifyWith :: Keys.SSHKeyPair -> Text -> String -> FilePath -> IO ()
certifyWith by name validity key =
    void (sh "ssh-keygen" ["-q", "-s", Keys.privateKeyPath by, "-h", "-I", "x", "-n", Text.unpack name, "-V", validity, key <> ".pub"])

{- | The recipe's own options, with this environment's login: what every
connection of 'VmProvision.provisionedVm' uses once the option is on.
-}
recipeOpts :: Env -> FilePath -> Ssh.ClientOpts
recipeOpts env dir = (VmProvision.clientOpts (certified dir (vmConfig dir "127.0.0.1"))){Ssh.optIdentity = Just (env.envDir </> "client")}

ask :: Env -> Int -> Ssh.ClientOpts -> IO (Either Text ())
ask env port opts = probeSsh (SshEndpoint (Just "deployer") "127.0.0.1" (hostPort env port) opts)

-- | The same daemon with the checking off: it answers, and lets the login in.
answers :: Env -> Int -> IO ()
answers env port = go (20 :: Int)
  where
    go n = do
        r <- ask env port Ssh.noClientOpts{Ssh.optIdentity = Just (env.envDir </> "client"), Ssh.optExtra = [("StrictHostKeyChecking", "no"), ("UserKnownHostsFile", "/dev/null")]}
        case r of
            Right () -> pure ()
            Left why
                | n <= 1 -> assertFailure ("the daemon does not answer at all: " <> Text.unpack why)
                | otherwise -> threadDelay 250000 >> go (n - 1)

withAuthority :: (FilePath -> IO a) -> IO a
withAuthority act = withTempDir $ \dir -> do
    forM_ [ca dir, caOther dir] $ \k -> do
        ok <- runUp (Keys.sshKey silent ignoreTrack k)
        assertBool "a CA" ok
    ok <- runUp (caKnownHosts (CaKnownHosts vmHost (Keys.publicKeyPath (ca dir)) (dir </> "ca" </> "hosts" </> Text.unpack vmHost <> ".known_hosts")))
    assertBool "its known-hosts line" ok
    act dir

refusedDaemon :: Int -> (FilePath -> FilePath -> IO ()) -> Env -> IO ()
refusedDaemon port certify env = withAuthority $ \dir -> do
    daemon env dir port (certify dir)
    answers env port
    r <- ask env port (recipeOpts env dir)
    case r of
        Right () -> assertFailure "it was let in"
        Left why -> assertBool ("refused for its identity: " <> Text.unpack why) (Ssh.isHostKeyMismatch why)

rightHost :: Env -> IO ()
rightHost env = withAuthority $ \dir -> do
    daemon env dir 2201 (certifyWith (ca dir) vmHost "-1h:+1d")
    let known = dir </> "ca" </> "hosts" </> Text.unpack vmHost <> ".known_hosts"
    before <- Text.readFile known
    -- not one connection before this one
    r <- retrying (ask env 2201 (recipeOpts env dir))
    assertEqual "let in" (Right ()) r
    assertEqual "nothing learnt" before =<< Text.readFile known
    assertEqual "no other file either" 1 . length =<< listDirectory (dir </> "ca" </> "hosts")
  where
    retrying a = a >>= \r -> case r of
        Left why | "refused" `Text.isInfixOf` Text.toLower why -> threadDelay 500000 >> a
        _ -> pure r

impostorKey, impostorCa, impostorName, impostorExpired, impostorCopy :: Env -> IO ()
impostorKey = refusedDaemon 2202 (\_ _ -> pure ())
impostorCa = refusedDaemon 2203 (\dir -> certifyWith (caOther dir) vmHost "-1h:+1d")
impostorName = refusedDaemon 2204 (\dir -> certifyWith (ca dir) "other-vm.europe-west1-b.c.toy-project.internal" "-1h:+1d")
impostorExpired = refusedDaemon 2205 (\dir -> certifyWith (ca dir) vmHost "-3d:-1d")
impostorCopy = refusedDaemon 2206 $ \dir key -> do
    -- the real host's certificate is public: anybody has it
    keygen (dir </> "real")
    certifyWith (ca dir) vmHost "-1h:+1d" (dir </> "real")
    copyFile (dir </> "real-cert.pub") (key <> "-cert.pub")

-- the second group: the recipe

{- | The container as a VM that does not exist yet, and a @gcloud@ that makes
it. @claimed@ is a shell command printing the key the guest attributes hold.
-}
withCloud :: Env -> String -> (FilePath -> VmProvision.VmProvisionConfig () -> IO a) -> IO a
withCloud env claimed act = withTempDir $ \dir -> do
    destroy env
    forM_ ["bin", "keys", "ca"] (createDirectoryIfMissing True . (dir </>))
    -- "the binary": says it ran, and keeps the directive it was given
    writeExecutable (dir </> "self") "#!/bin/sh\ncat > /srv/directive\n"
    writeExecutable (dir </> "bin" </> "gcloud") . unlines $
        [ "#!/bin/bash"
        , "echo \"$*\" >> " <> dir </> "gcloud.log"
        , "case \"$*\" in"
        , "*'project-info add-metadata'*) podman exec -i " <> c <> " sh -c 'cat > /etc/ssh/salmon_ca.pub' < " <> dir </> "keys/ca.pub" <> " ;;"
        , "*'instances describe'*)"
        , "  if ! podman exec " <> c <> " test -e /srv/created; then echo \"ERROR: (gcloud.compute.instances.describe) Could not fetch resource: - The resource 'toy-vm' was not found\" >&2; exit 1; fi"
        , "  case \"$*\" in *machineType*) echo e2-micro ;; *) echo RUNNING ;; esac ;;"
        , "*'instances create'*) podman exec " <> c <> " sh -c '" <> boot <> "' ;;"
        , "*get-guest-attributes*) printf '[{\"key\": \"ssh-ed25519\", \"namespace\": \"hostkeys\", \"value\": \"%s\"}]' \"$(" <> claimed <> ")\" ;;"
        , "*) echo \"not expected: $*\" >&2; exit 2 ;;"
        , "esac"
        ]
    let cfg0 = (vmConfig dir "127.0.0.1"){VmProvision.vmp_sshPort = hostPort env 22}
        hc = (certificates dir){VmProvision.hc_policy = ProbePolicy 3 500000}
    withPrependedPath (dir </> "bin") (act dir cfg0{VmProvision.vmp_hostTrust = VmProvision.TrustHostCertificates hc})
  where
    c = env.envContainer
    boot = "ssh-keygen -A > /dev/null && /usr/sbin/sshd && touch /srv/created"

-- | No instance: no host key, no sshd, the stock configuration.
destroy :: Env -> IO ()
destroy env =
    inside env "if [ -e /run/sshd.pid ]; then kill $(cat /run/sshd.pid) || true; fi; rm -rf /run/sshd.pid /etc/ssh/ssh_host_* /etc/ssh/salmon_ca.pub /srv/created /srv/directive /home/deployer/tmp; cp /root/sshd_config.stock /etc/ssh/sshd_config"

-- | The key the VM really has.
itsOwnKey :: Env -> String
itsOwnKey env = "podman exec " <> env.envContainer <> " cut -d\" \" -f2 /etc/ssh/ssh_host_ed25519_key.pub"

{- | The recipe as a walk can run it here: this machine's packages are not the
test's to install.
-}
recipe :: VmProvision.VmProvisionConfig () -> Op
recipe = fmap hostPackagesGiven . VmProvision.provisionedVm silent ignoreTrack ignoreTrack
  where
    hostPackagesGiven actions = case actions of
        Actions a | a.shorthand `elem` ["deb", "debs", "apt-index"] -> Actions a{extension = a.extension{up = pure (), check = pure UpDown.Success}}
        other -> other

handedOver :: Env -> IO Bool
handedOver env = do
    (code, _, _) <- readProcessWithExitCode "podman" ["exec", env.envContainer, "test", "-e", "/srv/directive"] ""
    pure (code == ExitSuccess)

-- | Which nodes of these names were skipped, applied, failed.
outcomes :: [UpDown.Report Extension] -> [(Text, Text)]
outcomes rs = concatMap one rs
  where
    one r = case r of
        UpDown.Skip a -> [(a.shorthand, "skip")]
        UpDown.Done a -> [(a.shorthand, "done")]
        UpDown.Failed a e -> [(a.shorthand, "failed: " <> Text.pack (show e))]
        UpDown.Blocked a -> [(a.shorthand, "blocked")]
        _ -> []

outcomeOf :: Text -> [UpDown.Report Extension] -> [Text]
outcomeOf n rs = [o | (s, o) <- outcomes rs, s == n]

failures :: [UpDown.Report Extension] -> [(Text, Text)]
failures rs = [x | x@(_, o) <- outcomes rs, "failed" `Text.isPrefixOf` o]

provisioned :: Env -> IO ()
provisioned env = withCloud env (itsOwnKey env) $ \dir cfg -> do
    first <- runUpCapturing (recipe cfg)
    assertEqual "nothing failed" [] (failures first)
    assertBool "the binary ran there with its directive" =<< handedOver env
    log' <- lines <$> readFile (dir </> "gcloud.log")
    _ <- evaluate (length log')
    assertBool "created with guest attributes on" (any (\l -> "instances create" `isInfixOf` l && "enable-guest-attributes=TRUE" `isInfixOf` l) log')
    line <- insideOut env "head -n 1 /etc/ssh/sshd_config"
    assertEqual "in sshd's configuration" "HostCertificate /etc/ssh/ssh_host_ed25519_key-cert.pub\n" line
    -- what accept-new would have written
    assertBool "no key was learnt" . not =<< doesFileExist (dir </> "keys" </> "known_hosts")
    -- the CA's and the host's private keys are where they were made, and only there
    caPrivate <- readFile (dir </> "ca" </> "host-ca")
    let piece = lines caPrivate !! 4 -- the line with the secret half
    assertEqual "a whole line of the key" 70 (length piece)
    found <- insideOut env ("grep -rlF '" <> piece <> "' /etc/ssh /srv /home /tmp /root || true")
    assertEqual "the CA's private key on the host" "" found
    second <- runUpCapturing (recipe cfg)
    assertEqual "again: nothing failed" [] (failures second)
    forM_ identityNodes $ \n -> assertEqual ("again: " <> Text.unpack n) ["skip"] (outcomeOf n second)
    count <- insideOut env "grep -c '^HostCertificate' /etc/ssh/sshd_config"
    assertEqual "one line" "1\n" count

{- | GCP says the instance has one key; what answers at its address has
another.
-}
provisionedImpostor :: Env -> IO ()
provisionedImpostor env = withCloud env ("echo " <> Text.unpack (valueOf (ed25519 (ByteString.replicate 32 9)))) $ \_ cfg -> do
    trace <- runUpCapturing (recipe cfg)
    case outcomeOf "ssh-host-certificate" trace of
        [why] -> do
            assertBool (Text.unpack why) ("failed" `Text.isPrefixOf` why)
            assertBool ("it says which: " <> Text.unpack why) ("does not have the host key" `Text.isInfixOf` why)
        other -> assertFailure (show other)
    assertEqual "the probe never ran" ["blocked"] (outcomeOf "gcp-ssh-available" trace)
    assertBool "nothing was handed over" . not =<< handedOver env
    assertEqual "no file was left there" "" =<< insideOut env "ls /home/deployer; ls /etc/ssh | grep cert || true"

-- | What the option is for: the same impostor, met with the option off.
acceptNewImpostor :: Env -> IO ()
acceptNewImpostor env = withCloud env ("echo " <> Text.unpack (valueOf (ed25519 (ByteString.replicate 32 9)))) $ \dir cfg -> do
    _ <- runUpCapturing (recipe cfg)
    let old = cfg{VmProvision.vmp_hostTrust = VmProvision.AcceptNewHostKey}
        probe = ask env 22 . VmProvision.clientOpts
    assertBool "strict: refused" . isLeft =<< probe cfg
    assertEqual "accept-new: let in" (Right ()) =<< probe old
    assertBool "and remembered" =<< doesFileExist (dir </> "keys" </> "known_hosts")

recreated :: Env -> IO ()
recreated env = withCloud env (itsOwnKey env) $ \_ cfg -> do
    first <- runUpCapturing (recipe cfg)
    assertEqual "nothing failed" [] (failures first)
    was <- insideOut env "cat /etc/ssh/ssh_host_ed25519_key.pub"
    destroy env
    again <- runUpCapturing (recipe cfg)
    assertEqual "nothing failed the second time" [] (failures again)
    is <- insideOut env "cat /etc/ssh/ssh_host_ed25519_key.pub"
    assertBool "another host key" (was /= is)
    forM_ ["ssh-host-key-file", "ssh-ca-sign-host", "ssh-host-certificate"] $ \n ->
        assertEqual (Text.unpack n) ["done"] (outcomeOf n again)
    assertBool "handed over again" =<< handedOver env

renewed :: Env -> IO ()
renewed env = withCloud env (itsOwnKey env) $ \_ cfg -> do
    first <- runUpCapturing (recipe cfg)
    assertEqual "nothing failed" [] (failures first)
    was <- insideOut env "cat /etc/ssh/ssh_host_ed25519_key-cert.pub"
    let longer = case cfg.vmp_hostTrust of
            VmProvision.TrustHostCertificates hc -> cfg{VmProvision.vmp_hostTrust = VmProvision.TrustHostCertificates hc{VmProvision.hc_validity = Keys.HostCertValidity 60 40}}
            _ -> cfg
    again <- runUpCapturing (recipe longer)
    assertEqual "renewed" [] (failures again)
    assertEqual "the host key is the same" ["skip"] (outcomeOf "ssh-host-key-file" again)
    assertEqual "signed again" ["done"] (outcomeOf "ssh-ca-sign-host" again)
    assertEqual "and installed" ["done"] (outcomeOf "ssh-host-certificate" again)
    is <- insideOut env "cat /etc/ssh/ssh_host_ed25519_key-cert.pub"
    assertBool "another certificate" (was /= is)

lost :: Env -> IO ()
lost env = withCloud env (itsOwnKey env) $ \_ cfg -> do
    first <- runUpCapturing (recipe cfg)
    assertEqual "nothing failed" [] (failures first)
    inside env "rm /etc/ssh/ssh_host_ed25519_key-cert.pub; kill -HUP $(cat /run/sshd.pid)"
    threadDelay 1000000
    again <- runUpCapturing (recipe cfg)
    assertEqual "nothing failed the second time" [] (failures again)
    assertEqual "not signed again" ["skip"] (outcomeOf "ssh-ca-sign-host" again)
    assertEqual "put back" ["done"] (outcomeOf "ssh-host-certificate" again)

badConfiguration :: Env -> IO ()
badConfiguration env = withCloud env (itsOwnKey env) $ \_ cfg -> do
    -- sshd runs with the stock file; the one on disk is then broken by hand
    r <- try (void (sh "gcloud" ["compute", "instances", "create", "toy-vm"])) :: IO (Either SomeException ())
    assertBool ("the machine is there: " <> show r) (either (const False) (const True) r)
    inside env "echo 'NoSuchOption yes' >> /etc/ssh/sshd_config"
    before <- insideOut env "cat /etc/ssh/sshd_config"
    trace <- runUpCapturing (recipe cfg)
    case outcomeOf "ssh-host-certificate" trace of
        [why] -> assertBool (Text.unpack why) ("failed" `Text.isPrefixOf` why && "NoSuchOption" `Text.isInfixOf` why)
        other -> assertFailure (show other)
    assertEqual "the file is what it was" before =<< insideOut env "cat /etc/ssh/sshd_config"
    assertEqual "and nothing is left beside it" "" =<< insideOut env "ls /etc/ssh | grep 'config[.]......$' || true"
    inside env "kill -0 $(cat /run/sshd.pid)" -- sshd still runs
