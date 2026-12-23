{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Putting a salmon binary that /can run there/ onto a machine over ssh,
then running it: "Salmon.Builtin.Nodes.Self"'s upload-and-call for targets
that may not have this machine's architecture.

'Self.uploadSelf' copies this very binary whatever the target is, and
nothing looks at what arrived. The node here ('deliverBinary'):

1. asks the target what it is (@uname -s -m@), unless the declaration says
   ('bootPlatform');
2. picks the binary for that 'Platform' ('Binaries': a manifest file, or
   this binary for a target like this machine), and __refuses__ a platform
   it has none for before a byte is sent;
3. sends it over the ssh connection to a temporary file, whose SHA-256 the
   target computes and compares before the file gets its name,
   @NAME-PLATFORM-SHA12@ ('storedName');
4. points the link @NAME@ at it, by a rename.

So what @NAME@ names is always a whole, verified binary of the target's
architecture: every refusal and every failed copy leaves the link where it
was. The link is also what lets 'Self.callSelfOpts' run the result: the call's
command line is rendered with the graph, when nobody has asked the target
anything yet, so it cannot hold a name that depends on the answer.

All of the asking happens in @up@ and @check@, never at graph build. The
@check@ reads the target's copy in full, so a satisfied node sends nothing.

The target needs @sh@, @sha256sum@, @mktemp@ and the usual file tools (busybox
has them all), and no rsync. The binaries should be static: the libc of the
target is not looked at.
-}
module Salmon.Builtin.Nodes.Bootstrap (
    -- * What to put where
    Bootstrap (..),
    Binaries (..),
    Platform (..),
    platformName,

    -- * The nodes
    deliverBinary,
    bootstrapAndCallSelfOpts,
    removeOldBinaries,
    Report (..),
    BootstrapError (..),

    -- * The manifest
    Manifest (..),
    ManifestEntry (..),
    readManifest,

    -- * Running a script there
    onTarget,

    -- * Pieces, for tests
    Chosen (..),
    localPlatform,
    parseUname,
    choose,
    chooseFromManifest,
    storedName,
    checkScript,
    placeScript,
    pruneScript,
    interpretCheck,
) where

import Control.Exception (Exception, IOException, throwIO, try)
import Control.Monad (unless)
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import GHC.Generics (Generic)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import qualified System.Info
import System.Process (CreateProcess, proc)

import Salmon.Actions.UpDown (CheckResult (..))
import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension
import qualified Salmon.Builtin.Nodes.Binary as Binary
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import Salmon.Builtin.Nodes.RemoteFile (contentDigest)
import Salmon.Builtin.Nodes.SecretDelivery (Elevation (..), remoteCommand, shellQuote)
import qualified Salmon.Builtin.Nodes.Self as Self
import qualified Salmon.Builtin.Nodes.Ssh as Ssh
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Ref
import Salmon.Op.Track (Track (..), Tracked (..), bindTracked)
import Salmon.Reporter hiding (choose)

-------------------------------------------------------------------------------

{- | A kind of machine a binary is built for, named as @uname@ names it with
the aliases folded ('parseUname'): @linux@ and @x86_64@, @linux@ and
@aarch64@.
-}
data Platform = Platform
    { platformOs :: Text
    , platformArch :: Text
    }
    deriving (Eq, Ord, Show, Generic)

instance ToJSON Platform
instance FromJSON Platform

-- | @OS-ARCH@: a manifest's key, and part of the name a binary is stored under.
platformName :: Platform -> Text
platformName p = p.platformOs <> "-" <> p.platformArch

mkPlatform :: Text -> Text -> Platform
mkPlatform os arch = Platform (Text.toLower os) (canonical (Text.toLower arch))
  where
    canonical "amd64" = "x86_64"
    canonical "arm64" = "aarch64"
    canonical a = a

-- | What this binary was built for.
localPlatform :: Platform
localPlatform = mkPlatform (Text.pack System.Info.os) (Text.pack System.Info.arch)

{- | Reads @uname -s -m@: exactly two words, of the characters such words
have (they end up in a file name). Anything else, a login banner printed by
the remote shell's startup files say, is no answer.
-}
parseUname :: Text -> Maybe Platform
parseUname out = case Text.words out of
    [os, arch] | all plain [os, arch] -> Just (mkPlatform os arch)
    _ -> Nothing
  where
    plain w = Text.all (\c -> isAscii c && (isAlphaNum c || c == '_')) w

-------------------------------------------------------------------------------

-- | Where the binary for a platform comes from.
data Binaries
    = {- | This binary (or any one built for this machine's platform), for
      targets of the same platform and no other.
      -}
      ThisPlatformOnly Self.SelfPath
    | {- | A 'Manifest' file on this machine, read when @up@ or @check@ runs.
      With a commit, a manifest recording another one is refused: a remote
      salmon of another commit may not read the directive it is handed.
      -}
      FromManifest FilePath (Maybe Text)
    deriving (Eq, Show, Generic)

instance ToJSON Binaries
instance FromJSON Binaries

{- | One build of one salmon binary, for several platforms:

> { "commit": "1c2d422..."
> , "binaries":
>     { "linux-x86_64":  {"path": "my-salmon-x86_64",  "sha256": "<64 hex digits>"}
>     , "linux-aarch64": {"path": "my-salmon-aarch64", "sha256": "<64 hex digits>"}
>     }
> }

A relative path is relative to the manifest's own directory.
-}
data Manifest = Manifest
    { manifestCommit :: Text
    , manifestBinaries :: Map Text ManifestEntry
    -- ^ by 'platformName'
    }
    deriving (Eq, Show)

data ManifestEntry = ManifestEntry
    { entryPath :: FilePath
    , entrySha256 :: Text
    }
    deriving (Eq, Show)

instance ToJSON Manifest where
    toJSON m = object ["commit" .= m.manifestCommit, "binaries" .= m.manifestBinaries]

instance FromJSON Manifest where
    parseJSON = withObject "Manifest" $ \o -> Manifest <$> o .: "commit" <*> o .: "binaries"

instance ToJSON ManifestEntry where
    toJSON e = object ["path" .= e.entryPath, "sha256" .= e.entrySha256]

instance FromJSON ManifestEntry where
    parseJSON = withObject "ManifestEntry" $ \o -> do
        path <- o .: "path"
        sha <- Text.toLower <$> o .: "sha256"
        unless (Text.length sha == 64 && Text.all (\c -> isDigit c || c `elem` ['a' .. 'f']) sha) $
            fail "sha256 is not 64 hex digits"
        pure (ManifestEntry path sha)

-- | The manifest at a path, its entries' paths resolved against its directory.
readManifest :: FilePath -> IO (Either Text Manifest)
readManifest path = do
    r <- try (ByteString.readFile path)
    pure $ case r of
        Left (e :: IOException) -> Left ("cannot read the manifest: " <> Text.pack (show e))
        Right bytes -> case Aeson.eitherDecodeStrict bytes of
            Left e -> Left ("the manifest " <> Text.pack path <> " is not one: " <> Text.pack e)
            Right m -> Right m{manifestBinaries = fmap resolve m.manifestBinaries}
  where
    resolve e = e{entryPath = takeDirectory path </> e.entryPath}

-- | The binary for a platform, on this machine, and its SHA-256.
data Chosen = Chosen
    { chosenPlatform :: Platform
    , chosenPath :: FilePath
    , chosenSha256 :: Text
    }
    deriving (Eq, Show)

-- | The binary for a target of this platform, or why there is none.
choose :: Binaries -> Platform -> IO (Either Text Chosen)
choose (FromManifest path commit) platform =
    (>>= chooseFromManifest path commit platform) <$> readManifest path
choose (ThisPlatformOnly self) platform
    | platform /= localPlatform =
        pure . Left $
            "the target is " <> platformName platform <> " and the only binary here is for " <> platformName localPlatform <> "; declare a manifest with one for it"
    | otherwise = do
        r <- try (ByteString.readFile path)
        pure $ case r of
            Left (e :: IOException) -> Left ("cannot read this binary: " <> Text.pack (show e))
            Right bytes -> Right (Chosen platform path (contentDigest bytes))
  where
    path = Self.getSelfPath self

chooseFromManifest :: FilePath -> Maybe Text -> Platform -> Manifest -> Either Text Chosen
chooseFromManifest path commit platform m
    | Just wanted <- commit
    , wanted /= m.manifestCommit =
        Left ("the manifest " <> Text.pack path <> " is of commit " <> m.manifestCommit <> ", not " <> wanted)
    | otherwise = case Map.lookup (platformName platform) m.manifestBinaries of
        Just e -> Right (Chosen platform e.entryPath e.entrySha256)
        Nothing ->
            Left $
                "the target is " <> platformName platform <> " and the manifest " <> Text.pack path <> " has no binary for it (it has "
                    <> (if Map.null m.manifestBinaries then "none" else Text.intercalate ", " (Map.keys m.manifestBinaries))
                    <> ")"

-------------------------------------------------------------------------------

-- | A binary to have on a machine, runnable as @DIR/NAME@.
data Bootstrap = Bootstrap
    { bootName :: Text
    -- ^ the link's name: letters, digits, @.@, @_@ and @-@, not starting with @.@ or @-@
    , bootDir :: FilePath
    -- ^ relative to the login's home unless absolute; made if missing
    , bootRemote :: Self.Remote
    , bootBinaries :: Binaries
    , bootPlatform :: Maybe Platform
    -- ^ what the target is, for one that cannot be asked. Taken at its word.
    }
    deriving (Eq, Show)

data Report
    = -- | the target's answer
      Probed !Ssh.Remote !Platform
    | -- | about to send: the local file, its size, the name it will have
      Sending !Ssh.Remote !FilePath !Int !Text
    | -- | verified by the target and linked
      Placed !Ssh.Remote !Text
    | Pruned !Ssh.Remote ![Text]
    deriving (Show)

newtype BootstrapError = BootstrapError Text

instance Show BootstrapError where
    show (BootstrapError t) = "bootstrap: " <> Text.unpack t

instance Exception BootstrapError

{- | Has the right binary at @DIR/NAME@ on the target; see the module's
description. What it tracks can be handed to 'Self.callSelfOpts'.

It stands on 'Self.uploadDirectory', as 'Self.uploadSelf' does, so what
that says of ordering a caller's own nodes holds here too.

@check@: 'Success' when the link names the chosen binary and its bytes hash
to what they should; 'Failure' when they do not, or when there is no
binary for the target (so @up@ runs, and says so by failing); 'Unknown'
when the target did not answer.

@down@ does nothing, like the self upload's: the binary may be serving
other declarations.
-}
deliverBinary :: Ssh.ClientOpts -> Reporter Report -> Reporter Self.Report -> Bootstrap -> Tracked' Self.RemoteSelf
deliverBinary opts r rSelf b =
    Tracked
        (Track $ const (foldl inject node (Self.uploadDirectory opts rSelf b.bootRemote b.bootDir)))
        (Self.RemoteSelf b.bootRemote (b.bootDir </> Text.unpack b.bootName))
  where
    remote = sshRemote b
    node =
        op "bootstrap-binary" (deps [Binary.justInstall Debian.ssh]) $ \actions ->
            actions
                { help = "puts the " <> b.bootName <> " built for the machine at " <> bootSite b
                , notes =
                    sourceNotes b.bootBinaries
                        <> ["declared to be " <> platformName p | Just p <- [b.bootPlatform]]
                , ref = mkRef "bootstrap-binary" (remote.remoteUser, remote.remoteHost, b.bootDir, b.bootName)
                , check = checked
                , up = placed
                }

    checked = case validate b of
        Left why -> pure (Failure why)
        Right () -> do
            asked <- askPlatform
            case asked of
                Left _ -> pure Unknown
                Right platform -> do
                    chosen <- choose b.bootBinaries platform
                    case chosen of
                        Left why -> pure (Failure why)
                        Right c -> do
                            (code, _, _) <- onTarget opts remote (checkScript b c) ""
                            pure (interpretCheck code)

    placed = do
        orThrow (validate b)
        platform <- orThrow =<< askPlatform
        c <- orThrow =<< choose b.bootBinaries platform
        -- the bytes hashed here are the bytes sent, whatever becomes of the
        -- file meanwhile
        bytes <- ByteString.readFile c.chosenPath
        unless (contentDigest bytes == c.chosenSha256) $
            refuse (Text.pack c.chosenPath <> " does not have the SHA-256 it is declared with; nothing was sent")
        runReporter r (Sending remote c.chosenPath (ByteString.length bytes) (storedName b.bootName c))
        ran <- onTarget opts remote (placeScript b c) bytes
        orThrow (succeeded ("placing " <> storedName b.bootName c <> " at " <> bootSite b) ran)
        runReporter r (Placed remote (storedName b.bootName c))

    askPlatform = case b.bootPlatform of
        Just p -> pure (Right p)
        Nothing -> do
            ran@(_, out, _) <- onTarget opts remote "uname -s -m" ""
            case succeeded ("asking " <> Ssh.loginAtHost remote <> " what it is") ran of
                Left why -> pure (Left why)
                Right () -> case parseUname (lenient out) of
                    Nothing -> pure (Left (Ssh.loginAtHost remote <> " did not answer `uname -s -m` with an OS and an architecture"))
                    Just p -> Right p <$ runReporter r (Probed remote p)

    refuse = throwIO . BootstrapError
    orThrow :: Either Text a -> IO a
    orThrow = either refuse pure

sourceNotes :: Binaries -> [Text]
sourceNotes (ThisPlatformOnly self) = ["binary " <> Text.pack (Self.getSelfPath self) <> ", for " <> platformName localPlatform <> " only"]
sourceNotes (FromManifest path commit) = ("manifest " <> Text.pack path) : ["commit " <> c | Just c <- [commit]]

{- | 'deliverBinary', then the call: 'Self.uploadAndCallSelfOpts' for a
target of any platform there is a binary for. The node tracked is the call.
-}
bootstrapAndCallSelfOpts ::
    forall directive.
    (ToJSON directive, FromJSON directive) =>
    Self.CallOpts ->
    Reporter Report ->
    Reporter Self.Report ->
    Bootstrap ->
    Track' Ssh.Remote ->
    Track' directive ->
    CLI.BaseCommand ->
    directive ->
    Tracked' (Self.RemoteCall directive)
bootstrapAndCallSelfOpts o r rSelf b mkRemote simulate base directive =
    deliverBinary o.callClient r rSelf b `bindTracked` \self ->
        Self.callSelfOpts o rSelf mkRemote self simulate base directive

{- | Removes the binaries earlier deliveries of this name left beside the one
the link names. A node of its own, which nothing here declares: the copy
never deletes, and a caller who wants this makes it stand on whatever must
have moved to the new binary first. Only @NAME-*-SHA12@ regular files go,
and none when the link names nothing.
-}
removeOldBinaries :: Ssh.ClientOpts -> Reporter Report -> Bootstrap -> Op
removeOldBinaries opts r b =
    op "bootstrap-prune" (deps [Binary.justInstall Debian.ssh]) $ \actions ->
        actions
            { help = "removes the superseded binaries of " <> bootSite b
            , ref = mkRef "bootstrap-prune" (remote.remoteUser, remote.remoteHost, b.bootDir, b.bootName)
            , up = do
                orThrow (validate b)
                ran@(_, out, _) <- onTarget opts remote (pruneScript b) ""
                orThrow (succeeded ("pruning " <> bootSite b) ran)
                runReporter r (Pruned remote (Text.lines (lenient out)))
            }
  where
    remote = sshRemote b
    orThrow = either (throwIO . BootstrapError) pure

-------------------------------------------------------------------------------

sshRemote :: Bootstrap -> Ssh.Remote
sshRemote b = Ssh.Remote b.bootRemote.remoteUser b.bootRemote.remoteHost

bootSite :: Bootstrap -> Text
bootSite b = Ssh.loginAtHost (sshRemote b) <> ":" <> Text.pack (b.bootDir </> Text.unpack b.bootName)

{- | The name goes into file names and patterns, and a @~@ would be expanded
by the call's remote shell and not by the quoted scripts here.
-}
validate :: Bootstrap -> Either Text ()
validate b
    | Text.null b.bootName || Text.any (not . ok) b.bootName || Text.take 1 b.bootName `elem` [".", "-"] =
        Left ("not a name for a binary: " <> Text.pack (show b.bootName))
    | take 1 b.bootDir `elem` ["~", "-"] =
        Left "the directory is relative to the login's home already: no ~, and no leading -"
    | otherwise = Right ()
  where
    ok c = isAscii c && (isAlphaNum c || c `elem` ("._-" :: String))

{- | What the target stores a binary as: named after its contents, so two
versions, or two architectures, never share a file.
-}
storedName :: Text -> Chosen -> Text
storedName name c = Text.intercalate "-" [name, platformName c.chosenPlatform, Text.take 12 c.chosenSha256]

{- | Runs a script on the target with these bytes as its standard input.
Routed as streams that nobody is told of, because that form is the one that
does not take a script ending before it read everything (no such directory,
a full disk) for an error of its own: the exit code and what the script said
are the report. Neither stream is long, and neither holds a secret.
-}
onTarget :: Ssh.ClientOpts -> Ssh.Remote -> Text -> ByteString -> IO (ExitCode, ByteString, ByteString)
onTarget opts remote script stdin = do
    r <- try (Binary.runRouted Binary.streamed (\_ _ -> pure ()) command stdin)
    pure $ case r of
        -- no ssh at all: the exit code ssh has for not getting anywhere
        Left (e :: IOException) -> (ExitFailure 255, "", Text.encodeUtf8 (Text.pack (show e)))
        Right done -> done
  where
    command :: CreateProcess
    command =
        proc "ssh" $
            ["-o", "BatchMode=yes"]
                <> Ssh.clientArgs opts
                <> [Text.unpack (Ssh.loginAtHost remote), remoteCommand AsLoginUser script]

succeeded :: Text -> (ExitCode, ByteString, ByteString) -> Either Text ()
succeeded _ (ExitSuccess, _, _) = Right ()
succeeded what (ExitFailure n, _, err) =
    Left (what <> " failed (ssh exit " <> Text.pack (show n) <> "): " <> Text.strip (Text.takeEnd 2000 (lenient err)))

lenient :: ByteString -> Text
lenient = Text.decodeUtf8With Text.lenientDecode

inDir :: Bootstrap -> Text
inDir b = "cd " <> shellQuote (Text.pack (if null b.bootDir then "." else b.bootDir))

-- | Exits 0 when all is in place, 3 link, 4 contents, 6 no @sha256sum@.
checkScript :: Bootstrap -> Chosen -> Text
checkScript b c =
    Text.intercalate
        "\n"
        [ inDir b <> " 2>/dev/null || exit 3"
        , "f=" <> shellQuote (storedName b.bootName c)
        , "[ \"$(readlink " <> shellQuote b.bootName <> ")\" = \"$f\" ] && [ -x \"$f\" ] || exit 3"
        , "h=$(sha256sum < \"$f\") || exit 6"
        , "[ \"${h%% *}\" = " <> shellQuote c.chosenSha256 <> " ] || exit 4"
        ]

interpretCheck :: ExitCode -> CheckResult
interpretCheck code = case code of
    ExitSuccess -> Success
    ExitFailure 3 -> Failure "the binary for this machine is not in place"
    ExitFailure 4 -> Failure "the binary in place is not the declared one"
    ExitFailure _ -> Unknown

{- | Standard input to a verified file, then the link: each a rename, so
whoever runs @NAME@ meanwhile gets the old binary or the new one, whole.
@NAME@ being a plain file (a 'Self.uploadSelf' was here) is replaced; being
a directory, refused.
-}
placeScript :: Bootstrap -> Chosen -> Text
placeScript b c =
    Text.intercalate
        "\n"
        [ "set -eu"
        , inDir b
        , "n=" <> shellQuote b.bootName
        , "f=" <> shellQuote (storedName b.bootName c)
        , "for d in \"$n\" \"$f\"; do"
        , "  if [ -d \"$d\" ]; then echo \"$d is a directory\" >&2; exit 8; fi"
        , "done"
        , "t=$(mktemp \"./.$n.XXXXXX\")"
        , "trap 'rm -f \"$t\" \"$t.ln\"' EXIT"
        , "cat > \"$t\""
        , "h=$(sha256sum < \"$t\")"
        , "if [ \"${h%% *}\" != " <> shellQuote c.chosenSha256 <> " ]; then echo 'what arrived is not what was sent' >&2; exit 7; fi"
        , "chmod 755 \"$t\""
        , "mv -f \"$t\" \"$f\""
        , "ln -s \"$f\" \"$t.ln\""
        , "mv -f \"$t.ln\" \"$n\""
        ]

-- | Prints what it removes.
pruneScript :: Bootstrap -> Text
pruneScript b =
    Text.intercalate
        "\n"
        [ "set -eu"
        , inDir b
        , "n=" <> shellQuote b.bootName
        , "k=$(readlink \"$n\") || exit 0"
        , "[ -f \"$k\" ] || exit 0"
        , "for f in \"$n\"-*-" <> Text.replicate 12 "[0-9a-f]" <> "; do"
        , "  if [ -f \"$f\" ] && [ ! -L \"$f\" ] && [ \"$f\" != \"$k\" ]; then rm -f \"$f\"; echo \"$f\"; fi"
        , "done"
        ]
