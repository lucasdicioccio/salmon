module SreBox.Initialize where

import Control.Exception (IOException, try)
import Data.Text (Text)
import qualified Data.Text as Text
import System.Exit (ExitCode (..))
import qualified System.Posix.Files as Posix
import qualified System.Posix.User as Posix
import System.Process (proc, readCreateProcessWithExitCode)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Debian.Package (packagesKept)
import qualified Salmon.Builtin.Nodes.Debian.OS as Debian
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import qualified Salmon.Builtin.Nodes.User as User
import Salmon.Op.OpGraph (inject)
import Salmon.Op.Track
import Salmon.Reporter

-- | @authorizedKey@, if provided, is the literal contents of a public key
-- (e.g. an @id_ed25519.pub@ line) to allow to log in as the salmon user.
-- Reading it from a file is the caller's job (typically the seed\/Configure
-- step, on the commanding machine) -- this recipe only ever sees key material
-- it's handed, matching every other recipe's key-exchange-agnostic stance.
--
-- A second run changes nothing: the two nodes whose commands would touch the
-- machine again (@usermod -p@ dates the password change, @chown -R@ goes over
-- everything the user has put in its home since) are skipped when what they
-- are for already holds.
initialize :: Reporter User.Report -> Maybe Text -> Op
initialize r authorizedKey = packagesKept $
    op "initialize" (deps [sudoerfile, tmpdir, passwordlessUser, homeOwnership]) id
  where
    sudoerfile :: Op
    sudoerfile =
        FS.filecontentsInSharedDir
            (FS.FileContents "/etc/sudoers.d/salmon" sudoercontent)

    sudoercontent :: Text
    sudoercontent =
        Text.unlines
            [ Text.unwords
                [ "salmon"
                , "ALL=(ALL)"
                , "NOPASSWD:"
                , "ALL"
                ]
            ]

    sudoUser :: Op
    sudoUser = User.user r Debian.useradd mkGroup (User.NewUser user [sudo])

    passwordlessUser :: Op
    passwordlessUser = amendNode (\ext -> ext{check = checkPasswordLocked user}) $ User.passwordless r Debian.usermod mkUser user

    -- chowned recursively and last, so it also covers .ssh/authorized_keys
    -- if 'authorizedKeyOp' created it.
    homeOwnership :: Op
    homeOwnership =
        maybe id (flip inject) authorizedKeyOp $
            amendNode (\ext -> ext{check = checkOwned user salmonGroup made}) (User.chown r Debian.chown True (User.Owner user salmonGroup) "/home/salmon")
                `inject` tmpdir

    -- what this recipe itself makes under the home directory
    made :: [FilePath]
    made =
        ["/home/salmon", "/home/salmon/tmp"]
            <> maybe [] (const ["/home/salmon/.ssh", "/home/salmon/.ssh/authorized_keys"]) authorizedKey

    -- forced to run after 'homeDir', rather than relying on `mkdir -p`
    -- implicitly creating /home/salmon as a side effect of some other subdir
    authorizedKeyOp :: Maybe Op
    authorizedKeyOp =
        (`inject` homeDir) . FS.appendLineIfMissing . FS.AppendLineIfMissing "/home/salmon/.ssh/authorized_keys" <$> authorizedKey

    salmonGroup :: User.Group
    salmonGroup = User.Group "salmon"

    mkUser :: Track' User.User
    mkUser = Track $ \u -> User.user r Debian.useradd mkGroup (User.NewUser u [sudo])

    mkGroup :: Track' User.Group
    mkGroup = Track $ \grp -> User.group r Debian.groupadd grp

    user :: User.User
    user = User.User "salmon"

    sudo :: User.Group
    sudo = User.Group "sudo"

    -- /home/salmon/tmp and /home/salmon/.ssh both live under the user's home
    -- dir; force that ordering explicitly with 'inject' rather than relying
    -- on `mkdir -p`'s incidental parent-creation, so the graph reflects the
    -- real "home dir first" relationship (relevant once this recipe is
    -- generalized to initializing more than the single hardcoded salmon user).
    homeDir :: Op
    homeDir = FS.dir (FS.Directory "/home/salmon") `inject` sudoUser

    tmpdir :: Op
    tmpdir = FS.dir (FS.Directory "/home/salmon/tmp") `inject` homeDir

-------------------------------------------------------------------------------

{- | Whether password login is off already. Compares, and never says what it
read: the field is a password hash.
-}
checkPasswordLocked :: User.User -> IO CheckResult
checkPasswordLocked u = do
    r <- try (readCreateProcessWithExitCode (proc "getent" ["shadow", Text.unpack u.userName]) "")
    pure $ case r of
        Left (_ :: IOException) -> Unknown
        Right (ExitSuccess, out, _) -> passwordLocked (Text.pack out)
        Right _ -> Unknown

-- | Reads one line of the shadow file.
passwordLocked :: Text -> CheckResult
passwordLocked entry = case Text.splitOn ":" (Text.strip entry) of
    (_ : "*" : _) -> Success
    (_ : _ : _) -> Failure "the user still has a password field"
    _ -> Unknown

-- | Whether these paths, themselves and not what is below them, belong to this user and group.
checkOwned :: User.User -> User.Group -> [FilePath] -> IO CheckResult
checkOwned u g paths = do
    r <- try $ do
        uid <- Posix.userID <$> Posix.getUserEntryForName (Text.unpack u.userName)
        gid <- Posix.groupID <$> Posix.getGroupEntryForName (Text.unpack g.groupName)
        let ours path = (\st -> Posix.fileOwner st == uid && Posix.fileGroup st == gid) <$> Posix.getSymbolicLinkStatus path
        and <$> traverse ours paths
    pure $ case r of
        Right True -> Success
        Right False -> Failure "not all owned by the user"
        Left (_ :: IOException) -> Failure "the user or one of the paths is missing"

{- | The one public key of a key file, as an @authorized_keys@ line. Refuses
anything else, a private key first of all: what is accepted here goes into a
directive and into report text. The reason never quotes the contents.
-}
publicKeyLine :: Text -> Either Text Text
publicKeyLine contents
    | "PRIVATE KEY" `Text.isInfixOf` contents = Left "this is a private key; give the .pub file"
    | otherwise = case filter meaningful (Text.strip <$> Text.lines contents) of
        [line]
            | isKey (Text.words line) -> Right line
            | otherwise -> Left "this is not an SSH public key"
        [] -> Left "there is no SSH public key in it"
        _ -> Left "it holds more than one line; give a file with one public key"
  where
    meaningful line = not (Text.null line || "#" `Text.isPrefixOf` line)
    -- options may come first, hence any two neighbours
    isKey ws = or (zipWith (\kind body -> kind `elem` keyTypes && "AAAA" `Text.isPrefixOf` body) ws (drop 1 ws))
    keyTypes =
        [ "ssh-ed25519"
        , "ssh-rsa"
        , "ssh-dss"
        , "ecdsa-sha2-nistp256"
        , "ecdsa-sha2-nistp384"
        , "ecdsa-sha2-nistp521"
        , "sk-ssh-ed25519@openssh.com"
        , "sk-ecdsa-sha2-nistp256@openssh.com"
        ]
