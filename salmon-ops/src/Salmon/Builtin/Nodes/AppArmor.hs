{-# LANGUAGE OverloadedStrings #-}

{- | AppArmor local overrides: relax or tighten a profile the distribution
ships, without editing the shipped file.

A profile that wants site rules ends with @include if exists \<local\/NAME\>@
(Ubuntu's own profiles all do). 'localOverride' writes that file,
@\/etc\/apparmor.d\/local\/NAME@, with the declared 'Rule's, and reloads the
profile with @apparmor_parser -r \/etc\/apparmor.d\/NAME@. An 'Allow' relaxes
the profile (the first user: Ubuntu 26.04's @wg@ profile only lets @wg@ open
files under @\/etc\/wireguard@); a 'Deny' tightens it.

What it will not do, on purpose:

* __Disable a profile, or edit a shipped one.__ There is no node here for
  @aa-disable@\/@aa-complain@, and no full-profile node yet (see
  @resources/module-notes.md@).
* __Take over a local file it did not write.__ Salmon's file starts with a
  marker line ('markerLine'). A local file that holds anything but blank and
  comment lines without that marker is someone's site policy: 'up' refuses
  it and 'down' leaves it.
* __Write an override the profile never reads.__ A profile without an
  include of its local file makes 'up' fail loudly instead.

The root (@\/etc\/apparmor.d@) is a 'Layout' so the file logic can run in a
temporary directory; 'applyLocalOverride' and 'removeLocalOverride' take the
reload as an argument for the same reason. Layer 0 only: nothing here has
been run against a real AppArmor.
-}
module Salmon.Builtin.Nodes.AppArmor (
    -- * Nodes
    localOverride,
    LocalOverride (..),
    IfProfileAbsent (..),
    Rule (..),
    Layout (..),
    defaultLayout,

    -- * The reload
    Report (..),
    ParserCommand (..),
    parsercommand,

    -- * Pieces, exposed for tests and for nodes that build on them
    profilePath,
    localPath,
    markerLine,
    renderLocalOverride,
    renderRule,
    overrideProblems,
    IncludeStyle (..),
    includeOf,
    checkLocalOverride,
    applyLocalOverride,
    removeLocalOverride,
    NotSalmons (..),
    OverrideRefused (..),
) where

import Control.Exception (Exception, SomeException, throwIO, try)
import Control.Monad (unless, when)
import qualified Data.ByteString as ByteString
import Data.Char (isSpace)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Text.Encoding.Error as Text
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, (</>))
import System.Process.ListLike (proc)

import Salmon.Actions.UpDown (CheckResult (..))
import Salmon.Builtin.Extension
import Salmon.Builtin.Nodes.Binary (Binary, Command (..), withBinary)
import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Builtin.Nodes.Filesystem (hashBytes, removeFileIfPresent)
import Salmon.Op.Ref
import Salmon.Op.Track
import Salmon.Reporter

-------------------------------------------------------------------------------

data Report
    = -- | @apparmor_parser -r@ on this profile file.
      Reload !FilePath !Binary.Report
    deriving (Show)

-------------------------------------------------------------------------------

-- | Where the policy lives. 'defaultLayout' is the real one; tests use a temp dir.
newtype Layout = Layout {apparmorDir :: FilePath}
    deriving (Eq, Show)

defaultLayout :: Layout
defaultLayout = Layout "/etc/apparmor.d"

{- | One rule line of a local override.

'Allow' and 'Deny' are file rules: a path (an absolute path or one starting
with an AppArmor variable such as @\@{HOME}@, globs allowed) and its access
letters (@r@, @rw@, @rwk@, @ix@, ...). 'RawRule' is one line written as
given, for what the file rules do not cover (@capability net_admin,@,
@network inet dgram,@, @owner ...@): it must carry its own trailing comma.
-}
data Rule
    = Allow !Text !Text
    | Deny !Text !Text
    | RawRule !Text
    deriving (Eq, Show)

{- | What to do on a host that does not ship the profile at all (a Debian
host without the profile, a host without AppArmor). 'AbsentFails' is the
strict default; 'AbsentSkips' is for a recipe that runs on both kinds of
host, and answers 'Success' while the profile is missing.
-}
data IfProfileAbsent = AbsentFails | AbsentSkips
    deriving (Eq, Show)

data LocalOverride = LocalOverride
    { overrideProfile :: !Text
    -- ^ the profile's file name under the AppArmor directory (@wg@,
    -- @usr.sbin.cupsd@); the local file has the same name under @local\/@.
    , overrideRules :: ![Rule]
    , overrideIfProfileAbsent :: !IfProfileAbsent
    }
    deriving (Eq, Show)

-------------------------------------------------------------------------------

{- | The local override as a node: writes the file, reloads the profile.

@check@ reads files only (the profile and the local file), never the
kernel; see 'checkLocalOverride' for what that misses.
-}
localOverride :: Reporter Report -> Track' (Binary "apparmor_parser") -> Layout -> LocalOverride -> Op
localOverride r parser layout o =
    withBinary parser parsercommand (ReloadProfile pfile) $ \reload ->
        op "apparmor-local-override" nodeps $ \actions ->
            actions
                { help =
                    mconcat
                        [ "AppArmor local override for profile "
                        , o.overrideProfile
                        , ": "
                        , count isAllow "allow"
                        , ", "
                        , count isDeny "deny"
                        , ", "
                        , count isRaw "raw"
                        ]
                , notes =
                    [ "writes " <> Text.pack lfile <> " and reloads " <> Text.pack pfile <> " with apparmor_parser -r"
                    , "refuses a local file it did not write (first line: " <> markerLine o.overrideProfile <> ")"
                    , "down removes only its own file (empties it if the profile's include is mandatory), then reloads"
                    , case o.overrideIfProfileAbsent of
                        AbsentFails -> "fails if the profile is absent"
                        AbsentSkips -> "does nothing while the profile is absent"
                    , "content-hash: " <> hashBytes (Text.encodeUtf8 (renderLocalOverride o))
                    ]
                        <> ["rule: " <> renderRule rule | rule <- o.overrideRules]
                , ref = mkRef "apparmor-local-override" lfile
                , check = checkLocalOverride layout o
                , up = applyLocalOverride (reload r') layout o
                , down = removeLocalOverride (reload r') layout o
                }
  where
    r' = contramap (Reload pfile) r
    pfile = profilePath layout o.overrideProfile
    lfile = localPath layout o.overrideProfile
    count p word = Text.pack (show (length (filter p o.overrideRules))) <> " " <> word
    isAllow (Allow _ _) = True
    isAllow _ = False
    isDeny (Deny _ _) = True
    isDeny _ = False
    isRaw (RawRule _) = True
    isRaw _ = False

-------------------------------------------------------------------------------

newtype ParserCommand = ReloadProfile FilePath
    deriving (Show)

-- | @apparmor_parser -r PROFILE@: replace the loaded profile(s) defined in that file.
parsercommand :: Command "apparmor_parser" ParserCommand
parsercommand = Command $ \(ReloadProfile path) ->
    proc "apparmor_parser" ["-r", path]

-------------------------------------------------------------------------------

profilePath :: Layout -> Text -> FilePath
profilePath layout name = layout.apparmorDir </> Text.unpack name

localPath :: Layout -> Text -> FilePath
localPath layout name = layout.apparmorDir </> "local" </> Text.unpack name

-- | The first line of every local file salmon writes: its proof of authorship.
markerLine :: Text -> Text
markerLine name = "# salmon apparmor local override for " <> name

renderLocalOverride :: LocalOverride -> Text
renderLocalOverride o =
    Text.unlines $
        [ markerLine o.overrideProfile
        , "# Written by salmon: edits are overwritten, and salmon's down removes this file."
        ]
            <> map renderRule o.overrideRules

renderRule :: Rule -> Text
renderRule rule = case rule of
    Allow path perms -> mconcat [quotePath path, " ", perms, ","]
    Deny path perms -> mconcat ["deny ", quotePath path, " ", perms, ","]
    RawRule line -> line
  where
    quotePath p
        | Text.any isSpace p = "\"" <> p <> "\""
        | otherwise = p

{- | What is wrong with an override, before anything is written. Empty means
nothing. Checked by both 'check' and 'up', since a rule that does not parse
would make @apparmor_parser@ reject the whole profile.
-}
overrideProblems :: LocalOverride -> [Text]
overrideProblems o = nameProblems <> concatMap ruleProblems o.overrideRules
  where
    name = o.overrideProfile
    nameProblems =
        [ "profile name must be one non-empty path component not starting with a dot: " <> name
        | Text.null name || Text.any (`elem` ['/', '\n', '\0']) name || "." `Text.isPrefixOf` name
        ]
    ruleProblems rule = case rule of
        Allow path perms -> fileRule path perms
        Deny path perms -> fileRule path perms
        RawRule line ->
            [ "raw rule must be one non-empty line: " <> line
            | Text.null (Text.strip line) || Text.any (`elem` ['\n', '\r', '\0']) line
            ]
                <> ["raw rule must end with a comma: " <> line | not ("," `Text.isSuffixOf` Text.stripEnd line)]
    fileRule path perms =
        [ "path must start with / or @{: " <> path
        | not ("/" `Text.isPrefixOf` path || "@{" `Text.isPrefixOf` path)
        ]
            <> ["path must not hold a quote, a newline or a NUL: " <> path | Text.any (`elem` ['"', '\n', '\r', '\0']) path]
            <> [ "access must be AppArmor letters (rwaxlkmiuUpPcC): " <> perms
               | Text.null perms || Text.any (`notElem` ("rwaxlkmiuUpPcC" :: String)) perms
               ]

-------------------------------------------------------------------------------

-- | How a profile includes its local file.
data IncludeStyle
    = -- | @include if exists \<local\/NAME\>@: a missing file is fine.
      OptionalInclude
    | -- | @include \<local\/NAME\>@ or @#include \<local\/NAME\>@: a missing file breaks the profile.
      MandatoryInclude
    deriving (Eq, Show)

{- | Does this profile text include @local\/NAME@, and how? Both spellings of
the directive (@include@ and the older @#include@) are recognised; a comment
(@# include@, with a space) is not a directive.
-}
includeOf :: Text -> Text -> Maybe IncludeStyle
includeOf name profile =
    case mapMaybe (style . directive . Text.stripStart) (Text.lines profile) of
        [] -> Nothing
        styles
            | MandatoryInclude `elem` styles -> Just MandatoryInclude
            | otherwise -> Just OptionalInclude
  where
    target = "<local/" <> name <> ">"
    directive l
        | "#include" `Text.isPrefixOf` l = Text.drop 1 l
        | otherwise = l
    style l = case Text.words l of
        ["include", "if", "exists", t] | t == target -> Just OptionalInclude
        ["include", t] | t == target -> Just MandatoryInclude
        _ -> Nothing

-------------------------------------------------------------------------------

-- | 'up' found a local file with rules in it and no marker.
newtype NotSalmons = NotSalmons FilePath

instance Show NotSalmons where
    show (NotSalmons path) =
        "refusing to overwrite " <> path <> ": it holds rules and salmon did not write it (no marker line)"

instance Exception NotSalmons

-- | 'up' cannot write an override that would take effect.
newtype OverrideRefused = OverrideRefused Text

instance Show OverrideRefused where
    show (OverrideRefused why) = "AppArmor local override refused: " <> Text.unpack why

instance Exception OverrideRefused

data Local = LocalAbsent | LocalOurs !ByteString.ByteString | LocalTakeable !ByteString.ByteString | LocalForeign

readLocal :: Text -> FilePath -> IO Local
readLocal name path = do
    exists <- doesFileExist path
    if not exists
        then pure LocalAbsent
        else do
            bytes <- ByteString.readFile path
            let ls = Text.lines (Text.decodeUtf8With Text.lenientDecode bytes)
            pure $ case ls of
                (l : _) | l == markerLine name -> LocalOurs bytes
                _
                    | all commentOrBlank ls -> LocalTakeable bytes
                    | otherwise -> LocalForeign
  where
    commentOrBlank l =
        let s = Text.strip l
         in Text.null s || ("#" `Text.isPrefixOf` s && not ("#include" `Text.isPrefixOf` s))

readProfile :: FilePath -> IO (Maybe Text)
readProfile path = do
    exists <- doesFileExist path
    if exists
        then Just . Text.decodeUtf8With Text.lenientDecode <$> ByteString.readFile path
        else pure Nothing

{- | Is the override in place? Reads two files; asks the kernel nothing.

'Success' when the profile includes its local file and that file holds
exactly what 'renderLocalOverride' gives (or, under 'AbsentSkips', while the
profile is absent). It cannot see a file that is in place but was never
loaded: 'applyLocalOverride' restores the previous file when the reload
fails, so that only happens if salmon dies between the write and the reload,
or if someone writes the same bytes by hand.
-}
checkLocalOverride :: Layout -> LocalOverride -> IO CheckResult
checkLocalOverride layout o
    | problems@(_ : _) <- overrideProblems o = pure (Failure (Text.intercalate "; " problems))
    | otherwise = do
        profile <- readProfile pfile
        case profile of
            Nothing -> pure $ case o.overrideIfProfileAbsent of
                AbsentSkips -> Success
                AbsentFails -> Failure ("no profile at " <> Text.pack pfile)
            Just body -> case includeOf o.overrideProfile body of
                Nothing -> pure (Failure (Text.pack pfile <> " does not include local/" <> o.overrideProfile))
                Just _ -> do
                    local <- readLocal o.overrideProfile lfile
                    pure $ case local of
                        LocalAbsent -> Failure ("missing: " <> Text.pack lfile)
                        LocalOurs bytes
                            | bytes == wanted -> Success
                            | otherwise -> Failure ("contents differ: " <> Text.pack lfile)
                        LocalTakeable _ -> Failure ("not written yet: " <> Text.pack lfile)
                        LocalForeign -> Failure ("not salmon's: " <> Text.pack lfile)
  where
    pfile = profilePath layout o.overrideProfile
    lfile = localPath layout o.overrideProfile
    wanted = Text.encodeUtf8 (renderLocalOverride o)

{- | Write the local file, then reload. If the reload fails, the previous
file (or its absence) is put back before rethrowing, so 'checkLocalOverride'
never reports a rejected override as in place.
-}
applyLocalOverride :: IO () -> Layout -> LocalOverride -> IO ()
applyLocalOverride reload layout o = do
    case overrideProblems o of
        [] -> pure ()
        problems -> throwIO (OverrideRefused (Text.intercalate "; " problems))
    profile <- readProfile pfile
    case profile of
        Nothing -> case o.overrideIfProfileAbsent of
            AbsentSkips -> pure ()
            AbsentFails -> throwIO (OverrideRefused ("no profile at " <> Text.pack pfile))
        Just body -> do
            when (includeOf o.overrideProfile body == Nothing) $
                throwIO (OverrideRefused (Text.pack pfile <> " does not include local/" <> o.overrideProfile <> ": the override would have no effect"))
            local <- readLocal o.overrideProfile lfile
            previous <- case local of
                LocalForeign -> throwIO (NotSalmons lfile)
                LocalAbsent -> pure Nothing
                LocalOurs bytes -> pure (Just bytes)
                LocalTakeable bytes -> pure (Just bytes)
            createDirectoryIfMissing True (takeDirectory lfile)
            ByteString.writeFile lfile (Text.encodeUtf8 (renderLocalOverride o))
            reloaded <- try reload
            case reloaded of
                Right () -> pure ()
                Left (e :: SomeException) -> do
                    maybe (removeFileIfPresent lfile) (ByteString.writeFile lfile) previous
                    throwIO e
  where
    pfile = profilePath layout o.overrideProfile
    lfile = localPath layout o.overrideProfile

{- | Remove salmon's local file and reload. A local file without the marker
is left alone (not salmon's, so not this node's effect). When the profile's
include is mandatory the file is emptied rather than removed, since removing
it would make the profile fail to load. If the reload fails, salmon's file is
put back before rethrowing, so the next @down@ tries again.
-}
removeLocalOverride :: IO () -> Layout -> LocalOverride -> IO ()
removeLocalOverride reload layout o = do
    local <- readLocal o.overrideProfile lfile
    case local of
        LocalOurs bytes -> do
            profile <- readProfile pfile
            let mandatory = (profile >>= includeOf o.overrideProfile) == Just MandatoryInclude
            if mandatory
                then ByteString.writeFile lfile ""
                else removeFileIfPresent lfile
            unless (profile == Nothing) $ do
                reloaded <- try reload
                case reloaded of
                    Right () -> pure ()
                    Left (e :: SomeException) -> do
                        ByteString.writeFile lfile bytes
                        throwIO e
        _ -> pure ()
  where
    pfile = profilePath layout o.overrideProfile
    lfile = localPath layout o.overrideProfile
