{- | Calling a kitchen-sink site's refresh hook, with a bearer token, once its
content has changed.

kitchen-sink's @serve@ (kitchen-sink PR 61, @KitchenSink.Engine.RefreshHook@)
has an optional hook: a @POST@ on @--refreshPath@ (default
'defaultRefreshPath') that reruns the site sync. It is authorized by
@Authorization: Bearer \<token\>@, the token being the content of the site's
@--refreshTokenFile@ (or a GitHub signature, which salmon does not use). It
answers 202 when the refresh is scheduled, 401 without a valid token, 405 to
anything but @POST@.

The token is a secret:

* it is read from a pre-provisioned file ('refreshTokenFile') when the call is
  made, never when the graph is built;
* it goes to @curl@ in a configuration on standard input ('refreshCurlConfig'),
  so it is not in argv, and the 'Binary.Report's of the call (argv, captured
  output) do not carry it; @curl@ is not verbose, so it does not echo headers;
* no digest of it is taken anywhere.

The URL is not a secret: it is in argv, in reports and in notes.

/Firing only on a change/ is the caller's business, with a pending marker:
'markRefreshPending' when the content is published, 'firePendingRefresh' after,
which calls every hook only while the marker is there and removes it once they
all answered. A failed call leaves the marker and throws, so the hook is called
again on the next pass even when that pass publishes nothing.
-}
module SreBox.KitchenSinkRefresh (
    RefreshHook (..),
    defaultRefreshPath,
    refreshHookNote,
    RefreshTokenProblem (..),
    readRefreshToken,
    validRefreshToken,
    refreshCurlConfig,
    refreshCurl,
    callRefreshHook,
    markRefreshPending,
    firePendingRefresh,
) where

import Control.Exception (Exception, throwIO)
import qualified Data.ByteString as ByteString
import Data.Char (isControl)
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import System.Directory (doesFileExist, removeFile)
import System.Process.ListLike (proc)

import qualified Salmon.Builtin.Nodes.Binary as Binary
import Salmon.Reporter (Reporter)

-- | One site's refresh hook.
data RefreshHook
    = RefreshHook
    { refreshUrl :: Text
    -- ^ the full URL, path included (e.g. @https://site.example/_kitchen-sink/refresh@)
    , refreshTokenFile :: FilePath
    -- ^ holds the token the site reads from its @--refreshTokenFile@ (first line, trimmed)
    , refreshCaCertFile :: Maybe FilePath
    -- ^ a CA bundle to verify the site with, when it is not in the system's
    }
    deriving (Show, Eq)

-- | kitchen-sink's default @--refreshPath@.
defaultRefreshPath :: Text
defaultRefreshPath = "/_kitchen-sink/refresh"

-- | What a node's @notes@ say about a hook: the URL and the token's path, never the token.
refreshHookNote :: RefreshHook -> Text
refreshHookNote h = mconcat ["refresh hook: POST ", h.refreshUrl, " (bearer token from ", Text.pack h.refreshTokenFile, ")"]

-- | Why a token file cannot be used. Never carries the token.
data RefreshTokenProblem
    = RefreshTokenEmpty !FilePath
    | RefreshTokenControlCharacter !FilePath
    deriving (Eq)

instance Show RefreshTokenProblem where
    show (RefreshTokenEmpty path) = "the refresh token file " <> path <> " is empty"
    show (RefreshTokenControlCharacter path) = "the refresh token in " <> path <> " holds a control character"

instance Exception RefreshTokenProblem

{- | The token as kitchen-sink compares it: the first line, trimmed. Refused
when empty, or when it holds a control character (it would end the header).
-}
validRefreshToken :: FilePath -> ByteString.ByteString -> Either RefreshTokenProblem Text
validRefreshToken path bytes
    | Text.null tok = Left (RefreshTokenEmpty path)
    | Text.any isControl tok = Left (RefreshTokenControlCharacter path)
    | otherwise = Right tok
  where
    tok = Text.strip (Text.takeWhile (/= '\n') (Text.decodeUtf8Lenient bytes))

-- | Reads and checks the token, at call time.
readRefreshToken :: FilePath -> IO Text
readRefreshToken path = either throwIO pure . validRefreshToken path =<< ByteString.readFile path

{- | The @curl@ configuration (given on standard input) for one call: the
token is here, and only here.
-}
refreshCurlConfig :: RefreshHook -> Text -> Text
refreshCurlConfig h tok =
    Text.unlines . concat $
        [ ["silent", "show-error", "fail", "request = POST", "max-time = 30"]
        , ["header = " <> quote ("Authorization: Bearer " <> tok)]
        , ["cacert = " <> quote (Text.pack f) | Just f <- [h.refreshCaCertFile]]
        ]
  where
    quote t = "\"" <> Text.replace "\"" "\\\"" (Text.replace "\\" "\\\\" t) <> "\""

-- | @curl -K - URL@: the URL is the only thing in argv.
refreshCurl :: Binary.Command "curl" RefreshHook
refreshCurl = Binary.Command $ \h -> proc "curl" ["-K", "-", Text.unpack h.refreshUrl]

{- | One call. Throws (@CommandFailed@) when @curl@ fails, which @--fail@
makes it do on any answer that is not a 2xx: a wrong token (401) fails the
caller's @up@. The output is captured, as the command's reports carry it.
-}
callRefreshHook :: Reporter Binary.Report -> RefreshHook -> IO ()
callRefreshHook r h = do
    tok <- readRefreshToken h.refreshTokenFile
    Binary.untrackedExec refreshCurl h (Text.encodeUtf8 (refreshCurlConfig h tok)) r

{- | Records that content was published (the text is what was published, a
revision, for whoever reads the file), so that 'firePendingRefresh' calls the
hooks even if this pass fails before it gets there.
-}
markRefreshPending :: FilePath -> Text -> IO ()
markRefreshPending path what = writeFile path (Text.unpack what <> "\n")

{- | Calls every hook, in order, if the marker is there, then removes it.
The first failure throws and leaves the marker. 'True' when hooks were
called. With no hooks, does nothing and leaves the file alone.
-}
firePendingRefresh :: Reporter Binary.Report -> FilePath -> [RefreshHook] -> IO Bool
firePendingRefresh _ _ [] = pure False
firePendingRefresh r path hooks = do
    pending <- doesFileExist path
    if pending
        then do
            traverse_ (callRefreshHook r) hooks
            removeFile path
            pure True
        else pure False
