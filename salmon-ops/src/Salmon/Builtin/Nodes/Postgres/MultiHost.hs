{-# LANGUAGE DeriveGeneric #-}

{- | libpq multi-host connection strings: every member of a cluster, and what
libpq must find among them (@specs/pg-patroni.md@, "Routing to the leader",
option 1).

@host=a,b,c port=5432,5432,5432 target_session_attrs=read-write@ makes libpq
try the members in order and keep the first that accepts writes. So a
directive lists the members and never names a primary: after a failover the
same string reaches the new leader at the next connect. It routes at connect
time only (a session open on a demoted leader stays there) and only for libpq
clients.

__Not for PgBouncer.__ PgBouncer (1.24) takes @host=a,b,c@ in @[databases]@ but
round-robins over the hosts with no role check, and refuses
@target_session_attrs@ ("unrecognized connection parameter"): a bouncer must
reach the leader through a routed endpoint instead (the HAProxy primary
listener, @PgBouncer.leaderUpstream@).

Nothing here is used by an existing declaration: the single-server
renderers of "Salmon.Builtin.Nodes.Postgres" are unchanged, and a caller opts
in by building a 'MultiHost'.
-}
module Salmon.Builtin.Nodes.Postgres.MultiHost where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString as ByteString
import Data.Char (chr, isAsciiLower, isAsciiUpper, isDigit, isSpace, ord)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import Numeric (showHex)

import Salmon.Builtin.Nodes.Postgres (
    ConnString (..),
    Database (..),
    Password (..),
    Server (..),
    User (..),
 )

-------------------------------------------------------------------------------

-- | libpq's @target_session_attrs@ values.
data TargetSessionAttrs
    = AnySession
    | ReadWrite
    | ReadOnly
    | PrimaryOnly
    | StandbyOnly
    | PreferStandby
    deriving (Show, Eq, Ord, Enum, Bounded, Generic)

instance ToJSON TargetSessionAttrs
instance FromJSON TargetSessionAttrs

renderTargetSessionAttrs :: TargetSessionAttrs -> Text
renderTargetSessionAttrs AnySession = "any"
renderTargetSessionAttrs ReadWrite = "read-write"
renderTargetSessionAttrs ReadOnly = "read-only"
renderTargetSessionAttrs PrimaryOnly = "primary"
renderTargetSessionAttrs StandbyOnly = "standby"
renderTargetSessionAttrs PreferStandby = "prefer-standby"

{- | Every member a client may be sent to, in the order libpq tries them, and
what the one it keeps must be. The members are a set as far as routing goes;
their order only decides who is asked first.
-}
data MultiHost = MultiHost
    { multihost_members :: [Server]
    , multihost_target :: TargetSessionAttrs
    }
    deriving (Show, Eq, Generic)

instance ToJSON MultiHost
instance FromJSON MultiHost

-- | Whichever member accepts writes: Patroni's leader, without naming it.
leader :: [Server] -> MultiHost
leader members = MultiHost members ReadWrite

{- | Everything that would make the rendered string wrong, collected. Empty
means renderable. A host may not hold the list separator or anything the
URL or conninfo syntax would read as structure.
-}
multiHostProblems :: MultiHost -> [Text]
multiHostProblems m =
    mconcat
        [ ["a multi-host connection string needs at least one member" | null m.multihost_members]
        , concatMap memberProblems m.multihost_members
        , ["member " <> site s <> " is listed twice" | s <- duplicates m.multihost_members]
        ]
  where
    memberProblems :: Server -> [Text]
    memberProblems s =
        mconcat
            [ ["a member has an empty host" | Text.null s.serverHost]
            , [ "member host " <> Text.pack (show s.serverHost) <> " holds a character that is not allowed in a host list"
              | Text.any badHostChar s.serverHost
              ]
            , ["member " <> site s <> " has a port outside 1..65535" | s.serverPort < 1 || s.serverPort > 65535]
            ]
    duplicates xs = nub [x | (i, x) <- zip [0 :: Int ..] xs, x `elem` take i xs]
    site :: Server -> Text
    site s = s.serverHost <> ":" <> Text.pack (show s.serverPort)

badHostChar :: Char -> Bool
badHostChar c = isSpace c || c `elem` (",/?#@[]'\"\\%=" :: String)

-------------------------------------------------------------------------------
-- keyword/value form

{- | The libpq keywords that carry the routing, in this order: @host@ (the
hosts, comma-separated), @port@ (one per host, same order) and
@target_session_attrs@. Values are bare: a caller quotes them as its conninfo
does.
-}
conninfoPairs :: MultiHost -> [(Text, Text)]
conninfoPairs m =
    [ ("host", Text.intercalate "," (fmap (.serverHost) m.multihost_members))
    , ("port", Text.intercalate "," (fmap (Text.pack . show . (.serverPort)) m.multihost_members))
    , ("target_session_attrs", renderTargetSessionAttrs m.multihost_target)
    ]

{- | A short public description of the endpoint, for @help@ and as the effect
site of a node keyed by it: @a:5432,b:5432 (read-write)@.
-}
siteText :: MultiHost -> Text
siteText m =
    mconcat
        [ Text.intercalate "," [urlHost s.serverHost <> ":" <> Text.pack (show s.serverPort) | s <- m.multihost_members]
        , " ("
        , renderTargetSessionAttrs m.multihost_target
        , ")"
        ]

-------------------------------------------------------------------------------
-- URL form

{- | The URL form, @postgresql://user:password\@a:5432,b:5432/db?target_session_attrs=read-write@,
for programs that take a URL (PostgREST, an app's @DATABASE_URL@). The
connection string's own server is not used: the members replace it. User,
password and database are percent-encoded (unlike the single-server
@Postgres.connstring@, kept as it is so existing renders do not change).

The result holds the password: it is a secret, and belongs in a file
written at @up@, never in @help@, @notes@ or argv.
-}
multiHostConnstring :: MultiHost -> ConnString Password -> Text
multiHostConnstring m c = renderUrl m c.connstring_user (Just c.connstring_user_pass) c.connstring_db

-- | 'multiHostConnstring' without the @:password@, which libpq then takes from @PGPASSWORD@ or a @.pgpass@.
multiHostConnstringWithoutPassword :: MultiHost -> ConnString a -> Text
multiHostConnstringWithoutPassword m c = renderUrl m c.connstring_user Nothing c.connstring_db

renderUrl :: MultiHost -> User -> Maybe Password -> Database -> Text
renderUrl m user pass db =
    mconcat
        [ "postgresql://"
        , percentEncode user.userRole
        , maybe "" (\p -> ":" <> percentEncode p.revealPassword) pass
        , "@"
        , Text.intercalate "," [urlHost s.serverHost <> ":" <> Text.pack (show s.serverPort) | s <- m.multihost_members]
        , "/"
        , percentEncode db.getDatabase
        , "?target_session_attrs="
        , renderTargetSessionAttrs m.multihost_target
        ]

-- | An IPv6 literal goes in brackets in a URL; anything else as it is.
urlHost :: Text -> Text
urlHost h
    | Text.any (== ':') h = "[" <> h <> "]"
    | otherwise = h

-- | RFC 3986: unreserved characters as they are, every other UTF-8 byte as @%XX@.
percentEncode :: Text -> Text
percentEncode = Text.concat . fmap enc . ByteString.unpack . Text.encodeUtf8
  where
    enc w
        | unreserved c = Text.singleton c
        | otherwise = Text.pack ('%' : pad (fmap toUpperHex (showHex w "")))
      where
        c = chr (fromIntegral w)
    unreserved c = isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("-._~" :: String)
    pad s = replicate (2 - length s) '0' <> s
    toUpperHex c
        | isAsciiLower c = chr (ord c - 32)
        | otherwise = c
