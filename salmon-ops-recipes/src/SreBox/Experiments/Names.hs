{-# LANGUAGE OverloadedStrings #-}

{- | The names of experiments published from laptops ("SreBox.Experiments"),
shared by the laptop, which makes them, and the server, which routes them.

An experiment @demo@ of the laptop @anna@ is @demo-anna.DOMAIN@, or
@demo-anna-public.DOMAIN@ without the sign-in. A laptop's name has no dash,
so what follows the last one (before @-public@) is the laptop and nothing
else: the server sends every name that ends in @-anna@ to anna's own tunnel
and __a laptop has no way to say another's name__. The names stay one label,
which one wildcard certificate covers.
-}
module SreBox.Experiments.Names (
    Access (..),
    hostName,
    laptopHost,
    suffix,
    readHost,
    laptopNameProblems,
    experimentNameProblems,
) where

import qualified Data.Char as Char
import Data.Text (Text)
import qualified Data.Text as Text

-- | Who may open an experiment.
data Access
    = -- | who the server's sign-in lets in
      SignedIn
    | -- | anybody
      Public
    deriving (Bounded, Enum, Eq, Ord, Show)

-- | What the names of a laptop's experiments end in, from a domain and the laptop.
suffix :: Text -> Text -> Access -> Text
suffix domain laptop access = "-" <> laptop <> mark <> "." <> domain
  where
    mark = case access of
        SignedIn -> ""
        Public -> "-public"

-- | The full name of an experiment: domain, laptop, access, experiment.
hostName :: Text -> Text -> Access -> Text -> Text
hostName domain laptop access name = name <> suffix domain laptop access

-- | The name that lists a laptop's experiments, behind the sign-in.
laptopHost :: Text -> Text -> Text
laptopHost domain laptop = laptop <> "." <> domain

-- | The laptop, access and experiment a full name says, whoever they are.
readHost :: Text -> Text -> Maybe (Text, Access, Text)
readHost domain host = do
    l <- Text.stripSuffix ("." <> domain) host
    let (access, rest) = maybe (SignedIn, l) ((,) Public) (Text.stripSuffix "-public" l)
        (before, laptop) = Text.breakOnEnd "-" rest
    name <- Text.stripSuffix "-" before
    if null (laptopNameProblems laptop) && not (Text.null name) && not (Text.any (== '.') name) then Just (laptop, access, name) else Nothing

-- | Why a laptop cannot be called this.
laptopNameProblems :: Text -> [Text]
laptopNameProblems n =
    ["the laptop's name \"" <> n <> "\" is not 1 to 20 lowercase letters and digits" | Text.null n || Text.length n > 20 || not (Text.all word n)]
        <> ["a laptop cannot be called \"public\": names end in it when they have no sign-in" | n == "public"]

-- | Why this laptop cannot have an experiment called this.
experimentNameProblems :: Text -> Text -> [Text]
experimentNameProblems laptop n =
    ["the name " <> shown <> " is not lowercase letters, digits and inner dashes" | Text.null n || not (Text.all (\c -> word c || c == '-') n) || Text.head n == '-' || Text.last n == '-']
        <> ["the name " <> shown <> " starts with xn--, which a browser shows as other letters" | "xn--" `Text.isPrefixOf` n]
        <> ["the name " <> shown <> " is too long: with the laptop's it has to fit in 63 characters" | Text.length (hostName "" laptop Public n) - 1 > 63]
  where
    shown = "\"" <> n <> "\""

word :: Char -> Bool
word c = Char.isAsciiLower c || Char.isDigit c && Char.isAscii c
