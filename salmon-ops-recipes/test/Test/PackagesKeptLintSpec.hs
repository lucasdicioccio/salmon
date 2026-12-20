{- | No recipe or binary in the tree starts removing Debian packages on
@run down@ without saying so (the owner's answer on PR 405, 2026-12-19).

Since bug @15bfcaba@ a 'Salmon.Builtin.Nodes.Debian.Package.deb' node's
@down@ really removes its package. Every recipe and binary that declared
packages before then was wrapped in 'Salmon.Builtin.Nodes.Debian.Package.packagesKept',
so its @run down@ keeps them as before. This keeps it that way for new code.

Since the owner's answer to escalation @adaf4623@ (option C, 2026-12-20) a
package node's @down@ removes nothing by default, so a wrapper changes
nothing and this lint only makes the choice explicit; whether to keep it is
left to the owner.

It reads source, not graphs: a graph needs a directive to be built, and
nothing enumerates every recipe's directives. The rule, over the modules of
@salmon-ops-recipes@ (@src@, @fixtures@), @salmon-apps@ (@src@, @app@) and
@salmon-ops-recipes-experimental@ (@src@, @app@):

* the /declaring/ modules are those of @salmon-ops/src@ that import
  "Salmon.Builtin.Nodes.Debian.Package", directly or through each other
  (@Debian.OS@, @Self@, @Netbird@, ...), computed here so a new builtin
  joins the list by itself;
* a scanned module importing a declaring module puts package nodes in a
  graph, and must be /covered/: its text names @packagesKept@ (or
  @packagesKeptTrack@, @packagesKeptTracked@), or names the explicit opt-in
  @packagesRemovedOnDown@, or it is imported by at least one scanned module
  and every scanned module importing it is covered (the wrapping is done by
  whoever builds the graph, as a binary's @program@ does).

What it cannot see: a covered module that wraps one of its graphs and not
another. The wrap sits on the entry points (each recipe's exported
functions, each binary's @program@), which is what review checks.
-}
module Test.PackagesKeptLintSpec (tests) where

import Control.Monad (filterM, forM)
import Data.List (isPrefixOf, isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
    testGroup
        "packagesKept lint (source)"
        [ testCase "every module that declares Debian packages keeps them on run down, or opts in to removing them" lint
        , testCase "the declaring builtins are found (Debian.OS, Self, ...)" $ do
            declaring <- declaringModules
            mapM_
                (\m -> assertBool (m <> " is a declaring module") (Set.member m declaring))
                ["Salmon.Builtin.Nodes.Debian.Package", "Salmon.Builtin.Nodes.Debian.OS", "Salmon.Builtin.Nodes.Self"]
        , testCase "an uncovered module is reported" $ do
            let mods =
                    Map.fromList
                        [ ("A", Module "a.hs" ["Salmon.Builtin.Nodes.Debian.OS"] False)
                        , ("B", Module "b.hs" ["Salmon.Builtin.Nodes.Debian.OS"] False)
                        , ("C", Module "c.hs" ["B"] True)
                        ]
            assertEqual "only A" ["a.hs"] (uncovered (Set.singleton "Salmon.Builtin.Nodes.Debian.OS") mods)
        ]

data Module = Module
    { modPath :: FilePath
    , modImports :: [String]
    , modNamesKeep :: Bool
    }

lint :: IO ()
lint = do
    declaring <- declaringModules
    files <- concat <$> mapM hsFiles scannedRoots
    assertBool "found the scanned modules" (length files > 50)
    mods <- forM files $ \f -> do
        src <- readFile f
        pure (moduleName f src, Module f (importsOf src) (namesKeep src))
    case uncovered declaring (Map.fromList mods) of
        [] -> pure ()
        bad ->
            assertFailure
                ( unlines $
                    "these modules put Debian package nodes into a graph and neither wrap it in packagesKept nor opt in with packagesRemovedOnDown;"
                        : "since bug 15bfcaba their run down would remove those packages (owner's answer on PR 405):"
                        : fmap ("  " <>) bad
                )

uncovered :: Set.Set String -> Map.Map String Module -> [FilePath]
uncovered declaring mods = sort [m.modPath | (name, m) <- Map.toList mods, direct m, not (covered Set.empty name)]
  where
    direct :: Module -> Bool
    direct m = any (`Set.member` declaring) m.modImports
    importers :: String -> [String]
    importers name = [n | (n, m) <- Map.toList mods, name `elem` m.modImports]
    covered :: Set.Set String -> String -> Bool
    covered seen name
        | Set.member name seen = False
        | otherwise = case Map.lookup name mods of
            Nothing -> False
            Just m
                | m.modNamesKeep -> True
                | otherwise -> case importers name of
                    [] -> False
                    is -> all (covered (Set.insert name seen)) is

-- | The modules of @salmon-ops/src@ that reach "Salmon.Builtin.Nodes.Debian.Package" by import.
declaringModules :: IO (Set.Set String)
declaringModules = do
    files <- hsFiles "../salmon-ops/src"
    mods <- forM files $ \f -> do
        src <- readFile f
        pure (moduleName f src, importsOf src)
    let grow s =
            let s' = Set.union s (Set.fromList [n | (n, is) <- mods, any (`Set.member` s) is])
             in if s' == s then s else grow s'
    pure (grow (Set.singleton "Salmon.Builtin.Nodes.Debian.Package"))

scannedRoots :: [FilePath]
scannedRoots =
    [ "src"
    , "fixtures"
    , "../salmon-apps/src"
    , "../salmon-apps/app"
    , "../salmon-ops-recipes-experimental/src"
    , "../salmon-ops-recipes-experimental/app"
    ]

hsFiles :: FilePath -> IO [FilePath]
hsFiles dir = do
    exists <- doesDirectoryExist dir
    if not exists
        then assertFailure ("missing source directory " <> dir <> " (the test runs from salmon-ops-recipes/)") >> pure []
        else do
            entries <- fmap (dir </>) <$> listDirectory dir
            subdirs <- filterM doesDirectoryExist entries
            here <- filterM doesFileExist (filter (".hs" `isSuffixOf`) entries)
            (here <>) . concat <$> mapM hsFiles subdirs

-- | A @Main@ module is keyed by its path: nothing imports it. (A line of a
-- comment can start with "module" too, hence the capital.)
moduleName :: FilePath -> String -> String
moduleName f src =
    case filter startsUpper (mapMaybe (fmap (takeWhile isNameChar . dropWhile (== ' ')) . stripPrefix' "module ") (lines src)) of
        (n : _) | n /= "Main" -> n
        _ -> f

importsOf :: String -> [String]
importsOf src =
    [ takeWhile isNameChar (dropWhile (== ' ') (maybe rest id (stripPrefix' "qualified " (dropWhile (== ' ') rest))))
    | l <- lines src
    , Just rest <- [stripPrefix' "import " l]
    ]

namesKeep :: String -> Bool
namesKeep src = any (`elem` keepWords) (words (map (\c -> if isNameChar c && c `notElem` (".'" :: String) then c else ' ') src))
  where
    keepWords = ["packagesKept", "packagesKeptTrack", "packagesKeptTracked", "packagesRemovedOnDown"]

startsUpper :: String -> Bool
startsUpper (c : _) = c `elem` ['A' .. 'Z']
startsUpper [] = False

isNameChar :: Char -> Bool
isNameChar c = c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9'] || c `elem` ("._'" :: String)

stripPrefix' :: String -> String -> Maybe String
stripPrefix' p s = if p `isPrefixOf` s then Just (drop (length p) s) else Nothing
