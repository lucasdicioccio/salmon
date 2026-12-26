{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.SiteRebuild": the declaration, the two units, and the script itself
run on small invented sites in scratch directories (bash, GNU find, util-linux'
flock), against a model of when it should build. No unit is installed.
-}
module Test.SiteRebuildSpec (tests) where

import Control.Concurrent (threadDelay)
import Control.Monad (foldM, forM_, unless, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.List (isInfixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as TextIO
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, parseTimeM)
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist, findExecutable, listDirectory, removeFile, renameDirectory, renameFile, setModificationTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, terminateProcess, waitForProcess, withCreateProcess)
import Test.QuickCheck
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import qualified Salmon.Builtin.Nodes.Systemd.Job as Job
import SreBox.SiteRebuild

around :: Around
around = Around "notes" "/home/me/.local/state/notes" "/home/me/notes/site"

rebuild :: Rebuild
rebuild = Rebuild ["/home/me/notes/build"] ["/home/me/notes/src"] Nothing Nothing "/home/me/.config/systemd/user"

tests :: TestTree
tests =
    testGroup
        "SreBox.SiteRebuild"
        [ testCase "the declaration's file and its round trip" $ do
            assertEqual "" (Right rebuild) (Aeson.eitherDecode "{\"command\": [\"/home/me/notes/build\"], \"watch\": [\"/home/me/notes/src\"], \"unit_dir\": \"/home/me/.config/systemd/user\"}")
            assertEqual "" 15 (minutes rebuild)
            let hourly = rebuild{rebuild_every_minutes = Just 60}
            assertEqual "" (Just hourly) (Aeson.decode (Aeson.encode hourly))
            let updated = rebuild{rebuild_update = Just ["/home/me/notes/pull", "now"]}
            assertEqual "" (Just updated) (Aeson.decode (Aeson.encode updated))
        , testCase "refusals" $ do
            assertEqual "" [] (problems around rebuild)
            assertEqual "a neighbour is not inside" [] (problems around rebuild{rebuild_watch = ["/home/me/notes/site-src", "/home/me/notes/build"]})
            forM_
                [ rebuild{rebuild_command = []}
                , rebuild{rebuild_command = ["make"]}
                , rebuild{rebuild_command = ["/bin/x", "a\nb"]}
                , rebuild{rebuild_update = Just []}
                , rebuild{rebuild_update = Just ["git", "pull"]}
                , rebuild{rebuild_update = Just ["/bin/x", "a\nb"]}
                , rebuild{rebuild_watch = []}
                , rebuild{rebuild_watch = ["src"]}
                , rebuild{rebuild_watch = ["/home/me/notes"]}
                , rebuild{rebuild_watch = ["/home/me/notes/"]}
                , rebuild{rebuild_watch = ["/home/me/notes/site/css"]}
                , rebuild{rebuild_watch = ["/home/me/.local/state/notes/tunnel.key"]}
                , rebuild{rebuild_watch = ["/home/me/notes/src", "/home/me/notes/.git"]}
                , rebuild{rebuild_every_minutes = Just 0}
                , rebuild{rebuild_every_minutes = Just 7}
                , rebuild{rebuild_every_minutes = Just 90}
                , rebuild{rebuild_unit_dir = "units"}
                ]
                $ \r -> assertBool (show r) (not (null (problems around r)))
        , testCase "the units" $ do
            assertEqual
                ""
                [ "[Unit]"
                , "Description=rebuilds the site of notes when its source has changed (salmon)"
                , ""
                , "[Service]"
                , "Type=oneshot"
                , "Nice=19"
                , "IOSchedulingClass=idle"
                , "CPUWeight=idle"
                , "TimeoutStartSec=3600"
                , "ExecStart=/bin/bash /home/me/.local/state/notes/rebuild"
                ]
                (Text.lines (Job.renderJobService (rebuildJob around rebuild)))
            assertEqual
                ""
                [ "[Unit]"
                , "Description=runs notes-rebuild.service (salmon)"
                , ""
                , "[Timer]"
                , "Unit=notes-rebuild.service"
                , "OnCalendar=*-*-* *:00/15:00"
                , "Persistent=true"
                , ""
                , "[Install]"
                , "WantedBy=timers.target"
                ]
                (Text.lines (Job.renderTimer (rebuildTimer around rebuild)))
        , testCase "every period accepted is that period, says systemd" everyPeriod
        , testProperty "an accepted period divides a day, and the default is one" $ \n ->
            isJust (calendar defaultMinutes) .&&. (isJust (calendar n) ==> n > 0 && 1440 `mod` n == 0)
        , testProperty "the wait after a failure: never under a period, never shrinks, at most six hours or a period" $
            forAll (elements [1, 5, 15, 60, 1440]) $ \period -> forAll (choose (1, 100)) $ \n ->
                let w = retryWait period n
                 in counterexample (show w) $
                        w >= period * 60 && w <= max (6 * 3600) (period * 60) && w <= retryWait period (n + 1)
        , testProperty "the script waits as retryWait says" $
            withMaxSuccess 25 $
                forAll (elements [1, 15, 60, 720]) $ \period -> forAll (choose (1, 40)) $ \failures ->
                    ioProperty . withSite $ \s -> do
                        let s' = s{site_period = period}
                        writeFile (site_src s </> "broken") ""
                        _ <- tick s' []
                        [hash, _, at] <- words <$> readRecord s
                        writeFile (attemptPath (site_around s)) (unwords [hash, show failures, at] <> "\n")
                        (_, _, err) <- tick s' []
                        let expected = retryWait period failures `div` 60
                        -- a tick in a later second rounds up to the same minute, at worst one less
                        pure (counterexample err (any (\m -> ("next try in " <> show m <> " min") `isInfixOf` err) [expected, expected - 1]))
        , testProperty "a name is ignored exactly when find would leave it out" $
            withMaxSuccess 10 $
                forAll (vectorOf 12 awkwardName) $ \names -> ioProperty . withSite $ \s -> do
                    -- each name alone decides whether a build is called for
                    _ <- tick s []
                    results <- mapM (addOne s) (Map.keys (Map.fromList [(n, ()) | n <- names, n `notElem` ["index", "broken"]]))
                    pure (conjoin [counterexample (show n) (built === not (ignoredName n)) | (n, built) <- results])
        , testProperty "it builds when, and only when, the source differs from the last good build" $
            withMaxSuccess 40 (forAllShrink (listOf step) (shrinkList (const [])) followsTheModel)
        , testCase "awkward words reach the build as they are" $ withSite $ \s -> do
            let args = ["it's", "a b", "$HOME", "`id`", "%h \"q\"", "", "*"]
            code <- tickWith s ["/bin/bash", "-c", "printf '<%s>' \"$@\"; echo page > \"$0\"", Text.pack (site_out s </> "index.html")] args
            assertEqual "" ExitSuccess code
            assertEqual "" (concat ["<" <> Text.unpack a <> ">" | a <- args]) =<< readFile (logPath (site_around s))
        , testCase "an edit during a build is another build, and then no more" $ withSite $ \s -> do
            -- the first build edits the source once it has copied it
            writeFile (site_dir s </> "during") "echo later > src/index; rm during"
            assertEqual "" (ExitSuccess, 1) =<< outcome s
            assertEqual "" "first\n" =<< readFile (site_out s </> "index.html")
            assertEqual "" (ExitSuccess, 2) =<< outcome s
            assertEqual "" "later\n" =<< readFile (site_out s </> "index.html")
            assertEqual "" (ExitSuccess, 2) =<< outcome s
        , testCase "another command, or a served folder that was emptied, is another build" $ withSite $ \s -> do
            assertEqual "" (ExitSuccess, 1) =<< outcome s
            removeFile (site_out s </> "index.html")
            assertEqual "" (ExitSuccess, 2) =<< outcome s
            assertEqual "" ExitSuccess =<< tickWith s ["/bin/bash", Text.pack (site_dir s </> "build")] ["more"]
            assertEqual "" 3 =<< builds s
        , testCase "a build's output is in a private file and not in what the unit logs" $ withSite $ \s -> do
            writeFile (site_dir s </> "during") "echo a private title; echo a private title >&2; exit 3"
            (code, out, err) <- tick s []
            assertEqual "" (ExitFailure 1) code
            assertBool err ("exit 3" `isInfixOf` err)
            forM_ ["private", site_src s] $ \t -> assertBool (out <> err) (not (t `isInfixOf` (out <> err)))
            assertEqual "" "a private title\na private title\n" =<< readFile (logPath (site_around s))
            assertEqual "" 0o600 . (`mod` 0o1000) . fileMode =<< getFileStatus (logPath (site_around s))
        , testCase "the build gets no variable of the caller's, and no standard input" $ withSite $ \s -> do
            writeFile (site_dir s </> "during") "env; cat"
            _ <- outcome s
            vars <- lines <$> readFile (logPath (site_around s))
            assertEqual (unlines vars) ["HOME", "LANG", "OLDPWD", "PATH", "PWD", "SALMON_REBUILD", "SHLVL", "USER", "_"] (sort (map (takeWhile (/= '=')) vars))
        , testCase "a source that is not there: a failure, no build, the pages stay" $ withSite $ \s -> do
            assertEqual "" (ExitSuccess, 1) =<< outcome s
            renameDirectory (site_src s) (site_src s <> ".away")
            assertEqual "" (ExitFailure 1, 1) =<< outcome s
            assertEqual "" "first\n" =<< readFile (site_out s </> "index.html")
            renameDirectory (site_src s <> ".away") (site_src s)
            assertEqual "" (ExitSuccess, 1) =<< outcome s
        , testCase "an update brings a change, then nothing, then fails: the pages stay and no wait starts" $ withSite $ \s -> do
            let updating how = do
                    TextIO.writeFile (scriptPath (site_around s)) $
                        renderScript (site_around s) ((declared s [inSite s "build"]){rebuild_update = Just ["/bin/bash", "-c", how, Text.pack (site_dir s)]})
                    (code, out, err) <- readCreateProcessWithExitCode (process s []) ""
                    n <- builds s
                    page <- readFile (site_out s </> "index.html")
                    length page `seq` pure (code, n, page, out <> err)
                brings = "[ -z \"$A_KEY\" ] && echo fetched > \"$0/src/index\""
            (code1, n1, page1, _) <- updating brings
            assertEqual "a change" (ExitSuccess, 1, "fetched\n") (code1, n1, page1)
            (code2, n2, _, _) <- updating brings
            assertEqual "nothing new" (ExitSuccess, 1) (code2, n2)
            (code3, n3, page3, said) <- updating "echo half > \"$0/src/index\"; echo a private title; exit 7"
            assertEqual "offline" (ExitFailure 1, 1, "fetched\n") (code3, n3, page3)
            assertBool said ("could not be brought up to date (exit 7)" `isInfixOf` said && not ("private" `isInfixOf` said))
            assertEqual "" "a private title\n" =<< readFile (updateLogPath (site_around s))
            assertEqual "not a failed build" False =<< doesFileExist (attemptPath (site_around s))
            (code4, n4, page4, _) <- updating "echo again > \"$0/src/index\""
            assertEqual "built at the next look" (ExitSuccess, 2, "again\n") (code4, n4, page4)
        , testCase "without an update the script has no trace of one" $
            assertBool "" (not ("update" `Text.isInfixOf` renderScript around rebuild))
        , testCase "never two at once: a tick gives way, a run by hand waits" $ withSite $ \s -> do
            writeFile (site_dir s </> "during") "rm during; while [ ! -e go ]; do sleep 0.05; done"
            install s
            withCreateProcess (process s []) $ \_ _ _ first -> do
                eventually "the first build did not start" ((== 1) <$> builds s)
                (code, out, _) <- tick s []
                assertEqual "" (ExitSuccess, True) (code, "a build is running" `isInfixOf` out)
                withCreateProcess (process s ["--force"]) $ \_ _ _ byHand -> do
                    threadDelay 500000
                    assertEqual "two at once" 1 =<< builds s
                    writeFile (site_dir s </> "go") ""
                    assertEqual "" ExitSuccess =<< waitForProcess first
                    assertEqual "" ExitSuccess =<< waitForProcess byHand
            assertEqual "" 2 =<< builds s
            assertEqual "a run by hand counts" (ExitSuccess, 2) =<< outcome s
        , testCase "a build that is killed is a failed one, not one to start again at once" $ withSite $ \s -> do
            writeFile (site_dir s </> "during") "rm during; exec sleep 3"
            install s
            withCreateProcess (process s []){create_group = True} $ \_ _ _ p -> do
                eventually "the build did not start" (not <$> doesFileExist (site_dir s </> "during"))
                terminateProcess p
                _ <- waitForProcess p
                pure ()
            -- what is left of the build keeps the lock until it ends
            (_, out, _) <- tick s []
            assertBool out ("a build is running" `isInfixOf` out)
            threadDelay 3200000
            assertEqual "" (ExitFailure 1, 1) =<< outcome s
            assertEqual "" ExitSuccess . (\(c, _, _) -> c) =<< tick s ["--force"]
        ]

-------------------------------------------------------------------------------
-- a small site

data Site = Site {site_dir :: FilePath, site_src :: FilePath, site_out :: FilePath, site_around :: Around, site_period :: Int}

{- | The build copies @src/@ to @out/@, one page being all of it, unless there
is a file named @broken@. It says that it ran in @builds@, and does what is in
@during@ after the copy.
-}
withSite :: (Site -> IO a) -> IO a
withSite act = withSystemTempDirectory "a site's" $ \dir -> do
    let s = Site dir (dir </> "src") (dir </> "out") (Around "notes" (dir </> "state") (dir </> "out")) 15
    mapM_ createDirectory [site_src s, site_out s, dir </> "state"]
    writeFile (site_src s </> "index") "first\n"
    writeFile (dir </> "build") $
        unlines
            [ "set -e"
            , "cd \"$(dirname \"$0\")\""
            , "echo ran >> builds"
            , "[ ! -e src/broken ] || { echo broken; exit 1; }"
            , "cat src/index > out/index.html || echo none > out/index.html"
            , "[ ! -e during ] || . ./during"
            ]
    act s

process :: Site -> [String] -> CreateProcess
process s args = (proc "/bin/bash" (scriptPath (site_around s) : args)){env = Just [("HOME", site_dir s), ("PATH", "/usr/bin:/bin"), ("A_KEY", "secret")]}

install :: Site -> IO ()
install s = installWith s (rebuild_command (declared s [inSite s "build"]))

inSite :: Site -> FilePath -> Text
inSite s = Text.pack . (site_dir s </>)

-- | bash on these words, looking at the site's source
declared :: Site -> [Text] -> Rebuild
declared s command = Rebuild ("/bin/bash" : command) [site_src s] Nothing (Just (site_period s)) "/units"

installWith :: Site -> [Text] -> IO ()
installWith s command =
    TextIO.writeFile (scriptPath (site_around s)) (renderScript (site_around s) (Rebuild command [site_src s] Nothing (Just (site_period s)) "/units"))

tick :: Site -> [String] -> IO (ExitCode, String, String)
tick s args = install s >> readCreateProcessWithExitCode (process s args) "typed"

tickWith :: Site -> [Text] -> [Text] -> IO ExitCode
tickWith s command args = do
    installWith s (command <> args)
    (code, _, _) <- readCreateProcessWithExitCode (process s []) ""
    pure code

builds :: Site -> IO Int
builds s = do
    let f = site_dir s </> "builds"
    there <- doesFileExist f
    if there then length . lines <$> (readFile f >>= \t -> length t `seq` pure t) else pure 0

outcome :: Site -> IO (ExitCode, Int)
outcome s = do
    (code, _, _) <- tick s []
    (,) code <$> builds s

readRecord :: Site -> IO String
readRecord s = readFile (attemptPath (site_around s)) >>= \t -> length t `seq` pure t

eventually :: String -> IO Bool -> IO ()
eventually what ask = go (200 :: Int)
  where
    go 0 = assertFailure what
    go n = ask >>= \ok -> unless ok (threadDelay 50000 >> go (n - 1))

addOne :: Site -> String -> IO (String, Bool)
addOne s name = do
    before <- builds s
    writeFile (site_src s </> name) "x"
    _ <- tick s []
    after <- builds s
    removeFile (site_src s </> name)
    _ <- tick s []
    pure (name, after > before)

awkwardName :: Gen String
awkwardName = oneof [elements [".git", ".gitignore", ".a.swp", "a.swp", ".swp", "..swp", ".a.swpx", ".#a", "#a#", "a~", "~", "~a", "a b", "a\nb", "-print"], listOf1 (elements ".#~swpa") `suchThat` (`notElem` [".", ".."])]

-------------------------------------------------------------------------------
-- the model

data Step = Write String String | Delete String | Rename String String | Touch String | Leftover | Break | Mend | Tick | Later | Force
    deriving (Eq, Show)

step :: Gen Step
step =
    frequency
        [ (4, Write <$> file <*> elements ["a\n", "b\n"])
        , (2, Delete <$> file)
        , (2, Rename <$> file <*> file)
        , (1, Touch <$> file)
        , (1, pure Leftover)
        , (1, pure Break)
        , (2, pure Mend)
        , (8, pure Tick)
        , (2, pure Later)
        , (1, pure Force)
        ]
  where
    file = elements ["index", "one", "sub/one", "sub/two"]

type Tree = Map.Map String String

data Model = Model {source :: Tree, good :: Maybe Tree, failing :: Maybe Tree, count :: Int, served :: Maybe String}

{- | Each step is done to a real source and to the model. After each run of the
script the exit code, the number of builds and the page served are compared.
-}
followsTheModel :: [Step] -> Property
followsTheModel steps = ioProperty . withSite $ \s -> do
    createDirectoryIfMissing True (site_src s </> "sub")
    snd <$> foldM (follow s) (Model (Map.singleton "index" "first\n") Nothing Nothing 0 Nothing, property True) (steps <> [Tick, Tick])

follow :: Site -> (Model, Property) -> Step -> IO (Model, Property)
follow s (m, sofar) what = case what of
    Write f t -> writeFile (at f) t >> pure (m{source = Map.insert f t (source m)}, sofar)
    Delete f -> when (f `Map.member` source m) (removeFile (at f)) >> pure (m{source = Map.delete f (source m)}, sofar)
    Rename f g
        | Just t <- Map.lookup f (source m) -> renameFile (at f) (at g) >> pure (m{source = Map.insert g t (Map.delete f (source m))}, sofar)
        | otherwise -> pure (m, sofar)
    Touch f -> when (f `Map.member` source m) (setModificationTime (at f) (read "2020-01-01 00:00:00 UTC")) >> pure (m, sofar)
    Leftover -> writeFile (at ".index.swp") "x" >> pure (m, sofar)
    Break -> follow s (m, sofar) (Write "broken" "")
    Mend -> follow s (m, sofar) (Delete "broken")
    Tick -> run' [] False
    Force -> run' ["--force"] False
    Later -> expire >> run' [] True
  where
    at f = site_src s </> f
    -- the last failure was long ago
    expire = do
        let f = attemptPath (site_around s)
        there <- doesFileExist f
        when there $ readRecord s >>= \r -> writeFile f (unwords (take 2 (words r) <> ["0"]) <> "\n")

    run' args waited = do
        (code, out, err) <- tick s args
        n <- builds s
        pages <- listDirectory (site_out s)
        page <- if "index.html" `elem` pages then Just <$> (readFile (site_out s </> "index.html") >>= \t -> length t `seq` pure t) else pure Nothing
        let m' = expected (not (null args)) waited
            wanted = (if failing m' == Nothing then ExitSuccess else ExitFailure 1, count m', served m')
        pure (m', sofar .&&. counterexample (show what <> ": " <> out <> err) ((code, n, page) === wanted))

    expected forced waited
        | not forced && good m == Just (source m) = m{failing = Nothing}
        | not forced && not waited && failing m == Just (source m) = m
        | "broken" `Map.member` source m = m{failing = Just (source m), count = count m + 1}
        | otherwise = m{good = Just (source m), failing = Nothing, count = count m + 1, served = Just (Map.findWithDefault "none\n" "index" (source m))}

-------------------------------------------------------------------------------

everyPeriod :: IO ()
everyPeriod = do
    let accepted = [(n, c) | n <- [1 .. 2000], Just c <- [calendar n]]
    assertEqual "" [1, 2, 3, 4, 5, 6, 10, 12, 15, 20, 30, 60, 120, 180, 240, 360, 480, 720, 1440] (map fst accepted)
    tool <- findExecutable "systemd-analyze"
    case tool of
        Nothing -> putStrLn "SKIPPED: no systemd-analyze"
        Just analyze -> forM_ accepted $ \(n, c) -> do
            (code, out, err) <- readCreateProcessWithExitCode (proc analyze ["calendar", "--base-time=2026-01-01 00:00:30 UTC", "--iterations=5", Text.unpack c]){env = Just [("TZ", "UTC")]} ""
            assertEqual err ExitSuccess code
            let times = [t | l <- lines out, (_, _ : rest) <- [break (== ':') l], Just t <- [parseTimeM True defaultTimeLocale "%a %Y-%m-%d %H:%M:%S UTC" rest :: Maybe UTCTime]]
            assertEqual out (replicate 4 (fromIntegral (n * 60))) (zipWith diffUTCTime (drop 1 times) times)
