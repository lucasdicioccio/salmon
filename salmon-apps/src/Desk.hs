{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.TunnelDesk" as a binary: an agents-exe session shows its app from
a laptop where @salmon-publish@ works.

agents-exe starts it, as a tool of the agent's that runs on the machine:

> salmon-desk describe
> salmon-desk run --port 8000 --name sales [--hours 2]     # `show` is the same

and the operator, or a timer:

> salmon-desk list
> salmon-desk remove sales-k7m2q9xw
> salmon-desk sweep

@run@ is agents-exe's word here, not salmon's: a page is not a declaration
somebody applies, it lasts as long as the process that shows it.
-}
module Desk (
    main,
    Command (..),
    parser,
) where

import Control.Concurrent.MVar (isEmptyMVar, newEmptyMVar, tryPutMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import qualified Data.Aeson as Aeson
import Data.Aeson ((.=))
import qualified Data.ByteString.Lazy as LByteString
import qualified Data.ByteString.Lazy.Char8 as LC8
import Data.Either (lefts)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Time (UTCTime, defaultTimeLocale, formatTime, getTimeZone, utcToZonedTime)
import Options.Applicative (Parser, argument, command, fullDesc, header, helper, info, long, metavar, optional, progDesc, str, strOption, subparser, switch, (<**>))
import qualified Options.Applicative as Options
import System.Directory (doesFileExist, getHomeDirectory)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.Posix.Signals (Handler (Catch), installHandler, sigHUP, sigINT, sigTERM)

import qualified Salmon.Builtin.CommandLine as CLI
import SreBox.Experiments (Experiment (..), Laptop, SessionPort (..), readLaptop, url)
import SreBox.TunnelDesk

data Command
    = Describe
    | Show Text Text (Maybe Text)
    | Sweep
    | List Bool
    | RemovePage Text
    deriving (Eq, Show)

-- | The settings' file, when not the usual one, and what to do.
parser :: Parser (Maybe FilePath, Command)
parser =
    (,)
        <$> optional (strOption (long "config" <> metavar "PATH" <> Options.help "the desk's settings (SALMON_DESK_CONFIG, or ~/.config/salmon-desk/desk.json)"))
        <*> subparser
            ( mconcat
                [ command "describe" (info (pure Describe <**> helper) (progDesc "the tool, as agents-exe asks for it"))
                , command "run" (info (page <**> helper) (progDesc "show a page for as long as this runs; agents-exe starts it"))
                , command "show" (info (page <**> helper) (progDesc "the same as run"))
                , command "sweep" (info (pure Sweep <**> helper) (progDesc "remove the pages whose process was killed; for a timer"))
                , command "list" (info (List <$> switch (long "json" <> Options.help "one JSON list") <**> helper) (progDesc "the pages of this machine"))
                , command "remove" (info (RemovePage <$> argument str (metavar "NAME" <> Options.help "the page's name or address, as list says it") <**> helper) (progDesc "end a page"))
                ]
            )
  where
    page =
        Show
            <$> strOption (long "port" <> metavar "PORT" <> Options.help "the port in the session's container")
            <*> strOption (long "name" <> metavar "NAME" <> Options.help "the address starts with it")
            <*> optional (strOption (long "hours" <> metavar "HOURS" <> Options.help "for how long; a fraction is fine"))

main :: IO ()
main = do
    (path, cmd) <- CLI.parseCommandLine (info (parser <**> helper) (fullDesc <> progDesc "Shows the app of an agents-exe session, behind the laptop's shared sign-in" <> header "salmon-desk"))
    d <- readDesk path
    case cmd of
        Describe -> LC8.putStrLn (Aeson.encode (describeTool d))
        Show port name hours -> readLaptop' d >>= \l -> showPage d l port name hours
        Sweep -> do
            done <- orFail =<< sweep =<< readLaptop' d
            forM_ done (either (hPutStrLn stderr . ("not removed: " <>) . Text.unpack) (Text.putStrLn . ("removed " <>)))
            unless (null (lefts done)) exitFailure
        List asJson -> do
            l <- readLaptop' d
            list asJson l =<< orFail =<< shown l
        RemovePage name -> do
            l <- readLaptop' d
            orFail =<< removePage l name

-- | The life of one page is this process'.
showPage :: Desk -> Laptop -> Text -> Text -> Maybe Text -> IO ()
showPage d l port name hours = do
    q <- orFail (readRequest d l port name hours)
    session <- maybe "" Text.pack <$> lookupEnv "AGENT_SESSION_ID"
    stop <- newEmptyMVar
    -- opening is short and cleans up after itself: a signal waits for its end
    forM_ [sigTERM, sigINT, sigHUP] $ \s -> installHandler s (Catch (void (tryPutMVar stop ()))) Nothing
    p <- orFail =<< openPage d l session q
    asked <- not <$> isEmptyMVar stop
    until' <- local p.page_port.session_until
    unless asked $ say ["url" .= p.page_url, "open_until" .= until', "behind" .= ("the sign-in" :: Text)]
    why <- closePage l p =<< watchPage l stop p
    say ["ended" .= endingText why, "url" .= p.page_url]
  where
    -- agents-exe may be gone, and the page still has to be taken away
    say fields = void (try (LC8.putStrLn (Aeson.encode (Aeson.object fields)) >> hFlush stdout) :: IO (Either IOException ()))

-- | To the minute, in the machine's time zone.
local :: UTCTime -> IO String
local t = (\zone -> formatTime defaultTimeLocale "%Y-%m-%dT%H:%M%Ez" (utcToZonedTime zone t)) <$> getTimeZone t

list :: Bool -> Laptop -> [Shown] -> IO ()
list asJson l pages = do
    untils <- mapM (local . (.shown_port.session_until)) pages
    if asJson
        then LC8.putStrLn (Aeson.encode [Aeson.object ["name" .= x.shown_page.exp_name, "url" .= url l x.shown_page, "session" .= x.shown_port.session_id, "port" .= x.shown_port.session_port, "open_until" .= until', "alive" .= x.shown_alive] | (x, until') <- zip pages untils])
        else do
            when (null pages) $ putStrLn "no session shows a page"
            forM_ (zip pages untils) $ \(x, until') ->
                Text.putStrLn (Text.intercalate "  " [if x.shown_alive then "open     " else "left over", url l x.shown_page, "port " <> Text.pack (show x.shown_port.session_port) <> " of the session " <> x.shown_port.session_id, "until " <> Text.pack until'])

readDesk :: Maybe FilePath -> IO Desk
readDesk given = do
    home <- getHomeDirectory
    named <- lookupEnv "SALMON_DESK_CONFIG"
    let path = fromMaybe (fromMaybe (home </> ".config/salmon-desk/desk.json") named) given
    there <- doesFileExist path
    unless there $ failWith (path <> " is not there: it says where agents-exe listens, {\"agents_socket\": \"/PATH\"}")
    either (failWith . ((path <> ": ") <>)) pure . deskFromFile home =<< LByteString.readFile path

readLaptop' :: Desk -> IO Laptop
readLaptop' d = do
    home <- getHomeDirectory
    either failWith pure =<< readLaptop home d.desk_laptop_file

orFail :: Either Text a -> IO a
orFail = either (failWith . Text.unpack) pure

failWith :: String -> IO a
failWith why = hPutStrLn stderr ("salmon-desk: " <> why) >> exitFailure
