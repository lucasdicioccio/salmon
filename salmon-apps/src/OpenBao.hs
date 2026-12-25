{-# LANGUAGE OverloadedStrings #-}

{- | "SreBox.OpenBao" as a binary: a secret store on the machine this runs on.

> t=salmon-openbao
> $t config --file openbao.json > openbao.directive   # anywhere: public keys only
> $t run tree < openbao.directive                     # unprivileged: what it will do
> sudo $t run up < openbao.directive                  # on the server

and what its holders and operators do there ('Verb'), each secret on standard
input and never in an argument. "resources\/salmon-apps.md" goes through it.
-}
module OpenBao (
    main,
    Seed (..),
    configure,
    program,
    Verb (..),
    verbs,
    act,
) where

import Control.Exception (bracket_)
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Options.Applicative
import Options.Generic (ParseRecord (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory, (</>))
import System.IO (hIsTerminalDevice, hPutStr, hPutStrLn, hSetEcho, stderr, stdin)

import qualified Salmon.Builtin.CommandLine as CLI
import Salmon.Builtin.Extension (Track')
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Track (Track (..))
import Salmon.Reporter (contramap, reportPrint)
import SreBox.OpenBao

main :: IO ()
main = do
    args <- getArgs
    case args of
        verb : _ | verb `elem` map fst verbs -> CLI.parseCommandLine (info (verbParser <**> helper) (fullDesc <> header "salmon-openbao")) >>= act >>= finish
        _ -> do
            cmd <- CLI.parseCommandLine (info parseRecord (fullDesc <> header "salmon-openbao" <> progDesc "An OpenBao secret store on this machine (run up as root). For the holders of its keys and its operators, on the server: unseal, setup-token, new-root-token, root-share, put, backup, restore; each has --help"))
            CLI.execCommandOrSeed reportPrint configure program cmd
  where
    finish = either (\why -> hPutStrLn stderr (Text.unpack why) >> exitFailure) Text.putStrLn

newtype Seed = Seed FilePath
    deriving (Eq, Show)

instance ParseRecord Seed where
    parseRecord = (Seed <$> strOption (long "file" <> metavar "PATH" <> help "the declaration (JSON): holders and their public keys, threshold, clients")) <**> helper

-- | The declaration with the holders' public keys in it, or what is wrong.
configure :: Configure IO Seed Bao
configure = Configure $ \(Seed path) -> do
    b <- either (\why -> fail (path <> ": " <> why)) pure =<< Aeson.eitherDecodeFileStrict path
    holders <- mapM (withKey (takeDirectory path)) b.bao_holders
    case baoProblems b{bao_holders = holders} of
        [] -> pure b{bao_holders = holders}
        ps -> fail (Text.unpack (Text.intercalate "; " (ps :: [Text])))
  where
    withKey dir h = case h.holder_key_file of
        Nothing -> pure h
        Just file -> do
            -- relative to the declaration; what is wrong with it does not quote it
            key <- publicKeyText <$> ByteString.readFile (dir </> file)
            either (\why -> fail (file <> " " <> Text.unpack why)) (\k -> pure h{holder_key = Just k, holder_key_file = Nothing}) key

program :: Track' Bao
program = Track (baoOp reportPrint)

-------------------------------------------------------------------------------

-- | What a person does on the server.
data Verb
    = Unseal Text
    | SetupToken Text
    | NewRootToken Text
    | RootShare Text
    | -- | the credential, the secret's path, its field
      Put FilePath Text Text
    | Backup Text FilePath
    | Restore Text FilePath
    deriving (Eq, Show)

verbs :: [(String, ParserInfo Verb)]
verbs =
    [ ("unseal", one "opens the store: one holder's share, decrypted, on standard input" (Unseal <$> name))
    , ("setup-token", one "the root token, decrypted, on standard input, for the next run up, which revokes it" (SetupToken <$> name))
    , ("new-root-token", one "begins the making of a root token, which the holders finish with root-share" (NewRootToken <$> name))
    , ("root-share", one "one holder's share for that, decrypted, on standard input" (RootShare <$> name))
    ,
        ( "put"
        , one "writes a secret, its value on standard input" $
            Put
                <$> strOption (long "as" <> metavar "CREDENTIAL" <> help "the credential file of a client that writes there, e.g. /etc/openbao/clients/operator.json")
                <*> strArgument (metavar "PATH" <> help "e.g. agents-exe/main")
                <*> strOption (long "field" <> metavar "NAME" <> value "value" <> showDefault)
        )
    , ("backup", one "copies the encrypted store into a new directory" (Backup <$> name <*> strArgument (metavar "DIR")))
    , ("restore", one "puts a backup into a server just initialised and opened, with its setup token given" (Restore <$> name <*> strArgument (metavar "DIR")))
    ]
  where
    one what p = info p (progDesc what)
    name = strOption (long "name" <> metavar "NAME" <> value "openbao" <> showDefault <> help "the declaration's name")

verbParser :: Parser Verb
verbParser = hsubparser (mconcat [command v i | (v, i) <- verbs])

act :: Verb -> IO (Either Text Text)
act verb = case verb of
    Unseal n -> giveShare (systemPlace n) =<< secretInput "share"
    SetupToken n -> giveSetupToken (systemPlace n) =<< secretInput "token"
    NewRootToken n -> startRootToken (systemPlace n)
    RootShare n -> giveRootShare (systemPlace n) =<< secretInput "share"
    Put credential path field -> putValue credential path field =<< secretInput "value"
    Backup n dir -> takeBackup (systemPlace n) dir
    Restore n dir -> restoreBackup (systemPlace n) dir

-- | All of standard input, or one line typed without an echo.
secretInput :: String -> IO ByteString
secretInput what = do
    typed <- hIsTerminalDevice stdin
    if typed
        then do
            hPutStr stderr (what <> " (not shown as you type): ")
            bracket_ (hSetEcho stdin False) (hSetEcho stdin True >> hPutStrLn stderr "") (C8.hGetLine stdin)
        else ByteString.getContents
