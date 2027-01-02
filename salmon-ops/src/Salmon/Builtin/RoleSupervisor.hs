{-# LANGUAGE LambdaCase #-}

{- | The role supervisor's entry point and its @\<role\>ctl@ client
(@specs\/salmon-as-init.md@, "The calling convention" and milestone 3).

A role is one cabal-built binary for one kind of machine: a seed type, a
directive, a 'Configure' and a 'Track''. Under @salmon-init@ it is PID 1's
supervisor slot, and the same binary has three personalities, chosen from
argv alone ('personality'):

  * __the supervisor__: no argument at all, with PID 1's channel named in
    the environment (@SALMON_INIT_FD@, which @salmon-init@ sets for its
    supervisor slot). It reads the role's boot document
    (@\/etc\/salmon-init.json@ by default, a pull-mode document:
    @{"salmon": 1, "id": ..., "seeds": [...]}@), declares its seeds as one
    batch (so 'Configure' runs and one convergence pass follows; a seed that
    fails to configure is reported by the loop, which keeps serving), and
    then is @run serve --listen \/run\/\<role\>\/serve.sock@ plus the role's
    own @run serve@ flags ('roleServeArgs'). Standard input (the console) is
    not read, and @quit@ is refused ('Serve.QuitRefused'). With @--follow@ in
    those flags the boot document is not read: the follower, and its
    @--follow-cache@ when the registry cannot be reached, is where the seeds
    come from. Its first @SIGTERM@ (@salmon-init@ shutting down) makes it
    stand down: every service it holds let go, dependants first, then exit
    ('standDownProducer'); with 'roleDownAtShutdown', every effect's
    @down@ first, within a budget.
  * __the client__: argv0 named @\<role\>ctl@ (a symlink), or a first
    argument @ctl@. @reboot@, @poweroff@ and @halt@ go to PID 1's control
    socket, so they work while the supervisor is wedged or restarting;
    anything else is one line of the serve language sent to the
    supervisor's socket, whose reports are printed as they come (JSON
    lines, "Salmon.Reporter.Tagged").
  * __the ordinary CLI__: any other argv, handed to
    'CLI.execCommandOrSeedWithRewrites' (@config@, @run tree@, @query plan@,
    ...), which is how the boot graph is reviewed on a laptop.

No argument without @SALMON_INIT_FD@ prints a usage line and exits 1: the
supervisor is entered by being exec'd by @salmon-init@, not by accident in a
shell. 'superviseRole' is the supervisor itself, for a caller (a test)
that wants it without the dispatch.
-}
module Salmon.Builtin.RoleSupervisor (
    -- * A role
    Role (..),
    defaultRole,
    roleCtlName,
    defaultBootDocument,

    -- * Personalities
    Personality (..),
    personality,
    roleMain,
    roleMainWith,
    roleMainHooked,
    usageText,

    -- * The supervisor
    superviseRole,
    superviseRoleWith,
    consoleByLine,
    standDownOrigin,
    standDownProducer,
    standDownMessage,
    standDown,
    FullDown (..),
    fullDownBudget,
    fullDownMarginMs,
    defaultShutdownDeadlineMs,
    readDeadline,
    installStandDown,
    serveCommand,
    Boot (..),
    readBoot,
    bootLines,
    bootMessage,
    bootOrigin,
    bootLabel,

    -- * The client
    CtlTarget (..),
    ctlTarget,
    ctlLine,
    ctlMain,
    ctlServe,
    ctlServeWith,
    ctlInit,
    reportFailed,
) where

import Control.Concurrent.MVar (newEmptyMVar, takeMVar, tryPutMVar)
import Control.Concurrent.STM (atomically, writeTChan)
import Control.Exception (IOException, SomeException, bracket, try)
import Control.Monad (unless, void, when)
import Data.Aeson (Value (..), eitherDecode, eitherDecodeStrict)
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Char8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Char (isDigit)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info, renderFailure)
import Options.Generic (ParseRecord, getRecord)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getArgs, getProgName, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (BufferMode (LineBuffering), Handle, hFlush, hPutStr, hPutStrLn, hSetBuffering, stderr, stdout)
import System.Posix.Process (exitImmediately)
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigTERM)

import Data.Aeson (FromJSON, ToJSON)
import qualified Salmon.Actions.Follow as Follow
import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Actions.UpDown as UpDown
import qualified Salmon.Builtin.CommandLine as CLI
import qualified Salmon.Builtin.Console as Console
import Salmon.Builtin.Extension (Extension, Track')
import qualified Salmon.Builtin.Nodes.SalmonInit as SalmonInit
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import Salmon.Op.Configure (Configure)
import Salmon.Op.Rewrite (Rewrite)
import Salmon.Reporter (Reporter)

-------------------------------------------------------------------------------
-- a role

{- | What a role binary says about itself. Everything has a default
('defaultRole') but the name.
-}
data Role = Role
    { roleName :: !String
    -- ^ the binary's name; the client is @\<name\>ctl@
    , roleBootDocument :: !FilePath
    -- ^ the pull-mode document the supervisor boots from ('defaultBootDocument')
    , roleStaticSeeds :: ![Follow.Entry]
    -- ^ the seeds compiled into the role, declared when there is no usable
    -- boot document (missing, unreadable or unparsable)
    , roleListen :: !FilePath
    -- ^ the supervisor's serve-language socket, @\/run\/\<name\>\/serve.sock@
    , roleServeArgs :: ![String]
    -- ^ more @run serve@ flags (@--http PATH@, @--follow REGISTRY --label L
    -- --follow-cache DIR@, @--status-sink PATH@, ...); @--once@ is refused
    , roleInitControl :: !FilePath
    -- ^ PID 1's control socket, where the client sends @reboot@\/@poweroff@\/@halt@
    , roleDownAtShutdown :: !(Maybe FullDown)
    -- ^ off ('Nothing', the default): a shutdown lets go of the services
    -- alone and every one-shot effect stays for the next boot. @Just b@: a
    -- shutdown is a full down ('Serve.ShutdownFullDown'): every seed
    -- retired and every node's @down@ run, dependants first, the services
    -- let go as the pass reaches them, the pass cut off at the budget
    -- @b@ gives ('fullDownBudget'). Nodes marked
    -- "Salmon.Op.KeptAtShutdown" (every builtin whose @down@ destroys
    -- data) and what they stand on are left.
    }
    deriving (Show, Eq)

-- | The full down's budget ('roleDownAtShutdown').
data FullDown
    = -- | PID 1's @shutdown_deadline@ (told in 'P.deadlineEnv') less
      -- 'fullDownMarginMs': what to pick.
      WithinDeadline
    | -- | this many seconds, whatever the deadline: the override. Keep it
      -- under @shutdown_deadline@, or PID 1 kills the supervisor first.
      FullDownFor !Int
    deriving (Show, Eq)

-- | @\/etc\/salmon-init.json@: the supervisor's seed, as the spec names it.
defaultBootDocument :: FilePath
defaultBootDocument = "/etc/salmon-init.json"

-- | A role named so, everything else as the spec says.
defaultRole :: String -> Role
defaultRole name =
    Role
        { roleName = name
        , roleBootDocument = defaultBootDocument
        , roleStaticSeeds = []
        , roleListen = "/run/" <> name <> "/serve.sock"
        , roleServeArgs = []
        , roleInitControl = SalmonInit.controlPath
        , roleDownAtShutdown = Nothing
        }

-- | @\<name\>ctl@.
roleCtlName :: Role -> String
roleCtlName role = role.roleName <> "ctl"

-------------------------------------------------------------------------------
-- personalities

data Personality
    = -- | no argument, under @salmon-init@
      Supervisor
    | -- | @\<role\>ctl ARGS@ or @\<role\> ctl ARGS@: the arguments after
      Ctl ![String]
    | -- | @\<role\> serve-check NONCE@: whether this binary could take the
      -- place of the supervisor that runs it so (@--follow-switch@ among
      -- 'roleServeArgs', "Salmon.Actions.Follow.Switch")
      SelfCheck !String
    | -- | anything else: the ordinary command line
      Cli
    | -- | no argument and no @SALMON_INIT_FD@
      NotUnderInit
    deriving (Show, Eq)

{- | Which personality an invocation is, from the program's name, its
arguments, and whether PID 1's channel is in the environment.
-}
personality :: Role -> String -> [String] -> Bool -> Personality
personality role prog args underInit
    | takeFileName prog == roleCtlName role = Ctl args
    | ("ctl" : rest) <- args = Ctl rest
    | ["serve-check", nonce] <- args = SelfCheck nonce
    | null args && underInit = Supervisor
    | null args = NotUnderInit
    | otherwise = Cli

-- | What 'NotUnderInit' and a bare @ctl@ print.
usageText :: Role -> String
usageText role =
    unlines
        [ "usage: " <> n <> " config|query|run ..."
        , "         the ordinary salmon command line"
        , "       " <> n <> " ctl COMMAND [ARGS...]   (or " <> roleCtlName role <> " COMMAND [ARGS...])"
        , "         reboot, poweroff, halt: sent to salmon-init at " <> role.roleInitControl
        , "         anything else: one serve command, sent to the supervisor at " <> role.roleListen
        , "       " <> n
        , "         (no argument) the role supervisor: run by salmon-init only (SALMON_INIT_FD is not set)"
        ]
  where
    n = role.roleName

{- | The whole of a role's @main@: 'roleMainWith' with
'Serve.reportText' and no rewrite.
-}
roleMain ::
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    Role ->
    Reporter (UpDown.Report Extension) ->
    Configure IO seed directive ->
    (SalmonInit.Client -> Track' directive) ->
    IO ()
roleMain role r = roleMainWith role Serve.reportText r []

{- | Dispatch on 'personality'. The program is given this process's PID 1
client ('SalmonInit.newSystemClient', made once here and opened on first
use), so its 'SalmonInit.service' nodes share one connection. As the
supervisor, the channel is opened at once (one @query@), so that it is
taken from the environment before any child could inherit it.
-}
roleMainWith ::
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    Role ->
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    [Rewrite Extension] ->
    Configure IO seed directive ->
    (SalmonInit.Client -> Track' directive) ->
    IO ()
roleMainWith = roleMainHooked id

{- | 'roleMainWith' for a role that changes how the supervisor's loop runs:
what it gets is what every role's supervisor has.
-}
roleMainHooked ::
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    (CLI.ServeHooks -> CLI.ServeHooks) ->
    Role ->
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    [Rewrite Extension] ->
    Configure IO seed directive ->
    (SalmonInit.Client -> Track' directive) ->
    IO ()
roleMainHooked change role serveR r rewrites configure mkProgram = do
    -- before argv is read, and once for every personality: UTF-8 whatever
    -- the locale ("Salmon.Builtin.Console")
    Console.setupConsole
    prog <- getProgName
    args <- getArgs
    underInit <- isJust <$> lookupEnv P.channelEnv
    case personality role prog args underInit of
        Ctl ws -> ctlMain role ws >>= exitWith
        NotUnderInit -> do
            hPutStr stderr (usageText role)
            exitWith (ExitFailure 1)
        Cli -> do
            client <- SalmonInit.newSystemClient
            cmd <- getRecord (Text.pack role.roleName)
            CLI.execCommandOrSeedWithRewrites serveR r rewrites configure (mkProgram client) cmd
        SelfCheck nonce -> do
            client <- SalmonInit.newSystemClient
            cmd <- serveCommandOrExit role
            CLI.execCommandOrSeedHooked (change CLI.defaultServeHooks) serveR r rewrites configure (mkProgram client) (CLI.Run (CLI.RunServeCheck (Text.pack nonce) cmd))
        Supervisor -> do
            -- before the channel is taken: another binary chosen by a
            -- document ("Salmon.Actions.Follow.Switch") takes it instead
            _ <- serveCommandOrExit role >>= CLI.launchChosen
            client <- SalmonInit.newSystemClient
            reached <- try @SomeException (SalmonInit.request client (P.OpQuery Nothing))
            say role $ case reached of
                Left e -> "PID 1's channel did not answer: " <> Text.pack (show e)
                Right (P.AnswerSlots slots) -> "PID 1's channel answers, " <> tshow (length slots) <> " slot(s)"
                Right a -> "PID 1's channel answers: " <> tshow a
            asked <- installStandDown
            superviseRoleHooked change [standDownProducer role asked] role serveR r rewrites configure (mkProgram client)

-------------------------------------------------------------------------------
-- the supervisor

{- | The supervisor: the boot document's seeds as one batch, then @run
serve@ over the role's socket, never reading standard input and refusing
@quit@. Returns only if the loop could not start (a socket already served,
a bad flag), which @salmon-init@ answers by restarting it on its backoff.
-}
superviseRole ::
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    Role ->
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    [Rewrite Extension] ->
    Configure IO seed directive ->
    Track' directive ->
    IO ()
superviseRole = superviseRoleWith []

{- | 'superviseRole' with more producers beside the sockets: as the
supervisor, 'roleMainWith' passes 'standDownProducer', which ends the loop
when @salmon-init@ asks for a shutdown. Returns once the loop has ended.
-}
superviseRoleWith ::
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    [Serve.Producer] ->
    Role ->
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    [Rewrite Extension] ->
    Configure IO seed directive ->
    Track' directive ->
    IO ()
superviseRoleWith = superviseRoleHooked id

superviseRoleHooked ::
    (ToJSON directive, FromJSON directive, ParseRecord seed) =>
    (CLI.ServeHooks -> CLI.ServeHooks) ->
    [Serve.Producer] ->
    Role ->
    Reporter Serve.Report ->
    Reporter (UpDown.Report Extension) ->
    [Rewrite Extension] ->
    Configure IO seed directive ->
    Track' directive ->
    IO ()
superviseRoleHooked change producers role serveR r rewrites configure program = do
    mapM_ consoleByLine [stdout, stderr]
    -- the console is not this process's to read, and no child may inherit it
    CLI.stdinOnDevNull
    cmd <- serveCommandOrExit role
    createDirectoryIfMissing True (takeDirectory role.roleListen)
    boot <-
        if following cmd
            then pure BootFollowing
            else readBoot role
    say role (bootMessage role boot)
    CLI.execCommandOrSeedHooked
        ( change CLI.ServeHooks
            { CLI.hookFirstLines = bootLines boot
            , CLI.hookEnding = Just Serve.QuitRefused
            , CLI.hookReadStdin = False
            , CLI.hookProducers = producers
            , CLI.hookDocument = Nothing
            , -- the channel this process took from its environment cannot be
              -- handed to another program: PID 1 gives a new one to the
              -- supervisor it starts next. At once, and not by ending the
              -- loop, which would stop every service first.
              CLI.hookStartOver = Just (exitImmediately ExitSuccess)
            , CLI.hookCheckArgs = Just (\nonce -> ["serve-check", nonce])
            , CLI.hookHangupFetches = True
            , CLI.hookCertificates = Nothing
            , CLI.hookVerifier = id
            , CLI.hookMachine = Nothing
            }
        )
        serveR
        r
        rewrites
        configure
        program
        (CLI.Run cmd)
  where
    following = \case
        CLI.RunServe _ _ _ _ (Just _) _ _ _ _ _ _ _ _ _ _ _ _ _ -> True
        _ -> False

{- | Every line written to this handle is one @write@. The console is
@salmon-init@'s too, and a Haskell @stderr@ is unbuffered: one @write@ for
each character, so a line of PID 1's lands in the middle of the supervisor's.
-}
consoleByLine :: Handle -> IO ()
consoleByLine h = hSetBuffering h LineBuffering

{- | The origin a stand-down is handled under (what @history@ and a
socket client's attribution say).
-}
standDownOrigin :: Serve.Origin
standDownOrigin = Serve.Origin "salmon-init"

{- | The ordered shutdown's supervisor half (@specs\/salmon-as-init.md@,
milestone 6). @salmon-init@, asked to shut down, sends the supervisor
@SIGTERM@ (its process alone) and waits for it to exit, up to its
@shutdown_deadline@, before it signals everyone else. This producer waits
for that (the action given: 'installStandDown''s), says so on the console,
and pushes 'Serve.Shutdown': the loop finishes the command in hand, lets
go of every service it holds, dependants first, and ends, and the
supervisor exits. Nothing else is torn down: the files, databases and
other one-shot effects stay for the next boot, unless the role opted into
a full down ('roleDownAtShutdown', then 'Serve.ShutdownFullDown' is pushed
instead). The deadline is PID 1's alone; a stand-down that outruns it is
cut short by everyone's @SIGTERM@ (the second one, which ends this process
as by default, whatever the loop is doing).
-}
standDownProducer :: Role -> IO () -> Serve.Producer
standDownProducer role waitForIt = Serve.Producer $ \inbox -> do
    waitForIt
    told <- readDeadline <$> lookupEnv P.deadlineEnv
    let (msg, line) = standDown role told
    say role msg
    atomically (writeTChan inbox line)

{- | What a stand-down says and pushes, given PID 1's @shutdown_deadline@
in milliseconds as the supervisor was told it ('P.deadlineEnv'; 'Nothing'
when it was not: an older @salmon-init@, or no PID 1).
-}
standDown :: Role -> Maybe Int -> (Text, Serve.Line)
standDown role told =
    ( standDownMessage role told
    , case role.roleDownAtShutdown of
        Nothing -> Serve.Shutdown standDownOrigin
        Just full -> Serve.ShutdownFullDown standDownOrigin (fullDownBudget told full)
    )

{- | The console line a stand-down starts with. With
'roleDownAtShutdown' it says the full down, its budget, and where the
budget came from.
-}
standDownMessage :: Role -> Maybe Int -> Text
standDownMessage role told = case role.roleDownAtShutdown of
    Nothing -> "asked to stand down: letting go of every service, dependants first"
    Just full
        | budget <= 0 ->
            "asked to stand down: the full down has no time (" <> tshow budget <> "s" <> whence <> "), letting go of every service, dependants first"
        | otherwise ->
            "asked to stand down: taking every effect down, dependants first, for at most "
                <> tshow budget
                <> "s"
                <> whence
                <> ", then letting go of every service still held"
      where
        budget = fullDownBudget told full
        deadline = fromMaybe defaultShutdownDeadlineMs told
        whence = case full of
            FullDownFor _ -> ", as the role says"
            WithinDeadline ->
                (if isJust told then ": PID 1's shutdown_deadline " else ": PID 1 did not say its shutdown_deadline, assuming ")
                    <> showMs deadline
                    <> " less "
                    <> showMs (fullDownMarginMs deadline)
        showMs ms
            | ms `mod` 1000 == 0 = tshow (ms `div` 1000) <> "s"
            | otherwise = tshow ms <> "ms"

{- | How long the full down at shutdown may run, in whole seconds (rounded
down), given PID 1's @shutdown_deadline@ in milliseconds if it said it.
'FullDownFor' is its own number. 'WithinDeadline' is the deadline (or
'defaultShutdownDeadlineMs', @salmon-init@'s compiled-in one, when it did
not say) less 'fullDownMarginMs': 20 s of the default 30 s.
-}
fullDownBudget :: Maybe Int -> FullDown -> Int
fullDownBudget _ (FullDownFor n) = n
fullDownBudget told WithinDeadline =
    let deadline = max 0 (fromMaybe defaultShutdownDeadlineMs told)
     in (deadline - fullDownMarginMs deadline) `div` 1000

{- | What 'WithinDeadline' keeps of PID 1's deadline after the pass: 10 s,
or half the deadline when that is shorter. Once the pass is cut off the
loop still lets go of every service it did not reach (a blocked one, one
the budget stopped short of), a wave at a time, and a 'SalmonInit.service'
stop is @SIGTERM@, a five-second grace (@Daemon.defaultStop@), then
@SIGKILL@: ten seconds is two such waves at the default grace, plus the
supervisor's own exit, before PID 1 signals everyone. Past the deadline
PID 1's @SIGTERM@ to everyone still ends it (the hard bound).
-}
fullDownMarginMs :: Int -> Int
fullDownMarginMs deadline = min 10000 (deadline `div` 2)

-- | @salmon-init@'s compiled-in @shutdown_deadline@ (@SHUTDOWN_DEADLINE@), 30 s.
defaultShutdownDeadlineMs :: Int
defaultShutdownDeadlineMs = 30000

-- | 'P.deadlineEnv''s value: whole milliseconds, else 'Nothing'.
readDeadline :: Maybe String -> Maybe Int
readDeadline (Just digits)
    | not (null digits), all isDigit digits, length digits <= 15 = Just (read digits)
readDeadline _ = Nothing

{- | Catch the first @SIGTERM@ (a second one is the default: the process
ends at once, which is what @salmon-init@'s own @SIGTERM@ to everyone,
after its deadline, should do). The action returned blocks until it came.
Only the supervisor personality installs it; a test running
'superviseRole' in-process keeps its own @SIGTERM@.
-}
installStandDown :: IO (IO ())
installStandDown = do
    asked <- newEmptyMVar
    _ <- installHandler sigTERM (CatchOnce (void (tryPutMVar asked ()))) Nothing
    pure (takeMVar asked)

{- | @run serve --listen SOCKET@ and the role's own flags, parsed by the
very parser @run serve@ uses (so every default is the command line's).
'Left' for flags that do not parse, and for @--once@, which would end the
supervisor after one pass.
-}
serveCommand :: Role -> Either String CLI.RunCommand
serveCommand role =
    case execParserPure defaultPrefs (info CLI.runCommandParser mempty) argv of
        Success cmd@(CLI.RunServe _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ once _ _)
            | once -> Left "--once in the role's serve flags: a supervisor does not end after one pass"
            | otherwise -> Right cmd
        Success _ -> Left "the role's serve flags did not parse as `run serve`"
        Failure f -> Left (fst (renderFailure f role.roleName))
        CompletionInvoked _ -> Left "the role's serve flags asked for completion"
  where
    argv = ["serve", "--listen", role.roleListen] <> role.roleServeArgs

serveCommandOrExit :: Role -> IO CLI.RunCommand
serveCommandOrExit role = case serveCommand role of
    Left err -> do
        say role ("cannot start: " <> Text.pack err)
        exitWith (ExitFailure 2)
    Right c -> pure c

-- | Where the supervisor's seeds came from.
data Boot
    = -- | the boot document, read and parsed
      BootDocument !Follow.Document
    | -- | no boot document: the role's compiled-in seeds
      BootStatic ![Follow.Entry]
    | -- | a boot document that cannot be read or parsed (why), and the
      -- role's compiled-in seeds, declared in its place
      BootBroken !Text ![Follow.Entry]
    | -- | @--follow@: the follower declares the seeds, the document is not read
      BootFollowing
    deriving (Show, Eq)

-- | Read the boot document; never throws.
readBoot :: Role -> IO Boot
readBoot role = do
    there <- doesFileExist role.roleBootDocument
    if not there
        then pure (BootStatic role.roleStaticSeeds)
        else do
            bytes <- try @IOException (ByteString.readFile role.roleBootDocument)
            pure $ case bytes of
                Left e -> broken (Text.pack (show e))
                Right bs -> either (broken . Text.pack) BootDocument (eitherDecodeStrict bs)
  where
    broken why = BootBroken why role.roleStaticSeeds

-- | The 'Serve.Origin' boot declarations are made under.
bootOrigin :: Serve.Origin
bootOrigin = Serve.Origin "boot"

-- | The label a boot document's inline directives are declared under.
bootLabel :: Follow.Label
bootLabel = either (error . Text.unpack) id (Follow.mkLabel "boot")

{- | The lines the loop reads first: the seeds as one 'Serve.Batch' (every
declaration, then one convergence pass), or nothing.
-}
bootLines :: Boot -> [Serve.Line]
bootLines = \case
    BootDocument doc -> batch doc.docSeeds
    BootStatic entries -> batch entries
    BootBroken _ entries -> batch entries
    BootFollowing -> []
  where
    batch [] = []
    batch entries = [Serve.Batch [(bootOrigin, Follow.entryCommand Serve.Add bootLabel e) | e <- entries]]

-- | One console line saying what the supervisor boots from.
bootMessage :: Role -> Boot -> Text
bootMessage role = \case
    BootDocument doc -> "booting from " <> path <> " (id " <> doc.docId <> ", " <> tshow (length doc.docSeeds) <> " seed(s))"
    BootStatic [] -> "no " <> path <> " and no compiled-in seed: serving an empty world"
    BootStatic es -> "no " <> path <> ": booting from " <> tshow (length es) <> " compiled-in seed(s)"
    BootBroken err [] -> "boot document " <> path <> " is broken (" <> err <> "); no compiled-in seed either: serving an empty world (fix it, then restart the supervisor)"
    BootBroken err es -> "boot document " <> path <> " is broken (" <> err <> "); booting from " <> tshow (length es) <> " compiled-in seed(s) instead (fix it, then restart the supervisor)"
    BootFollowing -> "following a registry: seeds come from it (or its cache), not from " <> path
  where
    path = Text.pack role.roleBootDocument

say :: Role -> Text -> IO ()
say role t = hPutStrLn stderr (role.roleName <> ": " <> Text.unpack t)

tshow :: (Show a) => a -> Text
tshow = Text.pack . show

-------------------------------------------------------------------------------
-- the client

-- | Where a client command goes.
data CtlTarget
    = ToInit !P.Shutdown
    | ToServe !String
    | CtlUsage
    deriving (Show, Eq)

-- | @reboot@\/@poweroff@\/@halt@ (alone) to PID 1, nothing to usage, the rest to the loop.
ctlTarget :: [String] -> CtlTarget
ctlTarget = \case
    [] -> CtlUsage
    ["reboot"] -> ToInit P.Reboot
    ["poweroff"] -> ToInit P.PowerOff
    ["halt"] -> ToInit P.Halt
    ws -> ToServe (ctlLine ws)

{- | The arguments as one line of the serve language, each quoted so the
loop's tokenizer reads back exactly these words.
-}
ctlLine :: [String] -> String
ctlLine = unwords . map Serve.quoteArg

-- | Run a client command; the exit code says whether it went through.
ctlMain :: Role -> [String] -> IO ExitCode
ctlMain role ws = case ctlTarget ws of
    CtlUsage -> do
        hPutStr stderr (usageText role)
        pure (ExitFailure 2)
    ToInit s -> verdict <$> ctlInit role.roleInitControl s
    ToServe line -> verdict <$> ctlServe role.roleListen line
  where
    verdict ok = if ok then ExitSuccess else ExitFailure 1

{- | Send one serve line to the socket and print every report line it gets
back, until the loop has handled it and hangs up. 'False' when the socket
cannot be reached or a report says the command failed ('reportFailed').
-}
ctlServe :: FilePath -> String -> IO Bool
ctlServe = ctlServeWith (\l -> ByteString.hPut stdout (l <> "\n") >> hFlush stdout)

{- | 'ctlServe', handing each report line (its bytes, no newline) to the
function instead of printing it. The line sent is UTF-8.
-}
ctlServeWith :: (ByteString.ByteString -> IO ()) -> FilePath -> String -> IO Bool
ctlServeWith out path line = do
    outcome <- try @IOException $
        bracket (Socket.socket Socket.AF_UNIX Socket.Stream Socket.defaultProtocol) Socket.close $ \sock -> do
            Socket.connect sock (Socket.SockAddrUnix path)
            SocketBS.sendAll sock (Text.encodeUtf8 (Text.pack (line <> "\n")))
            Socket.shutdown sock Socket.ShutdownSend
            failed <- newIORef False
            let emit l = do
                    out l
                    when (reportFailed l) (modifyIORef' failed (const True))
                loop pending = do
                    chunk <- SocketBS.recv sock 65536
                    if ByteString.null chunk
                        then unless (ByteString.null pending) (emit pending)
                        else do
                            let parts = Char8.split '\n' (pending <> chunk)
                            mapM_ emit (init parts)
                            loop (last parts)
            loop ByteString.empty
            not <$> readIORef failed
    case outcome of
        Left e -> do
            hPutStrLn stderr ("cannot reach the supervisor at " <> path <> ": " <> show e)
            pure False
        Right ok -> pure ok

{- | Whether one report line (JSON) says the command did not go through: a
command, seed, directive or load the loop refused, or a convergence pass
that stopped on a failure.
-}
reportFailed :: ByteString.ByteString -> Bool
reportFailed bytes = case eitherDecode (ByteString.fromStrict bytes) of
    Right (Object o) -> case (KeyMap.lookup "stream" o, KeyMap.lookup "kind" o) of
        (Just (String "serve"), Just (String k))
            | k `elem` ["bad-command", "bad-seed", "bad-directive", "bad-load"] -> True
            | k == "converge-stop" -> KeyMap.lookup "ok" o == Just (Bool False)
        _ -> False
    _ -> False

-- | Ask PID 1 to reboot, power off or halt, on its control socket.
ctlInit :: FilePath -> P.Shutdown -> IO Bool
ctlInit path s = do
    outcome <- try @SomeException $
        bracket (SalmonInit.newClient (SalmonInit.connectControl path)) SalmonInit.closeClient $ \c ->
            SalmonInit.request c (P.OpShutdown s)
    case outcome of
        Right P.AnswerShuttingDown -> do
            putStrLn ("salmon-init: shutting down (" <> show s <> ")")
            pure True
        Right a -> do
            hPutStrLn stderr ("salmon-init answered: " <> show a)
            pure False
        Left e -> do
            hPutStrLn stderr ("cannot reach salmon-init at " <> path <> ": " <> show e)
            pure False
