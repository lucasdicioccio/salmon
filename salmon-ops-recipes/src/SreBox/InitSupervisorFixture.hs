{-# LANGUAGE LambdaCase #-}

{- | The supervisor that "Test.InitReattachVmSpec" boots under a real
@salmon-init@ PID 1 (@specs\/salmon-as-init.md@, Milestone 2's VM test:
"kill the supervisor, services survive, the new one re-attaches").

A hardcoded service list ('fixtureServices': one 'SalmonInit.service' node,
'sleeperSlot', a long @sleep@) kept by "Salmon.Actions.Upkeep", the
supervisor's tending loop, through the channel PID 1 hands its supervisor
slot on fd 3 ('SalmonInit.newSystemClient'). Each of the node's reports is
one line on stdout ('renderReport'), which is the guest's console: the test
reads them off the serial port ('parseReportLine').

The binary is @salmon-init-supervisor-fixture@ (@fixtures\/@); it is built
statically against musl by @salmon-guest-fixtures config build --static@
(it is one of 'SreBox.GuestFixtures.defaultTargets'), since the guest has no
libc. Given any argument (e.g. @--help@, as "Test.QemuSmokeSpec" runs every
built fixture) it prints its usage and exits 1 without starting.
-}
module SreBox.InitSupervisorFixture (
    sleeperSlot,
    sleeperArgv,
    fixtureServices,
    runFixture,
    reportPrefix,
    renderReport,
    ReportKind (..),
    parseReportLine,
) where

import Control.Concurrent (threadDelay)
import Control.Monad (forever)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import Text.Read (readMaybe)

import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Extension (..), Op, evalDeps)
import Salmon.Builtin.Nodes.SalmonInit (Client, Report (..), defaultService, newSystemClient, service)
import qualified Salmon.Builtin.Nodes.SalmonInit.Protocol as P
import qualified Salmon.Op.Dag as Dag
import Salmon.Op.Status (Direction (TurnUp))
import Salmon.Reporter (Reporter, ReporterM (..), silent)

-- | The one service of the hardcoded list.
sleeperSlot :: P.Slot
sleeperSlot = "sleeper"

{- | A day of @sleep@, through the guest's static busybox (the guest has no
@\/bin\/sleep@ of its own).
-}
sleeperArgv :: [Text]
sleeperArgv = ["/bin/busybox", "sleep", "86400"]

-- | The hardcoded service list: one 'SalmonInit.service' node.
fixtureServices :: Reporter Report -> Client -> Op
fixtureServices r c = service r c (defaultService (P.spawn sleeperSlot sleeperArgv))

{- | The whole supervisor: the PID 1 channel, the services, and Upkeep
tending them for ever (every node turned up, as @run serve@'s idle loop
does). Never returns.
-}
runFixture :: IO ()
runFixture = do
    hSetBuffering stdout LineBuffering
    Text.putStrLn (reportPrefix <> "starting")
    client <- newSystemClient
    let r = ReporterM (Text.putStrLn . renderReport)
        dag = Dag.foldDag Dag.sameRepresentative (evalDeps (fixtureServices r client))
    Upkeep.withUpkeep silent (const (Just (Upkeep.Tend TurnUp Upkeep.Unsettled))) dag $ \_ ->
        forever (threadDelay 3600000000)

-- | Every line the fixture prints starts with it.
reportPrefix :: Text
reportPrefix = "salmon-init-supervisor-fixture: "

-- | What a report line says happened to a slot's process.
data ReportKind
    = KSpawned
    | KAttached
    | KStarted
    | KExited
    deriving (Eq, Ord, Show, Enum, Bounded)

kindWord :: ReportKind -> Text
kindWord = \case
    KSpawned -> "spawned"
    KAttached -> "attached"
    KStarted -> "started"
    KExited -> "exited"

{- | One line, no newline: @PREFIX KIND SLOT pid=N [status]@ for the four
reports that name a process, @PREFIX REPORT@ (its 'show') for the rest.
-}
renderReport :: Report -> Text
renderReport = \case
    Spawned s p -> line KSpawned s p ""
    Attached s p -> line KAttached s p ""
    Started s p -> line KStarted s p ""
    Exited s p st -> line KExited s p (" " <> showStatus st)
    other -> reportPrefix <> oneLine (Text.pack (show other))
  where
    line k s p rest = reportPrefix <> Text.unwords [kindWord k, s, "pid=" <> Text.pack (show p)] <> rest
    showStatus = \case
        P.Exited c -> "status=exited:" <> Text.pack (show c)
        P.Signaled n -> "status=signaled:" <> Text.pack (show n)
        P.WaitStatus w -> "status=raw:" <> Text.pack (show w)
    oneLine = Text.map (\ch -> if ch == '\n' || ch == '\r' then ' ' else ch)

{- | The kind, slot and pid of a 'renderReport' line naming a process, found
anywhere in a console line (the console may put other bytes before it).
-}
parseReportLine :: Text -> Maybe (ReportKind, P.Slot, Int)
parseReportLine raw = case Text.breakOn reportPrefix raw of
    (_, rest) | Text.null rest -> Nothing
    (_, rest) -> case Text.words (Text.drop (Text.length reportPrefix) rest) of
        (w : s : pidWord : _)
            | Just k <- lookup w [(kindWord k', k') | k' <- [minBound .. maxBound]]
            , Just digits <- Text.stripPrefix "pid=" pidWord
            , Just p <- readMaybe (Text.unpack digits) ->
                Just (k, s, p)
        _ -> Nothing
