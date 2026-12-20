{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | The opt-in full down at shutdown (feature @1c84a950@, a follow-up of
the ordered shutdown, "Test.OrderedShutdownSpec"): a role with
'RoleSupervisor.roleDownAtShutdown' pushes 'Serve.ShutdownFullDown'
instead of 'Serve.Shutdown', and the serve loop runs every node's @down@,
dependants first, letting a held service go when the pass reaches it,
within a budget.

Layer 0: the role's default is off; what 'RoleSupervisor.standDownProducer'
pushes and says, with and without the flag.

Layer 1: a serve loop in-process over @cfg@ (one-shot) <- @svc@ (held) <-
@db@ (one-shot whose @down@ needs @svc@ running), fed
'Serve.ShutdownFullDown': @db@ comes down while @svc@ still runs, @svc@
is let go before @cfg@'s @down@, and the loop ends; a failing @down@ of
@db@ blocks @cfg@ (containment) while @svc@ is still let go after the
pass; a hung @down@ is cut off at the budget and @svc@ is still let go;
a budget of @0@ runs no @down@ at all. And a role supervisor with the flag
removes its file at the stand-down, one without it keeps it.

No PID 1 and no signal here: that half is "Test.OrderedShutdownSpec" and
@rs\/salmon-init@'s tests.
-}
module Test.FullDownShutdownSpec (tests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, newTChanIO, readTChan, writeTChan)
import Control.Exception (bracket, onException)
import Control.Monad (forever, when)
import Data.Aeson (FromJSON, ToJSON)
import Data.Functor.Contravariant (contramap)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (elemIndex)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Options.Generic (ParseRecord)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)

import qualified Salmon.Actions.Serve as Serve
import qualified Salmon.Actions.Upkeep as Upkeep
import Salmon.Builtin.Extension (Op, Track', deps, down, managed, op, ref, up)
import qualified Salmon.Builtin.Nodes.Filesystem as FS
import Salmon.Builtin.RoleSupervisor (Role (..), defaultRole, standDownMessage, standDownOrigin, standDownProducer, superviseRoleWith)
import Salmon.Op.Configure (Configure (..))
import Salmon.Op.Ref (mkRef)
import Salmon.Op.Track (Track (..))
import qualified Salmon.Op.Window as Window
import Salmon.Reporter (silent)
import Test.Harness (capture, withSocketDir, withTempDir)

tests :: TestTree
tests =
    testGroup
        "full down at shutdown: roleDownAtShutdown and Serve.ShutdownFullDown (Layer 0 + Layer 1)"
        [ testGroup
            "Layer 0: the flag"
            [ testCase "off by default: the producer pushes Shutdown and says what it said before" defaultIsOff
            , testCase "on: the producer pushes ShutdownFullDown with the budget and says so" flagOn
            ]
        , testGroup
            "Layer 1: the serve loop"
            [ testCase "dependants first: db down while svc runs, svc let go before cfg's down" fullDownInOrder
            , testCase "a failed down blocks what it stands on; the service is still let go" fullDownContained
            , testCase "a hung down is cut off at the budget; the service is still let go" fullDownBudget
            , testCase "a budget of 0 runs no down: the plain stand-down" fullDownZero
            ]
        , testGroup
            "Layer 1: the role supervisor"
            [ testCase "with the flag the stand-down removes the file, without it the file stays" supervisorFullDown
            ]
        ]

-------------------------------------------------------------------------------
-- Layer 0

pushed :: Role -> IO Serve.Line
pushed role = do
    inbox <- newTChanIO
    Serve.produceInto (standDownProducer role (pure ())) inbox
    atomically (readTChan inbox)

defaultIsOff :: Assertion
defaultIsOff = do
    let role = defaultRole "full-down-test"
    assertEqual "off by default" Nothing role.roleDownAtShutdown
    -- pinned: the line PolicyBoot's standDownOrder looks for
    assertEqual "the console line is unchanged" "asked to stand down: letting go of every service, dependants first" (standDownMessage role)
    line <- pushed role
    assertEqual "Shutdown, as before" (Serve.Shutdown standDownOrigin) line

flagOn :: Assertion
flagOn = do
    let role = (defaultRole "full-down-test"){roleDownAtShutdown = Just 12}
    line <- pushed role
    assertEqual "a full down with its budget" (Serve.ShutdownFullDown standDownOrigin 12) line
    let msg = standDownMessage role
    assertBool ("says the budget: " <> show msg) ("12s" `Text.isInfixOf` msg && "every effect down" `Text.isInfixOf` msg)
    assertBool "a zero budget says it has no time" ("no time" `Text.isInfixOf` standDownMessage role{roleDownAtShutdown = Just 0})

-------------------------------------------------------------------------------
-- Layer 1: cfg <- svc (held) <- db

newtype Spec = Spec {specRoot :: FilePath}
    deriving (Show, Eq, Generic)

instance FromJSON Spec
instance ToJSON Spec

type Journal = IORef [Text]

say :: Journal -> Text -> IO ()
say j t = atomicModifyIORef' j (\ls -> (ls <> [t], ()))

-- | How @db@'s @down@ behaves.
data DbDown = DbDownOk | DbDownFails | DbDownHangs

{- | A held effect: starts, holds until cancelled, takes 100 ms to stop.
While it runs @running@ says so.
-}
held :: Journal -> IORef Bool -> Text -> [Op] -> Op
held j running name below =
    op name (deps below) $ \e ->
        e
            { ref = mkRef "full-down-held" name
            , managed = Just $ \_ -> do
                atomicModifyIORef' running (const (True, ()))
                say j ("start " <> name)
                (threadDelay maxBound >> pure ExitSuccess) `onException` do
                    say j ("stopping " <> name)
                    threadDelay 100000
                    atomicModifyIORef' running (const (False, ()))
                    say j ("stopped " <> name)
            , up = ioError (userError "a held node is not brought up by a pass")
            }

-- | A one-shot effect journaling its @up@ and @down@.
oneShot :: Journal -> Text -> IO () -> [Op] -> Op
oneShot j name downAction below =
    op name (deps below) $ \e ->
        e
            { ref = mkRef "full-down-oneshot" name
            , up = say j ("up " <> name)
            , down = say j ("down " <> name) >> downAction
            }

chain :: Journal -> IORef Bool -> DbDown -> Track' Spec
chain j running dbDown = Track $ \_ ->
    let cfg = oneShot j "cfg" (pure ()) []
        svc = held j running "svc" [cfg]
        dbAction = case dbDown of
            DbDownOk -> do
                alive <- readIORef running
                say j (if alive then "db saw svc running" else "db saw svc gone")
            DbDownFails -> ioError (userError "db down failed")
            DbDownHangs -> threadDelay 60000000 `onException` say j "db down interrupted"
        db = oneShot j "db" dbAction [svc]
     in op "root" (deps [db]) id

feeding :: IO (Serve.Line -> IO (), Serve.Producer)
feeding = do
    chan <- newTChanIO
    pure (atomically . writeTChan chan, Serve.Producer (\inbox -> forever (atomically (readTChan chan >>= writeTChan inbox))))

{- | Up the chain, wait for @svc@ to run, push the given shutdown, wait for
the loop to end (at most @endWithin@ seconds). The journal and reports.
-}
runShutdown :: DbDown -> Serve.Line -> Int -> IO ([Text], [Serve.Report])
runShutdown dbDown shutdown endWithin = withTempDir $ \root -> do
    j <- newIORef []
    running <- newIORef False
    (push, producer) <- feeding
    (serveR, reports) <- capture
    done <- newEmptyMVar
    let loop =
            Serve.serveSayingEnding
                Serve.QuitRefused
                Window.noWindows
                silent
                (const (pure ()))
                []
                Nothing
                True
                (contramap Serve.attributed serveR)
                silent
                (\_ -> Right (Spec root))
                (Configure pure)
                (chain j running dbDown)
                Nothing
                [producer]
    bracket (forkIO (loop >>= putMVar done)) killThread $ \_ -> do
        push (Serve.Line (Serve.Origin "test") "up x")
        waitFor "svc held" (elem "start svc" <$> readIORef j)
        push shutdown
        ended <- timeout (endWithin * 1000000) (takeMVar done)
        when (not (isJust ended)) $ assertFailure ("the loop did not end within " <> show endWithin <> "s")
    (,) <$> readIORef j <*> reports

at :: [Text] -> Text -> Int
at ls l = maybe (error ("no " <> show l <> " in " <> show ls)) id (elemIndex l ls)

released :: [Serve.Report] -> Int
released rs = length [() | Serve.Tended (Upkeep.Released _) <- rs]

stops :: [Serve.Report] -> [(Bool, Int)]
stops rs = [(ok, n) | Serve.ConvergeStop ok n <- rs]

fullDownInOrder :: Assertion
fullDownInOrder = do
    (ls, rs) <- runShutdown DbDownOk (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 20) 30
    assertBool ("db's down saw svc running: " <> show ls) ("db saw svc running" `elem` ls)
    assertBool ("db down before svc stops: " <> show ls) (at ls "down db" < at ls "stopping svc")
    assertBool ("svc stopped before cfg's down: " <> show ls) (at ls "stopped svc" < at ls "down cfg")
    assertEqual "svc let go once" 1 (released rs)
    assertBool "every seed retired" (not (null [() | Serve.Cleared _ <- rs]))
    assertEqual ("the last pass came down whole: " <> show (stops rs)) (Just (True, 0)) (lastMay (stops rs))
    assertBool "the loop said it stopped" (not (null [() | Serve.Stopped <- rs]))

fullDownContained :: Assertion
fullDownContained = do
    (ls, rs) <- runShutdown DbDownFails (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 20) 30
    assertBool ("db's down ran: " <> show ls) ("down db" `elem` ls)
    assertBool ("cfg's down is blocked: " <> show ls) ("down cfg" `notElem` ls)
    assertBool ("svc still let go: " <> show ls) ("stopped svc" `elem` ls)
    assertEqual "svc let go once" 1 (released rs)
    assertEqual ("the pass says it failed: " <> show (stops rs)) (Just False) (fst <$> lastMay (stops rs))

fullDownBudget :: Assertion
fullDownBudget = do
    (ls, rs) <- runShutdown DbDownHangs (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 1) 15
    assertBool ("the hung down was interrupted: " <> show ls) ("db down interrupted" `elem` ls)
    assertBool ("cfg's down never ran: " <> show ls) ("down cfg" `notElem` ls)
    assertBool ("svc still let go: " <> show ls) ("stopped svc" `elem` ls)
    assertBool ("svc let go after the interruption: " <> show ls) (at ls "db down interrupted" < at ls "stopping svc")
    assertEqual ("the pass says it did not finish: " <> show (stops rs)) (Just False) (fst <$> lastMay (stops rs))

fullDownZero :: Assertion
fullDownZero = do
    (ls, rs) <- runShutdown DbDownOk (Serve.ShutdownFullDown (Serve.Origin "salmon-init") 0) 30
    assertBool ("no down ran: " <> show ls) (not (any ("down " `Text.isPrefixOf`) ls))
    assertBool ("svc let go: " <> show ls) ("stopped svc" `elem` ls)
    assertBool "nothing retired" (null [() | Serve.Cleared _ <- rs])

lastMay :: [a] -> Maybe a
lastMay [] = Nothing
lastMay xs = Just (last xs)

waitFor :: String -> IO Bool -> IO ()
waitFor what cond = go (1000 :: Int)
  where
    go 0 = assertFailure ("timed out waiting for " <> what)
    go n = cond >>= \ok -> if ok then pure () else threadDelay 20000 >> go (n - 1)

-------------------------------------------------------------------------------
-- the role supervisor

newtype TSeed = TSeed {path :: FilePath}
    deriving (Show, Generic)

instance ParseRecord TSeed

supervisorFullDown :: Assertion
supervisorFullDown = do
    off <- standDownKeeps Nothing
    assertBool "without the flag the file stays" off
    on <- standDownKeeps (Just 10)
    assertBool "with the flag the file is removed" (not on)
  where
    standDownKeeps flag = withSocketDir $ \tmp -> do
        let file = tmp </> "made"
            boot = tmp </> "boot.json"
            role =
                (defaultRole "full-down-role")
                    { roleBootDocument = boot
                    , roleListen = tmp </> "s.sock"
                    , roleDownAtShutdown = flag
                    }
            configure = Configure (\(s :: TSeed) -> pure s.path)
            program :: Track' FilePath
            program = Track (\p -> FS.filecontents (FS.FileContents p ("x" :: Text)))
        writeFile boot ("{\"salmon\": 1, \"id\": \"t\", \"seeds\": [{\"seed\": [\"--path\", " <> show file <> "]}]}")
        trigger <- newEmptyMVar
        done <- newEmptyMVar
        bracket (forkIO (superviseRoleWith [standDownProducer role (takeMVar trigger)] role silent silent [] configure program >> putMVar done ())) killThread $ \_ -> do
            waitFor "the file" (doesFileExist file)
            putMVar trigger ()
            ended <- timeout 20000000 (takeMVar done)
            assertBool "returned once asked to stand down" (isJust ended)
        doesFileExist file
