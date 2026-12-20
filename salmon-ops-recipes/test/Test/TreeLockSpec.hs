{- | Layer 0 for "Salmon.Builtin.Nodes.Debian.TreeLock": the lock-file names,
the acquisition order, and the locks themselves, taken by threads of this
process on scratch trees with their lock files in a scratch directory
(two threads exclude each other exactly as two processes do: a @flock@ is
per open file description). Two real test runs on one tree are Layer 3
(see the module notes).
-}
module Test.TreeLockSpec (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar, tryReadMVar)
import Control.Exception (ErrorCall (..), SomeException, throwIO, try)
import Control.Monad (forM_, when)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath ((</>))
import System.Posix.IO (FdOption (CloseOnExec), queryFdOption)
import System.Posix.Types (Fd (..))
import System.Timeout (timeout)
import Test.QuickCheck (forAll, listOf, elements, listOf1)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.QuickCheck (testProperty)

import System.Directory (getSymbolicLinkTarget)
import Salmon.Builtin.Nodes.Debian.TreeLock
import Test.Harness (withTempDir)

tests :: TestTree
tests =
    testGroup
        "Salmon.Builtin.Nodes.Debian.TreeLock (Layer 0)"
        [ testCase "lock file names: escaped, one per tree, .lock" $ do
            assertEqual "a path" "%2Fsrv%2Fvms%2Fpg-primary%2Froot.lock" (treeLockName "/srv/vms/pg-primary/root")
            assertEqual "a % is escaped too" "%2Fa%25b.lock" (treeLockName "/a%b")
            let long = concat (replicate 60 "/abcd")
                n = treeLockName long
            assertBool ("bounded: " <> show (length n)) (length n <= 200)
            assertBool "the long one ends like its path" ("%2Fabcd.lock" `isInfixOf` n)
        , testProperty "lock file names never collide, and never contain a /" $
            forAll (listOf1 (listOf (elements "/a%b2F"))) $ \paths ->
                let ps = nub paths
                    names = map treeLockName ps
                 in length (nub names) == length ps && all (notElem '/') names
        , testCase "acquisition order: sorted, each tree once" $
            assertEqual "" ["/a", "/b", "/c"] (acquisitionOrder ["/c", "/a", "/b", "/a"])
        , testCase "two holders of one tree take turns; the second says it waits" $
            withTempDir $ \tmp -> do
                (dir, [t]) <- scratch tmp ["t"]
                inside <- newIORef (0 :: Int)
                overlap <- newIORef False
                notes <- newIORef []
                holding <- newEmptyMVar
                let note s = atomicModifyIORef' notes (\ns -> (s : ns, ()))
                    critical = do
                        n <- atomicModifyIORef' inside (\k -> (k + 1, k + 1))
                        when (n > 1) (atomicModifyIORef' overlap (const (True, ())))
                        threadDelay 200000
                        atomicModifyIORef' inside (\k -> (k - 1, ()))
                done <- newEmptyMVar
                _ <- forkIO $ do
                    r <- try (withTreeLocksIn dir note [t] (putMVar holding () >> critical))
                    putMVar done (r :: Either SomeException ())
                takeMVar holding
                withTreeLocksIn dir note [t] critical
                takeMVar done >>= either throwIO pure
                readIORef overlap >>= assertBool "both inside at once" . not
                ns <- readIORef notes
                assertBool ("a waiting note naming the tree: " <> show ns) (any (\s -> "NOTE: the VM tree " `isPrefixOf` s && t `isInfixOf` s && "waiting" `isInfixOf` s) ns)
        , testCase "different trees do not wait on each other" $
            withTempDir $ \tmp -> do
                (dir, [a, b]) <- scratch tmp ["a", "b"]
                holding <- newEmptyMVar
                release <- newEmptyMVar
                _ <- forkIO (withTreeLocksIn dir (const (pure ())) [a] (putMVar holding () >> takeMVar release))
                takeMVar holding
                r <- timeout 5000000 (withTreeLocksIn dir (const (pure ())) [b] (pure ()))
                putMVar release ()
                assertEqual "b while a is held" (Just ()) r
        , testCase "released on the way out, exception or not; nested takes are re-entrant" $
            withTempDir $ \tmp -> do
                (dir, [a, b]) <- scratch tmp ["a", "b"]
                _ <- try (withTreeLocksIn dir (const (pure ())) [a] (throwIO (ErrorCall "boom"))) :: IO (Either ErrorCall ())
                heldByThisThread >>= assertEqual "nothing held after a throw" []
                withTreeLocksIn dir (const (pure ())) [a] $ do
                    -- the same tree again in this thread: not taken twice (it would wait on itself)
                    r <- timeout 5000000 (withTreeLocksIn dir (const (pure ())) [a, b] heldByThisThread)
                    assertEqual "a and b inside" (Just (sort [a, b])) r
                    heldByThisThread >>= assertEqual "b given back, a kept" [a]
                heldByThisThread >>= assertEqual "all given back" []
                -- and another thread can have it now
                got <- newEmptyMVar
                _ <- forkIO (withTreeLocksIn dir (const (pure ())) [a, b] (putMVar got ()))
                timeout 5000000 (takeMVar got) >>= assertEqual "free" (Just ())
        , testCase "a nested take out of order is refused when busy, not waited for" $
            withTempDir $ \tmp -> do
                (dir, [a, b]) <- scratch tmp ["a", "b"]
                holding <- newEmptyMVar
                release <- newEmptyMVar
                _ <- forkIO (withTreeLocksIn dir (const (pure ())) [a] (putMVar holding () >> takeMVar release))
                takeMVar holding
                r <- timeout 5000000 $ try $ withTreeLocksIn dir (const (pure ())) [b] $ withTreeLocksIn dir (const (pure ())) [a] (pure ())
                putMVar release ()
                case r of
                    Nothing -> assertFailure "it waited: an out-of-order wait can deadlock"
                    Just (Right ()) -> assertFailure "it got a tree another thread holds"
                    Just (Left (e :: SomeException)) ->
                        assertBool ("names the order: " <> show e) ("Take them together" `isInfixOf` show e)
                -- in order, the same nesting waits and then gets it
                done <- newEmptyMVar
                holding2 <- newEmptyMVar
                release2 <- newEmptyMVar
                _ <- forkIO (withTreeLocksIn dir (const (pure ())) [b] (putMVar holding2 () >> takeMVar release2))
                takeMVar holding2
                _ <- forkIO (withTreeLocksIn dir (const (pure ())) [a] (withTreeLocksIn dir (const (pure ())) [b] (pure ())) >> putMVar done ())
                threadDelay 300000
                tryReadMVar done >>= assertEqual "still waiting for b" Nothing
                putMVar release2 ()
                timeout 5000000 (takeMVar done) >>= assertEqual "got b in order" (Just ())
        , testCase "the lock file's descriptor is close-on-exec" $
            withTempDir $ \tmp -> do
                (dir, [a]) <- scratch tmp ["a"]
                withTreeLocksIn dir (const (pure ())) [a] $ do
                    fds <- listDirectory "/proc/self/fd"
                    mine <- fmap concat . sequence $
                        [ do
                            r <- try (getSymbolicLinkTarget ("/proc/self/fd" </> f)) :: IO (Either SomeException FilePath)
                            pure [read f :: Int | Right target <- [r], target == dir </> treeLockName a]
                        | f <- fds
                        ]
                    assertEqual "one descriptor on the lock file" 1 (length mine)
                    forM_ mine $ \fd -> queryFdOption (Fd (fromIntegral fd)) CloseOnExec >>= assertBool "close-on-exec"
        ]

-- | A lock directory and canonical scratch trees under @tmp@.
scratch :: FilePath -> [String] -> IO (FilePath, [FilePath])
scratch tmp names = do
    let dir = tmp </> "locks"
    trees <- mapM (\n -> createDirectoryIfMissing True (tmp </> n </> "root") >> canonicalTree (tmp </> n </> "root")) names
    pure (dir, trees)
