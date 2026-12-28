{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | What "Test.GeneralMachineSpec" and "Test.GeneralMachineVmSpec" share: a
server of a directory's files that can go away and come back, and programs to
declare.
-}
module Test.GeneralMachine (
    Files (..),
    servingFiles,
    aProgram,
) where

import Control.Concurrent (forkIO, killThread)
import Control.Exception (IOException, SomeException, bracket, finally, try)
import Control.Monad (forever, void)
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as C8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as SocketBS
import System.FilePath ((</>))
import System.Timeout (timeout)

import SreBox.MinimalImage

data Files = Files
    { files_port :: Int
    , files_there :: IORef Bool
    -- ^ whether anybody answers
    , files_asked :: IORef [ByteString.ByteString]
    -- ^ the paths, newest first
    }

-- | On the loopback, until the action is over.
servingFiles :: FilePath -> (Files -> IO a) -> IO a
servingFiles dir act =
    bracket (Socket.socket Socket.AF_INET Socket.Stream 0) Socket.close $ \l -> do
        Socket.withFdSocket l Socket.setCloseOnExecIfNeeded
        Socket.bind l (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
        Socket.listen l 16
        port <- Socket.socketPort l
        files <- Files (fromIntegral port) <$> newIORef True <*> newIORef []
        bracket (forkIO (forever (accept files l))) killThread (const (act files))
  where
    accept files l = do
        (s, _) <- Socket.accept l
        Socket.withFdSocket s Socket.setCloseOnExecIfNeeded
        void . forkIO . flip finally (Socket.close s) . quiet . timeout 60000000 $ do
            there <- readIORef files.files_there
            request <- if there then SocketBS.recv s 65536 else pure ""
            case C8.words request of
                "GET" : path : _ | not (".." `ByteString.isInfixOf` path) -> do
                    atomicModifyIORef' files.files_asked (\ps -> (path : ps, ()))
                    found <- try (ByteString.readFile (dir </> dropWhile (== '/') (C8.unpack path)))
                    case found of
                        Right bytes -> SocketBS.sendAll s ("HTTP/1.1 200 OK\r\nContent-Length: " <> C8.pack (show (ByteString.length bytes)) <> "\r\nConnection: close\r\n\r\n" <> bytes)
                        Left (_ :: IOException) -> SocketBS.sendAll s "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\nConnection: close\r\n\r\n"
                _ -> pure ()
    quiet a = either (\(_ :: SomeException) -> ()) (const ()) <$> try a

-- | A declaration of this name, with a user and a port of its own.
aProgram :: Text -> Int -> [Text] -> ImageSpec
aProgram name n argv =
    s{image_name = name, image_job = s.image_job{job_argv = argv, job_uid = 10000 + n, job_gid = 10000 + n, job_port = Just (8080 + n), job_memory_bytes = 32 * 1024 * 1024, job_scratch_bytes = 1024 * 1024, job_health = Just (Health "/health" 200 5)}}
  where
    s = (standIn (Build "/" "/")).decl_spec
