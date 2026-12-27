-- | What `salmon run serve` would need of its host and round one did not find:
-- | HTTP/1.1 on a Unix socket, TLS without the system's OpenSSL, and signals.
-- |
-- |   serve unix PATH | http PORT | tls PORT KEY_PEM CERT_PEM
-- |
-- | `GET /` says hello, `GET /parts` answers in three writes and no length,
-- | `POST` gives the body back. SIGHUP is counted, SIGTERM closes and exits 0.
module Main (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Posix.Signal (Signal(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Node.Encoding (Encoding(..))
import Node.EventEmitter (on_)
import Node.FS.Sync as FS
import Node.HTTP as HTTP
import Node.HTTP.IncomingMessage as IM
import Node.HTTP.OutgoingMessage as OM
import Node.HTTP.Server as Server
import Node.HTTP.ServerResponse as ServerResponse
import Node.HTTP.Types (HttpServer', IMServer, IncomingMessage, ServerResponse)
import Node.HTTPS as HTTPS
import Node.Net.Server as Net
import Node.Net.Types as NetT
import Node.Process as Process
import Node.Stream as Stream
import Unsafe.Coerce (unsafeCoerce)

main :: Effect Unit
main = do
  argv <- Process.argv
  case Array.takeEnd 4 argv, Array.takeEnd 2 argv of
    [ "tls", port, key, cert ], _ | Just p <- Int.fromString port -> do
      k <- FS.readFile key
      c <- FS.readFile cert
      server <- HTTPS.createSecureServer' { key: [ k ], cert: [ c ] }
      serve server \net -> Net.listenTcp net { host: "127.0.0.1", port: p }
    _, [ "http", port ] | Just p <- Int.fromString port -> do
      server <- HTTP.createServer
      serve server \net -> Net.listenTcp net { host: "127.0.0.1", port: p }
    _, [ "unix", path ] -> do
      server <- HTTP.createServer
      serve server \net -> Net.listenIpc (unsafeCoerce net :: NetT.Server NetT.IPC) { path }
    _, _ -> log "usage: serve unix PATH | http PORT | tls PORT KEY_PEM CERT_PEM"

serve :: forall t. HttpServer' t -> (NetT.Server NetT.TCP -> Effect Unit) -> Effect Unit
serve server listen = do
  let net = Server.toNetServer server
  hangups <- Ref.new 0
  server # on_ Server.requestH respond
  net # on_ Net.listeningH (log "listening")
  net # on_ Net.closeH (log "closed")
  Process.process # on_ (Process.mkSignalH SIGHUP) do
    n <- Ref.modify (_ + 1) hangups
    log ("SIGHUP " <> show n)
  Process.process # on_ (Process.mkSignalH SIGTERM) do
    log "SIGTERM"
    Server.closeAllConnections server
    Net.close net
    Process.exit' 0
  listen net

respond :: IncomingMessage IMServer -> ServerResponse -> Effect Unit
respond req res = do
  let
    om = ServerResponse.toOutgoingMessage res
    out = OM.toWriteable om
    text s = void (Stream.writeString out UTF8 s)
  ServerResponse.setStatusCode 200 res
  case IM.method req, IM.url req of
    "POST", _ -> Stream.pipe (IM.toReadable req) out
    _, "/parts" -> do
      for_ [ "one ", "two ", "three\n" ] text
      Stream.end out
    _, _ -> do
      OM.setHeader "Content-Length" "6" om
      text "hello\n"
      Stream.end out
