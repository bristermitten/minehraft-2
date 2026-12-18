{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Connection
import Control.Concurrent
import Network.Socket (Family (..), SockAddr (SockAddrInet), Socket, SocketOption (ReuseAddr), SocketType (Stream), accept, bind, close, defaultProtocol, listen, setSocketOption, socket, tupleToHostAddress)
import Network.Socket.ByteString qualified as Socket
import Packet
import Status (serveStatus)
import Login (serveLogin)

main :: IO ()
main = do
    status <- maybe (die "server status too long") pure (statusResponse status)
    listener <- socket AF_INET Stream defaultProtocol
    setSocketOption listener ReuseAddr 1
    bind listener (SockAddrInet 25565 (tupleToHostAddress (127, 0, 0, 1)))
    putStrLn "Listening on 127.0.0.1:25565"
    listen listener 16
    vacuous $ infinitely $ do
        (client, _) <- accept listener
        forkFinally (serve status client) $ \result -> do
            whenLeft_ result print
            close client

serve :: StatusResponse -> Socket -> IO ()
serve status client = do
    conn <- newConnection (Socket.recv client 4096) (Socket.sendAll client)
    result <-
        handshake conn >>= \case
            Left err -> pure (Left err)
            Right (SwitchToStatus _ statusConn) -> serveStatus status statusConn
            Right (SwitchToLogin _ loginConn) -> serveLogin loginConn
    whenLeft_ result putTextLn

status :: ServerStatus
status = ServerStatus "MineHraft" 20 0