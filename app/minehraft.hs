{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Connection
import Control.Concurrent
import Login (serveLogin)
import Network.Socket (Family (..), SockAddr (SockAddrInet), Socket, SocketOption (ReuseAddr), SocketType (Stream), accept, bind, close, defaultProtocol, listen, setSocketOption, socket, tupleToHostAddress)
import Network.Socket.ByteString qualified as Socket
import Packet
import Registry (LoadedRegistries, loadRegistries, notFound)
import Status (serveStatus)

main :: IO ()
main = do
    registries <-
        runExceptT (loadRegistries "./vanilla-server/vanilla/data") >>= \case
            Left err -> die $ "Could not load registries: " <> show err
            Right ok -> pure ok
    case notFound registries of
        [] -> pure ()
        something -> putStrLn $ "Warn: Could not load some registries: " <> show something

    status <- maybe (die "server status too long") pure (statusResponse status)
    listener <- socket AF_INET Stream defaultProtocol
    setSocketOption listener ReuseAddr 1
    bind listener (SockAddrInet 25565 (tupleToHostAddress (127, 0, 0, 1)))
    putStrLn "Listening on 127.0.0.1:25565"
    listen listener 16
    vacuous $ infinitely $ do
        (client, _) <- accept listener
        forkFinally (serve status registries client) $ \result -> do
            whenLeft_ result print
            close client

serve :: StatusResponse -> LoadedRegistries -> Socket -> IO ()
serve status registries client = do
    conn <- newConnection (Socket.recv client 4096) (Socket.sendAll client)
    result <-
        runExceptT $
            handshake conn >>= \case
                (SwitchToStatus _ statusConn) -> serveStatus status statusConn
                (SwitchToLogin _ loginConn) -> serveLogin registries loginConn
    whenLeft_ result putTextLn

status :: ServerStatus
status = ServerStatus "MineHraft" 20 0
