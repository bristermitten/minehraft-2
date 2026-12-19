{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Connection
import Control.Concurrent
import Data.List (elemIndex)
import Login (serveConfiguration, serveLogin)
import Network.Socket (Family (..), SockAddr (SockAddrInet), Socket, SocketOption (ReuseAddr), SocketType (Stream), accept, bind, close, defaultProtocol, listen, setSocketOption, socket, tupleToHostAddress)
import Network.Socket.ByteString qualified as Socket
import Packet
import Packet.Types
import Play (servePlay)
import Registry
import Registry (Registry, loadRegistries)
import Status (serveStatus)
import Tags (loadTags)
import Witch
import World

main :: IO ()
main = do
    registries <-
        runExceptT (loadRegistries "./vanilla-server/vanilla/data") >>= \case
            Left err -> die $ "Could not load registries: " <> show err
            Right ok -> pure ok
    registryData <- maybe (die "registry too large") pure (traverse createRegistryData registries)

    tags <-
        runExceptT (loadTags "./vanilla-server/vanilla/data" "./vanilla-server/generated/reports/registries.json" registries) >>= \case
            Left err -> die $ "Could not load tags: " <> toString err
            Right ok -> maybe (die "too many tags") pure (createUpdateTags ok)

    plains <- maybe (die "no plains biome") pure (findBiome "plains" registries)
    status <- maybe (die "server status too long") pure (statusResponse status)
    listener <- socket AF_INET Stream defaultProtocol
    setSocketOption listener ReuseAddr 1
    bind listener (SockAddrInet 25565 (tupleToHostAddress (127, 0, 0, 1)))
    putStrLn "Listening on 127.0.0.1:25565"
    listen listener 16
    vacuous $ infinitely $ do
        (client, _) <- accept listener
        forkFinally (serve status registryData tags plains client) $ \result -> do
            whenLeft_ result print
            close client

serve :: StatusResponse -> [RegistryData] -> UpdateTags -> BiomeId -> Socket -> IO ()
serve status registries tags biome client = do
    conn <- newConnection (Socket.recv client 4096) (Socket.sendAll client)
    result <-
        runExceptT $
            handshake conn >>= \case
                (SwitchToStatus _ statusConn) -> serveStatus status statusConn
                (SwitchToLogin _ loginConn) ->
                    serveLogin loginConn
                        >>= serveConfiguration registries tags
                        >>= servePlay biome
    whenLeft_ result putTextLn

status :: ServerStatus
status = ServerStatus "MineHraft" 20 0

findBiome :: Text -> [Registry] -> Maybe BiomeId
findBiome name registries = do
    registry <- mkIdentifier "worldgen/biome"
    entry <- mkIdentifier name
    biomes <- find ((== registry) . (.registryName)) registries
    index <- elemIndex entry biomes.registryEntries -- the id of a biome is its index in the list
    BiomeId <$> rightToMaybe (tryInto @Int32 index)
