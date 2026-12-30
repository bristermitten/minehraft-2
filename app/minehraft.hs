{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Blocks
import Colog
import World.Storage
import Connection
import Control.Concurrent
import Control.Concurrent.Async (concurrently_)
import Control.Concurrent.STM.TBMQueue
import Data.List (elemIndex)
import Logging (logIO, withLogger)
import Login (serveConfiguration, serveLogin)
import Network.Socket (Family (..), SockAddr (SockAddrInet), Socket, SocketOption (ReuseAddr), SocketType (Stream), accept, bind, close, defaultProtocol, listen, setSocketOption, socket, tupleToHostAddress)
import Network.Socket.ByteString qualified as Socket
import Packet
import Packet.Types
import Play (servePlay)
import Player (newPlayerRegistry)
import Registry
import Server
import Status (serveStatus)
import Tags (Ids, builtInIds, entryId, loadTags)
import Witch
import World

main :: IO ()
main = withLogger Debug $ \logger -> do
    let chunksDir = "./world/chunks"
    registries <-
        runExceptT (loadRegistries "./vanilla-server/vanilla/data") >>= \case
            Left err -> die $ "Could not load registries: " <> show err
            Right ok -> pure ok
    registryData <- maybe (die "registry too large") pure (traverse createRegistryData registries)

    builtIn <-
        runExceptT (builtInIds "./vanilla-server/generated/reports/registries.json") >>= \case
            Left err -> die $ "Could not load built-in registries: " <> show err
            Right ok -> pure ok

    tags <-
        runExceptT (loadTags "./vanilla-server/vanilla/data" builtIn registries) >>= \case
            Left err -> die $ "Could not load tags: " <> toString err
            Right ok -> maybe (die "too many tags") pure (createUpdateTags ok)

    itemBlocks <-
        runExceptT (loadItemBlockStates "./vanilla-server/generated/reports/blocks.json" builtIn) >>= \case
            Left err -> die $ "Could not load blocks: " <> toString err
            Right ok -> pure ok

    playerEntityId <- maybe (die "No player id") pure (findEntityType "minecraft:player" builtIn)

    plains <- maybe (die "no plains biome") pure (findBiome "plains" registries)
    statusResponseToSend <- maybe (die "server status too long") pure (statusResponse status)
    listener <- socket AF_INET Stream defaultProtocol

    playerRegistry <- newPlayerRegistry
    firstEntityId <- newTVarIO (EntityId 1)

    world <- loadWorld chunksDir plains logger

    let initialServerState =
            ServerState
                playerRegistry
                registryData
                tags
                itemBlocks
                playerEntityId
                firstEntityId
                logger
                world

    setSocketOption listener ReuseAddr 1
    bind listener (SockAddrInet 25565 (tupleToHostAddress (127, 0, 0, 1)))
    withWorldAutosave chunksDir 30 logger world $ do
        logIO logger Info "Listening on 127.0.0.1:25565"
        listen listener 16
        vacuous $ infinitely $ do
            (client, _) <- accept listener
            forkFinally (serve statusResponseToSend initialServerState client) $ \result -> do
                whenLeft_ result (logIO logger Error . show)
                close client

serve :: StatusResponse -> ServerState -> Socket -> IO ()
serve statusResponseToSend serverState client = do
    outbox <- newTBMQueueIO 256
    conn <- newConnection (Socket.recv client 4096) (atomically . writeTBMQueue outbox)

    let session = do
            result <-
                runExceptT $
                    handshake conn >>= \case
                        (SwitchToStatus _ statusConn) -> serveStatus statusResponseToSend statusConn
                        (SwitchToLogin _ loginConn) -> do
                            (profile, configConn) <- serveLogin loginConn serverState.logger
                            playConn <- serveConfiguration serverState configConn
                            servePlay serverState outbox profile playConn
            whenLeft_ result (\err -> logIO serverState.logger Error ("Connection failed: " <> show err))
            atomically (closeTBMQueue outbox) -- the end
    concurrently_ session (writer client outbox)

writer :: Socket -> TBMQueue ByteString -> IO ()
writer client outbox = do
    next <- atomically (readTBMQueue outbox)
    case next of
        Just toSend -> do
            Socket.sendAll client toSend
            writer client outbox
        Nothing -> pure () -- nothing more to send

status :: ServerStatus
status = ServerStatus "MineHraft" 20 0

findBiome :: Text -> [Registry] -> Maybe BiomeId
findBiome name registries = do
    registry <- mkIdentifier "worldgen/biome"
    entry <- mkIdentifier name
    biomes <- find ((== registry) . (.registryName)) registries
    index <- elemIndex entry biomes.registryEntries -- the id of a biome is its index in the list
    BiomeId <$> rightToMaybe (tryInto @Int32 index)

findEntityType :: Text -> Map Identifier Ids -> Maybe Int32
findEntityType name tags = do
    playerIdentifier <- mkIdentifier name
    entityType <- mkIdentifier "minecraft:entity_type"
    entryId entityType playerIdentifier tags
