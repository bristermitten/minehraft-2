{-# LANGUAGE OverloadedStrings #-}

module Login where

import Colog
import Connection
import Control.Monad.Error.Class
import Data.ByteString qualified as BS
import Data.UUID.V4 qualified as UUID
import Data.UUID.V5 (generateNamed, namespaceOID)
import Logging (Logger, logIO)
import Packet
import Packet.Types
import Server

serveLogin :: (MonadIO m, MonadError Text m) => Connection Login -> Logger -> m (GameProfile, Connection Configuration)
serveLogin conn logger =
    recv conn >>= \case
        LoginStart name _uuid -> do
            let newPlayerUUID = generateNamed namespaceOID (BS.unpack (boundedTextVal name))

            sessionId <- liftIO UUID.nextRandom
            let gameProfile = GameProfile newPlayerUUID name Nothing
            send conn (LoginSuccess gameProfile sessionId)
            recv conn >>= \case
                LoginAcknowledged -> do
                    logIO logger Info ("Login done for " <> show name)
                    pure (gameProfile, toConfiguration conn)
                other -> unexpected "LoginAcknowledged" other
        other -> unexpected "LoginStart" other
  where
    unexpected wanted got = throwError $ "Expected " <> wanted <> ", got " <> show got

serveConfiguration ::
    (MonadIO m, MonadError Text m) =>
    ServerState ->
    Connection Configuration ->
    m (Connection Play)
serveConfiguration serverState conn = do
    pack <- maybe (throwError "bad known pack") pure (knownPack "minecraft" "core" "26.3")
    send conn (OfferKnownPack pack)
    packs <- awaitKnownPacks conn serverState.logger
    unless (pack `elem` packs) $ throwError ("client lacks the core pack: " <> show packs)
    traverse_ (send conn) serverState.registries
    send conn serverState.tags
    send conn FinishConfiguration
    awaitFinishAck conn serverState.logger
    pure (toPlay conn)

awaitKnownPacks :: (MonadIO m, MonadError Text m) => Connection Configuration -> Logger -> m [KnownPack]
awaitKnownPacks conn logger =
    recv conn >>= \case
        KnownPacksReply packs -> pure packs
        packet -> do
            logIO logger Warning ("Unhandled packet: " <> show packet)
            awaitKnownPacks conn logger

awaitFinishAck :: (MonadIO m, MonadError Text m) => Connection Configuration -> Logger -> m ()
awaitFinishAck conn logger =
    recv conn >>= \case
        AcknowledgeFinishConfiguration -> do
            logIO logger Info "Configuration done"
        packet -> do
            logIO logger Warning ("Unhandled packet: " <> show packet)
            awaitFinishAck conn logger
