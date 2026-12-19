{-# LANGUAGE OverloadedStrings #-}

module Login where

import Connection
import Control.Monad.Error.Class
import Data.UUID.V4 qualified as UUID
import Packet
import Packet.Types

serveLogin :: (MonadIO m, MonadError Text m) => [RegistryData] -> UpdateTags -> Connection Login -> m ()
serveLogin registries tags conn =
    recv conn >>= \case
        LoginStart name uuid -> do
            sessionId <- liftIO UUID.nextRandom
            send conn (LoginSuccess (GameProfile uuid name Nothing) sessionId)
            recv conn >>= \case
                LoginAcknowledged -> do
                    putStrLn ("Login done for " <> show name)
                    serveConfiguration registries tags (toConfiguration conn)
                other -> unexpected "LoginAcknowledged" other
        other -> unexpected "LoginStart" other
  where
    unexpected wanted got = throwError $ "Expected " <> wanted <> ", got " <> show got

serveConfiguration :: (MonadIO m, MonadError Text m) => [RegistryData] -> UpdateTags -> Connection Configuration -> m ()
serveConfiguration registries tags conn = do
    pack <- maybe (throwError "bad known pack") pure (knownPack "minecraft" "core" "26.3")
    send conn (OfferKnownPack pack)
    packs <- awaitKnownPacks conn
    unless (pack `elem` packs) $ throwError ("client lacks the core pack: " <> show packs)
    traverse_ (send conn) registries
    send conn tags
    send conn FinishConfiguration
    awaitFinishAck conn

awaitKnownPacks :: (MonadIO m, MonadError Text m) => Connection Configuration -> m [KnownPack]
awaitKnownPacks conn =
    recv conn >>= \case
        KnownPacksReply packs -> pure packs
        packet -> do
            print packet
            awaitKnownPacks conn

awaitFinishAck :: (MonadIO m, MonadError Text m) => Connection Configuration -> m ()
awaitFinishAck conn =
    recv conn >>= \case
        AcknowledgeFinishConfiguration -> do
            putStrLn "Configuration done"
            logUnknown conn
        packet -> do
            print packet
            awaitFinishAck conn
logUnknown :: (MonadIO m, MonadError Text m) => Connection Configuration -> m ()
logUnknown conn = forever $ do
    packet <- recv conn
    print packet
