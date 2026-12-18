{-# LANGUAGE OverloadedStrings #-}

module Login where

import Connection
import Control.Monad.Error.Class
import Data.UUID.V4 qualified as UUID
import Packet
import Packet.Types
import Registry

serveLogin :: (MonadIO m, MonadError Text m) => LoadedRegistries -> Connection Login -> m ()
serveLogin registries conn =
    recv conn >>= \case
        LoginStart name uuid -> do
            sessionId <- liftIO UUID.nextRandom
            send conn (LoginSuccess (GameProfile uuid name Nothing) sessionId)
            recv conn >>= \case
                LoginAcknowledged -> do
                    putStrLn ("Login done for " <> show name)
                    serveConfiguration registries (toConfiguration conn)
                other -> unexpected "LoginAcknowledged" other
        other -> unexpected "LoginStart" other
  where
    unexpected wanted got = throwError $ "Expected " <> wanted <> ", got " <> show got

-- serveConfiguration :: Connection Configuration -> IO (Either Text ())
-- serveConfiguration conn =
--     runExceptT $
--         ExceptT (recv conn) >>= \case
--             ConfigurationPluginMessageSB pm -> do
--                 putStrLn ("Incoming plugin message:" <> show pm)
--                 ExceptT $ serveConfiguration conn
--             ci@ClientInformation{} -> do
--                 putStrLn ("Client info: " <> show ci)
--                 ExceptT $ serveConfiguration conn
--             other -> print other

serveConfiguration :: (MonadIO m, MonadError Text m) => LoadedRegistries -> Connection Configuration -> m ()
serveConfiguration registries conn = do
    pack <- maybe (throwError "bad known pack") pure (knownPack "minecraft" "core" "26.3")
    send conn (OfferKnownPack pack)
    packs <- awaitKnownPacks conn
    unless (pack `elem` packs) $ throwError ("client lacks the core pack: " <> show packs)
    let registryData = createRegistryDatas registries
    traverse_ (send conn) registryData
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
        AcknowledgeFinishConfiguration -> putStrLn "Configuration done"
        packet -> do
            print packet
            awaitFinishAck conn
