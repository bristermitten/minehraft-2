{-# LANGUAGE OverloadedStrings #-}

module Login where

import Connection
import Data.UUID.V4 qualified as UUID
import Packet
import Packet.Types

serveLogin :: Connection Login -> IO (Either Text ())
serveLogin conn = runExceptT $
    ExceptT (recv conn) >>= \case
        LoginStart name uuid -> do
            sessionId <- liftIO UUID.nextRandom
            ExceptT $ send conn (LoginSuccess (GameProfile uuid name Nothing) sessionId)
            ExceptT (recv conn) >>= \case
                LoginAcknowledged -> putStrLn ("Login done for " <> show name)
                other -> unexpected "LoginAcknowledged" other
        other -> unexpected "LoginStart" other
  where
    unexpected wanted got = ExceptT . pure . Left $ "Expected " <> wanted <> ", got " <> show got