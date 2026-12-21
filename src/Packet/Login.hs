{-# LANGUAGE RecordWildCards #-}

module Packet.Login (
    Login,
    Incoming (..),
    LoginSuccess (..),
) where

import Data.Binary (Binary (get), put)
import Data.UUID
import Packet.Class
import Packet.Types
import Prelude hiding (get, put)

data Login

instance Receive Login where
    data Incoming Login = LoginStart {loginStartName :: Username, loginStartUUID :: UUID} | LoginAcknowledged deriving (Show)
    getIncoming = \case
        VarInt 0x00 -> LoginStart <$> get @Username <*> get @UUID
        VarInt 0x03 -> pure LoginAcknowledged
        packetId -> fail ("unknown login packet " <> show packetId)

-- TODO encryption request

data LoginSuccess = LoginSuccess
    { profile :: GameProfile
    , sessionId :: UUID
    }

instance Send LoginSuccess where
    type SendState LoginSuccess = Login

    putPacket (LoginSuccess{..}) = put (VarInt 0x2) *> put profile *> put sessionId
