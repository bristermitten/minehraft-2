module Packet.Handshake (
    Handshaking,
    Handshake (..),
    NextState (..),
    Incoming (..),
) where

import Data.Binary (Binary (get))
import Data.Binary.Get
import Packet.Class
import Packet.Types
import Prelude hiding (get)

-- | Type marker for the handshaking phase
data Handshaking

-- Handshaking
data NextState = WantsStatus | WantsLogin | WantsTransfer
    deriving (Eq, Show)

data Handshake = Handshake
    { protocolVersion :: VarInt
    , serverAddress :: Text
    , serverPort :: Word16
    , nextState :: NextState
    }
    deriving (Eq, Show)

instance Receive Handshaking where
    newtype Incoming Handshaking = InHandshake Handshake
    getIncoming = \case
        VarInt 0x00 ->
            InHandshake <$> (Handshake <$> get <*> getString 255 <*> getWord16be <*> getNextState)
        packetId -> fail ("unknown handshake packet " <> show packetId)

getNextState :: Get NextState
getNextState =
    getVarIntAsInt >>= \case
        1 -> pure WantsStatus
        2 -> pure WantsLogin
        3 -> pure WantsTransfer
        n -> fail ("unknown next state " <> show n)
