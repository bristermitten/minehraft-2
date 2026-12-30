module Packet.Types.Profile (
    GameProfile (..),
    gameProfileName,
    putProperties,
) where

import Data.Binary
import Data.UUID (UUID)
import Packet.Types.Wire
import Prelude hiding (get, put)

data GameProfile = GameProfile
    { uuid :: UUID
    , username :: Username
    , properties :: Maybe Textures
    }
    deriving stock (Show)

gameProfileName :: GameProfile -> Text
gameProfileName gp = decodeUtf8 (boundedTextVal gp.username)

putProperties :: GameProfile -> Put
putProperties (GameProfile _ _ properties) = do
    case properties of
        Just p -> do
            put (VarInt 1)
            put p
        Nothing -> put (VarInt 0)

instance Binary GameProfile where
    put gp@(GameProfile uuid username properties) = do
        put uuid
        put username
        putProperties gp

    get = do
        uuid <- get
        username <- get
        texturesLen <- get @VarInt
        case texturesLen of
            VarInt 0 -> pure (GameProfile uuid username Nothing)
            _ -> do
                GameProfile uuid username . Just <$> get @Textures

data Textures = Textures
    { value :: BoundedText 32767
    , signature :: Maybe (BoundedText 1024)
    }
    deriving (Show)

instance Binary Textures where
    put (Textures val sig) = do
        put val
        put sig
    get = Textures <$> get <*> get
