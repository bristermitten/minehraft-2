module Play.Env (
    PlayState (..),
    PlayEnv (..),
    kickClient,
    recvPacket,
    sendPacket,
) where

import Connection
import Control.Monad.Error.Class
import Logging
import Packet (DisconnectPlayer (..), Incoming, Play, Send (SendState))
import Packet.Types
import Player
import Server
import World

-- | Current state about a player
data PlayState = PlayState
    { pendingTeleport :: Maybe VarInt
    , currentChunk :: ChunkPos
    }

-- | Current unmodifiable environment that the player has access to
data PlayEnv = PlayEnv
    { connection :: Connection Play
    , pendingKeepAlive :: TVar (Maybe Int64)
    , serverState :: ServerState
    , player :: Player
    , logger :: Logger
    }

kickClient :: (MonadIO m, MonadError Text m, MonadReader PlayEnv m) => Text -> m Void
kickClient message = do
    conn <- asks (.connection)
    send conn (DisconnectPlayer message)
    throwError "Player kicked, connection closing"

recvPacket :: (MonadReader PlayEnv m, MonadIO m, MonadError Text m) => m (Incoming Play)
recvPacket = asks (.connection) >>= recv

sendPacket :: (MonadReader PlayEnv m, Send p, SendState p ~ Play, MonadIO m, MonadError Text m) => p -> m ()
sendPacket packet =
    asks (.connection) >>= (`send` packet)
