module Player.Sync where

import Control.Concurrent.STM
import Packet.Play.Entity (SetEntityMetadata (..))
import Player
import Player.State

updateState :: Player -> (PlayerState -> PlayerState) -> STM (PlayerState, PlayerState)
updateState player update =
    stateTVar player.state (\s -> let s' = update s in ((s, s'), s'))

appearancePacket :: PlayerId -> Appearance -> SetEntityMetadata
appearancePacket playerId playerAppearance =
    SetEntityMetadata (playerIdToEntityId playerId) (appearanceToMetadata playerAppearance)

modifyAndSync :: TVar (Map PlayerId Player) -> Player -> (PlayerState -> PlayerState) -> STM ()
modifyAndSync players playerToUpdate update = do
    (old, new) <- updateState playerToUpdate update
    when (appearance old /= appearance new) $ do
        broadcastPacketWhen
            players
            (((/=) `on` (.playerId)) playerToUpdate)
            (appearancePacket playerToUpdate.playerId (appearance new))

showAppearance :: Player -> Player -> STM ()
showAppearance viewer subject = do
    playerState <- readTVar subject.state
    let packet = appearancePacket subject.playerId (appearance playerState)
    queuePacket viewer packet
