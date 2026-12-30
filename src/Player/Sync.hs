module Player.Sync where

import Control.Concurrent.STM
import Item
import Packet.Play.Entity (EquipmentSlot, SetEntityMetadata (..), SetEquipment (SetEquipment))
import Player
import Player.State

updateState :: Player -> (PlayerState -> PlayerState) -> STM (PlayerState, PlayerState)
updateState player update =
    stateTVar player.state (\s -> let s' = update s in ((s, s'), s'))

appearancePacket :: PlayerId -> Appearance -> SetEntityMetadata
appearancePacket playerId playerAppearance =
    SetEntityMetadata (playerIdToEntityId playerId) (appearanceToMetadata playerAppearance)

equipmentPacket :: PlayerId -> NonEmpty (EquipmentSlot, Maybe ItemStack) -> SetEquipment
equipmentPacket playerId = SetEquipment (playerIdToEntityId playerId)

modifyAndSync :: TVar (Map PlayerId Player) -> Player -> (PlayerState -> PlayerState) -> STM ()
modifyAndSync players playerToUpdate update = do
    (old, new) <- updateState playerToUpdate update
    let others = ((/=) `on` (.playerId)) playerToUpdate

    when (appearance old /= appearance new) $ do
        broadcastPacketWhen
            players
            others
            (appearancePacket playerToUpdate.playerId (appearance new))

    whenJust (nonEmpty (diffEquipment (equipment old) (equipment new))) $ \changes ->
        broadcastPacketWhen
            players
            others
            (equipmentPacket playerToUpdate.playerId changes)

showAppearance :: Player -> Player -> STM ()
showAppearance viewer subject = do
    playerState <- readTVar subject.state
    
    queuePacket viewer (appearancePacket subject.playerId (appearance playerState))

    whenJust (nonEmpty (occupiedEquipment (equipment playerState))) $ \equipped ->
        queuePacket viewer (equipmentPacket subject.playerId equipped)
