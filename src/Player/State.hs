{-# LANGUAGE RecordWildCards #-}

module Player.State where

import Packet (EntityFlag (..), EntityMetadata (..), MetaEntry (..), MetaKey (..), Pose (..))
import Packet.Play (PlayerInputType (..))

newtype PlayerState = PlayerState
    { inputFlags :: [PlayerInputType]
    }

isSneaking :: PlayerState -> Bool
isSneaking playerState = InputSneak `elem` playerState.inputFlags

applyInput :: [PlayerInputType] -> PlayerState -> PlayerState
applyInput inputs playerState = playerState{inputFlags = inputs}

-- | The public output of how a player appears to other players, derived from its internal state
data Appearance = Appearance {flags :: [EntityFlag], pose :: Pose} deriving (Eq)

appearance :: PlayerState -> Appearance
appearance playerState =
    let (sneakFlags, pose) = if isSneaking playerState then ([PressingSneakKey], Sneaking) else ([], Standing)
        sprintFlags = [Sprinting | InputSprint `elem` playerState.inputFlags]
     in Appearance (sneakFlags <> sprintFlags) pose

appearanceToMetadata :: Appearance -> EntityMetadata
appearanceToMetadata Appearance{..} =
    EntityMetadata
        [ SharedFlags := flags
        , PoseKey := pose
        ]
