module Target (Target (..), isTargetVisible) where

import Lens.Micro ((^.))
import Proto.S2clientprotocol.Raw
import SC2.Spatial (Spatial (..))
import SC2.TilePos (TilePos)

data Target
  = TargetPos TilePos
  | TargetUnit Unit
  deriving (Eq, Show, Ord)

isTargetVisible :: Target -> Bool
isTargetVisible (TargetPos _) = False
isTargetVisible (TargetUnit u) = u ^. #displayType == Visible

instance Spatial Target where
  toTilePos (TargetPos pos) = toTilePos pos
  toTilePos (TargetUnit unit) = toTilePos unit
  toPoint2D (TargetPos pos) = toPoint2D pos
  toPoint2D (TargetUnit unit) = toPoint2D unit
