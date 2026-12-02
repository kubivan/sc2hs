module PlanM where

import Control.Monad (foldM)
import Plan
import SC2.Ids.UnitTypeId (UnitTypeId)

boFromUnits :: [UnitTypeId] -> BuildOrder
boFromUnits [] = composeBuildOrder (pure ())
boFromUnits (first : rest) =
  composeBuildOrder $ do
    firstNode <- build first
    foldM (\previous uid -> afterComplete previous (build uid)) firstNode rest
