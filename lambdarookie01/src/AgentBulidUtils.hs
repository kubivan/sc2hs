{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeSynonymInstances #-}

module AgentBulidUtils where

import Actions
import Lens.Micro ((^.))
import Observation
  ( Cost
  , Observation
  , getUnit
  , obsUnitsC
  , unitsSelf
  )
import Proto.S2clientprotocol.Raw qualified as R
import SC2.Grid
  ( Grid
  , addMark
  , canPlaceBuilding
  , findPlacementPoint
  , findPlacementPointInRadius
  , gridPlace
  )
import SC2.Ids.AbilityId
import SC2.Ids.UnitTypeId
import SC2.Spatial
import SC2.TechTree
import SC2.TilePos
import StepMonad
import StepMonadUtils (unitCost)
import Units
  ( Unit
  , UnitOrder
  , closestC
  , isAssimilator
  , isGeyser
  , isMineral
  , mapTilePosC
  , runC
  , toEnum'
  , unitTypeC
  )
import Utils

import Conduit (concatMapC, filterC, mapC, (.|))
import Data.Conduit (runConduitPure)
import Data.Foldable (minimumBy)
import Data.Foldable.Extra (asum)
import Data.List (find, sortBy)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Set qualified as Set
import Footprint (getFootprint)
import PlanGraph
  ( HasPlanGraph (..)
  , PlanGraph (..)
  , activeBuildAssignments
  )
import SC2.Spatial (distantFromAll)
import Safe (minimumByMay)
import Target (Target (..))

findAssignee :: Observation -> Action -> Maybe Unit
findAssignee obs a = find (\u -> (u ^. #tag) `elem` [u ^. #tag | u <- getExecutors a]) (obs ^. (#rawData . #units))

actionCost :: StaticInfo -> Action -> Cost
actionCost si = unitCost (unitTraits si) . abilityToUnit (unitTraits si) . getCmd

actionCostSafe :: StaticInfo -> Action -> Maybe Cost
actionCostSafe si act = unitCost (unitTraits si) <$> (abilityToUnitSafe (unitTraits si) . getCmd $ act)

actionsCost :: StaticInfo -> [Action] -> Cost
actionsCost si xs = sum $ actionCost si <$> xs

agentFindBuilder :: (HasObs d, HasPlanGraph d) => Target -> StepMonad d (Maybe Unit)
agentFindBuilder target = do
  obs <- agentObs
  graph <- (^. planGraphL) <$> agentGet
  pure $ findClosestBuilder obs graph target

-- TODO: works only for protoss, one of those placese need to be changed for Random bot
-- selectBuilderFor :: (Monad m) => Target -> ConduitT Unit Void m (Maybe Unit)
findClosestBuilder :: Observation -> PlanGraph -> Target -> Maybe Unit
findClosestBuilder obs graph target =
  fst <$> minimumByMay (comparing (distSquaredI target . snd)) (activeBuilders ++ availableBuilders)
 where
  activeBuilders =
    [ (builder, tilePos assignedTarget)
    | (builderTag, assignedTarget) <- activeBuildAssignments graph
    , Just builder <- [getUnit obs builderTag]
    ]
  availableBuilders = collectBuilderTargets obs

collectBuilderTargets :: Observation -> [(Unit, TilePos)]
collectBuilderTargets obs =
  runC $
    unitsSelf obs
      .| unitTypeC ProtossProbe
      .| filterC isUnitAvailable
      .| mapC (\unit -> (unit, tilePos (unit ^. #pos)))

isUnitAvailable :: Unit -> Bool
isUnitAvailable unit =
  Prelude.null (unit ^. #orders)
    || ( length (unit ^. #orders) == 1
           && HARVESTGATHERPROBE `elem` map (toEnum' . (^. #abilityId)) (unit ^. #orders)
       )

findBuilder :: Observation -> Target -> Maybe Unit
findBuilder obs target =
  runConduitPure $
    unitsSelf obs
      .| unitTypeC ProtossProbe
      .| filterC isUnitAvailable
      .| closestC target

pylonRadius :: Float
pylonRadius = 6.5

findPlacementPos ::
  StaticInfo -> Observation -> [TilePos] -> Grid -> Grid -> UnitTypeId -> Maybe TilePos
findPlacementPos _ obs expands _ _ ProtossNexus =
  listToMaybe
    [ p
    | p <- expands
    , -- can place is redundant now: expand pos is already precalculated
    -- , canPlaceBuilding grid gridHeight p (getFootprint ProtossNexus)
    -- just to filter out first nexus, TODO: filter it during expand calculation
    distantFromAll p 5 nexuses
    ]
 where
  nexuses = runC (unitsSelf obs .| unitTypeC ProtossNexus .| mapTilePosC)
findPlacementPos si obs expands grid gridHeight ProtossPylon =
  asum
    [ findPlacementPoint grid gridHeight (getFootprint ProtossPylon) nexusPos distantEnough
    | -- TODO: currenty startpos + all nexuses is add first nexus pos twice
    nexusPos <- startLocation si : runC (unitsSelf obs .| unitTypeC ProtossNexus .| mapTilePosC)
    ]
 where
  pylons = runC (unitsSelf obs .| unitTypeC ProtossPylon .| mapTilePosC)
  distantEnough pos = distantFromAll pos 5 expands && distantFromAll pos 3 pylons
findPlacementPos _ obs _ grid gridHeight uid = go pylons
 where
  go (p : ps) =
    case findPlacementPointInRadius grid gridHeight (getFootprint uid) p pylonRadius of
      Just res -> Just res
      Nothing -> go ps
  go [] = Nothing
  pylons =
    runC $
      unitsSelf obs
        .| unitTypeC ProtossPylon
        .| filterC (\u -> u ^. #buildProgress == 1)
        .| mapTilePosC

placementGridWithReservations :: (HasGrid d, HasPlanGraph d) => StepMonad d Grid
placementGridWithReservations = do
  grid <- agentGrid
  dynamicState <- agentGet
  let reservedTargets =
        [ (pos, reservedUid)
        | (reservedUid, TargetPos pos) <- Set.toList $ pgReservedTargets (dynamicState ^. planGraphL)
        ]
      placeReservations (pos, ruid) currentGrid = gridPlace currentGrid ruid pos
  pure $ foldr placeReservations grid reservedTargets

findFreeGeyser :: (HasObs d, HasPlanGraph d) => StepMonad d (Maybe Unit)
findFreeGeyser = listToMaybe <$> freeGeysers

findFreeGeyserNear :: (HasObs d, HasPlanGraph d) => TilePos -> StepMonad d (Maybe Unit)
findFreeGeyserNear origin = do
  geysers <- freeGeysers
  pure
    $ listToMaybe
      . sortBy (comparing (distSquaredI origin))
      . filter (\geyser -> distSquaredI origin geyser <= 100)
    $ geysers

freeGeysers :: (HasObs d, HasPlanGraph d) => StepMonad d [Unit]
freeGeysers = do
  obs <- agentObs
  graphState <- agentGet
  let reservedTargets = pgReservedTargets (graphState ^. planGraphL)
      assimilatorPositions =
        Set.fromList $ runC $ unitsSelf obs .| unitTypeC ProtossAssimilator .| mapTilePosC
      nexuses = runC $ unitsSelf obs .| unitTypeC ProtossNexus .| mapTilePosC
  pure $
    runC $
      obsUnitsC obs
        .| filterC isGeyser
        .| filterC (\u -> tilePos (u ^. #pos) `Set.notMember` assimilatorPositions)
        .| filterC (\u -> (ProtossAssimilator, TargetUnit u) `Set.notMember` reservedTargets)
        .| filterC
          ( \ug -> not (null nexuses) && 100 >= distSquaredI ug (minimumBy (comparing (distSquaredI ug)) nexuses)
          )

findPlacementTarget ::
  (HasObs d, HasGrid d, HasPlanGraph d) => UnitTypeId -> StepMonad d (Maybe Target)
findPlacementTarget uid
  | uid == ProtossAssimilator = do
      geyser <- findFreeGeyser
      pure $ TargetUnit <$> geyser
  | otherwise = do
      obs <- agentObs
      grid <- placementGridWithReservations
      si <- agentStatic
      pure $ TargetPos <$> findPlacementPos si obs (expandsPos si) grid (heightMap si) uid

findPlacementTargetNear ::
  (HasObs d, HasGrid d, HasPlanGraph d) => UnitTypeId -> TilePos -> StepMonad d (Maybe Target)
findPlacementTargetNear uid origin
  | uid == ProtossAssimilator = do
      geyser <- findFreeGeyserNear origin
      pure $ TargetUnit <$> geyser
  | otherwise = do
      grid <- placementGridWithReservations
      si <- agentStatic
      pure $
        TargetPos
          <$> findPlacementPointInRadius
            grid
            (heightMap si)
            (getFootprint uid)
            origin
            pylonRadius

-- ##################################### UNIT UTILS #####################################################################

getOverWorkersFrom :: [Units.Unit] -> [Units.Unit] -> [Units.Unit]
getOverWorkersFrom buildings workers = concatMap getFrom buildings
 where
  getFrom b
    | unitsToDrop > 0 = take (fromIntegral unitsToDrop) assignedWorkers
    | otherwise = []
   where
    unitsToDrop = b ^. #assignedHarvesters - b ^. #idealHarvesters
    assignedWorkers = filter (unitIsAssignedTo b) workers

unitOrdersToActions :: Observation -> Unit -> [Action]
unitOrdersToActions obs builder =
  case mapMaybe (orderToAction obs builder) (builder ^. #orders) of
    [] -> []
    first : rest -> first : map Queued rest
 where
  orderToAction :: Observation -> Unit -> UnitOrder -> Maybe Action
  orderToAction observation executor order =
    let ability = toEnum' (order ^. #abilityId)
        executors = [executor]
     in case order ^. #maybe'target of
          Just (R.UnitOrder'TargetWorldSpacePos pos) ->
            Just (PointCommand ability executors (toPoint2D pos))
          Just (R.UnitOrder'TargetUnitTag tag) ->
            UnitCommand ability executors <$> getUnit observation tag
          _ ->
            Just (SelfCommand ability executors)
