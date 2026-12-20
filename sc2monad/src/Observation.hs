{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Observation
  ( Observation
  , addOrder
  , addUnit
  , gridUpdate
  , unitsSelf
  , unitsNew
  , getUnit
  , buildingsSelfChanged
  , findNexus
  , getNexus
  , enemyBaseLocation
  , obsResources
  , Cost (..)
  , obsUnitsC
  , clusterUnits
  , findExpands
  )
where

import Actions (Action (..), UnitTag)
import Footprint
import SC2.Grid
import SC2.Grid.Algo
import SC2.Ids.AbilityId
import SC2.Ids.UnitTypeId
import SC2.Proto.Data (Alliance (..), Point2D)
import SC2.Proto.Data qualified as Proto
import SC2.Spatial
import SC2.Spatial qualified as Spatial
import SC2.TilePos
import Units
import Utils

import Conduit
import Data.Function (on)
import Data.List (groupBy, sortOn)
import Data.Map qualified as Map
import Data.Maybe (fromJust, mapMaybe)
import Data.ProtoLens
import Lens.Micro
import Lens.Micro.Extras (view)
import Safe (headMay)

import Lens.Micro ((^.))
import SC2.Proto.Data (Point, Point2D, Unit)

type Observation = Proto.Observation

addOrder :: UnitTag -> Action -> Observation -> Observation
addOrder unitTag act obs =
  obs
    & #rawData
    . Proto.units
    . traverse
    . filtered (\unit -> unit ^. #tag == unitTag)
    . #orders
    %~ addSimulatedOrder
 where
  addSimulatedOrder orders
    | isQueued act || any (\existing -> existing ^. #progress < 0) orders = orders ++ [order act]
    | otherwise = [order act]

  isQueued (Queued _) = True
  isQueued _ = False

  order :: Action -> UnitOrder
  order (Queued action) = order action
  order (PointCommand ability _ targetPoint) =
    defMessage
      & #abilityId
      .~ fromEnum' ability
      & #targetWorldSpacePos
      .~ toPoint3D targetPoint -- TODO: in actions, it somehow works without conversion
      & #progress
      .~ -1
  order (UnitCommand ability _ targetUnit) =
    defMessage
      & #abilityId
      .~ fromEnum' ability
      & #targetUnitTag
      .~ (targetUnit ^. #tag)
      & #progress
      .~ -1
  order (SelfCommand ability _) = defMessage & #abilityId .~ fromEnum' ability & #progress .~ -1

addUnit :: UnitTypeId -> Observation -> Observation
addUnit unitType obs =
  obs & #rawData . Proto.units %~ (unit unitType :)
 where
  unit :: UnitTypeId -> Units.Unit
  unit t = defMessage & #unitType .~ fromEnum' t & #buildProgress .~ -1 -- TODO: add target & progress

gridUpdate :: Observation -> Grid -> Grid
gridUpdate obs grid = foldl' (\acc u -> gridPlace acc (toEnum' $ u ^. #unitType) (tilePos $ u ^. #pos)) grid units
 where
  units = runC $ obsUnitsC obs .| filterC (\u -> isBuilding u || isMineral u)

buildingsSelfChanged :: Observation -> Observation -> Bool
buildingsSelfChanged obs obsPrev = blen obs /= blen obsPrev || blen obs == 1 -- `Utils.dbg` (show (obs ^. #gameLoop) ++ " " ++ (show (obsPrev ^. #gameLoop))) where
 where
  blen obs = length . runC $ unitsSelf obs .| filterC isBuilding .| filterC (\u -> u ^. #buildProgress > 0)

unitsNew :: Observation -> Observation -> [Unit]
unitsNew obs obsPrev = filter notInPrev (runC $ unitsSelf obs)
 where
  notInPrev u = (u ^. #tag) `notElem` map (^. #tag) unitsPrev
  unitsPrev = runC $ unitsSelf obsPrev

getUnit :: Observation -> UnitTag -> Maybe Unit
getUnit obs utag =
  headMay $
    runC $
      obsUnitsC obs .| filterC (\u -> u ^. #tag == utag) .| filterC (\u -> u ^. #tag == utag)

unitsSelf :: Observation -> ConduitT a Unit Identity ()
unitsSelf obs = obsUnitsC obs .| allianceC Self

-- TODO: it's redundant it's fixed on the grid level by adding '.' around resources
findExpandPosInCluster :: Grid -> Grid -> [Units.Unit] -> Maybe TilePos
findExpandPosInCluster grid heightMap cluster =
  bfsRes $
    gridBfs
      grid
      (tilePos . view #pos . head $ cluster)
      (getAllNeighbors grid)
      canPlaceDist69
      (const (const False))
 where
  -- clusterTiles = tilePos . view #pos <$> cluster
  canPlaceDist69 _ p =
    all (\c -> distSquaredI p c >= 7 * 7 && distSquaredI p c < 9 * 9) cluster
      && canPlaceBuilding grid heightMap p (getFootprint ProtossNexus)

findExpands :: Observation -> Grid -> Grid -> [TilePos]
findExpands obs grid heights = mapMaybe (findExpandPosInCluster grid heights) clusteredUnits
 where
  resourceFields = runC $ obsUnitsC obs .| filterC (\x -> isMineral x || isGeyser x)
  marked = dbscan 10 2 resourceFields
  clusters = groupBy ((==) `on` snd) $ sortOn snd $ Map.toList marked
  clusteredUnits = map (map fst) clusters

obsUnitsC :: Observation -> ConduitT i Unit Identity ()
obsUnitsC obs = yieldMany (obs ^. (#rawData . #units))

findNexus :: Observation -> Maybe Proto.Unit
findNexus obs = headMay $ runC $ unitsSelf obs .| unitTypeC ProtossNexus

getNexus :: Observation -> Proto.Unit
getNexus = fromJust . findNexus

enemyBaseLocation :: Proto.ResponseGameInfo -> Observation -> Point2D
enemyBaseLocation gi obs = head $ filter notCloseToNexus enemyBases
 where
  nexus = getNexus obs
  notCloseToNexus p = Spatial.distSquaredI p nexus > 1
  enemyBases = gi ^. (#startRaw . #startLocations)

-- TODO: move to a separate file
data Cost = Cost {mineralCost :: Int, gasCost :: Int}
  deriving (Show, Eq, Ord)

instance Num Cost where
  a + b = Cost (mineralCost a + mineralCost b) (gasCost a + gasCost b)
  a - b = Cost (mineralCost a - mineralCost b) (gasCost a - gasCost b)
  a * b = Cost (mineralCost a * mineralCost b) (gasCost a * gasCost b)
  negate (Cost mc gc) = Cost (-mc) (-gc)
  abs (Cost mc gc) = Cost (abs mc) (abs gc)
  signum (Cost mc gc) = Cost (signum mc) (signum gc)
  fromInteger n = Cost (fromInteger n) (fromInteger n)

obsResources :: Observation -> Cost
obsResources obs = Cost minerals vespene
 where
  minerals = fromIntegral $ obs ^. (#playerCommon . #minerals) -- `Utils.debug` ("minerals: " ++ show minerals)
  vespene = fromIntegral $ obs ^. (#playerCommon . #vespene)

-- dbscanUnits :: Enum p => Observation -> p -> [[(Unit, PointLabel)]]
clusterUnits :: Observation -> UnitTypeId -> [[Unit]]
clusterUnits obs uid = map fst <$> groupBy ((==) `on` snd) (Map.toList $ dbscan 10.0 1 units)
 where
  units = runC $ obsUnitsC obs .| unitTypeC uid
