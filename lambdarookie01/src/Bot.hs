{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PackageImports #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeSynonymInstances #-}

module Bot where

import Actions
import Agent
import AgentBulidUtils
import Army.Army
import ArmyLogic
import BotDynamicState
import Footprint (getFootprint)
import Observation
import SC2.Grid
import SC2.Ids.AbilityId
import SC2.Ids.Deps
import SC2.Ids.Ids
import SC2.Ids.UnitTypeId
import SC2.Proto.Data (Race (..))
import SC2.Proto.Data qualified as Proto
import SC2.Spatial
import SC2.TilePos
import "sc2monad" Utils

import Plan hiding (unitHasOrder)
import PlanM
import SC2.TechTree
import SC2.Utils
import Squad
import Squad.Behavior
import Squad.State
import StepMonad
import Units
  ( Unit
  , closestC
  , isAssimilator
  , isBuilding
  , isMineral
  , runC
  , toEnum'
  , unitIdleC
  , unitTypeC
  )
import Utils

import Conduit
  ( concatC
  , filterC
  , findC
  , headC
  , lengthC
  , mapC
  , runConduitPure
  , sinkList
  , sumC
  , yieldMany
  , (.|)
  )
import Data.Conduit
import Data.Conduit.Combinators qualified as CC
import Data.Function
import Data.Sequence qualified as Seq

import Control.Applicative (Alternative (..))
import Control.Concurrent (forkIO)
import Control.Monad
import Control.Monad.Extra
import Control.Monad.Trans.Maybe
import Control.Monad.Trans.Reader
import Control.Monad.Trans.State
import Control.Monad.Writer.Strict

import Data.Conduit.List qualified as CL
import Data.HashMap.Strict qualified as HashMap
import Data.HashSet qualified as HashSet
import Data.List (isPrefixOf, partition, sortOn)
import Data.Map qualified as Map
import Data.Maybe (fromJust, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)

import Data.Set qualified as Set
import Data.Word (Word32)
import Debug.Trace (trace, traceM)
import Fmt (fmt, (+||), (||+))
import Fmt qualified
import Lens.Micro ((.~), (^.))
import Lens.Micro.Extras (view)
import Proto.S2clientprotocol.Error qualified as E
import StepMonadUtils (agentUnitCost, siUnitRange, withObs)
import System.Random (newStdGen)

import ArmyHeatMap
import Control.Concurrent.STM
import Data.ProtoLens.Message (defMessage)
import Istar
import Proto.S2clientprotocol.Common_Fields qualified as C
import Proto.S2clientprotocol.Raw (DisplayType (..))
import ResourceFlow
  ( CostRate (..)
  , ResourceRate (..)
  , ResourceRateState (..)
  )
import ResourceFlowSM (unitCostRate, updateResourceRateSM)
import SC2.Grid.Core (gridRemove)
import SquadUtils (debugSquad, squadUnits)

deathBall :: [Tech]
-- deathBall = [TechUnit ProtossDarkTemplar, TechUpgrade Darktemplarblinkupgrade]
-- deathBall = [TechUnit ProtossObserver, TechUnit ProtossImmortal]

-- deathBall = [TechUnit ProtossTempest]
deathBall = [TechUnit ProtossColossus]

stepTowardsTechGoal ::
  (HasObs d, HasGrid d, HasPlanGraph d) => [Tech] -> StepMonad d ()
stepTowardsTechGoal goal = do
  (si, abilities) <- agentAsk

  obs <- agentObs
  let currentTechs =
        Set.fromList $
          runC $
            unitsSelf obs
              .| mapC (view #unitType)
              .| mapC (TechUnit . toEnum')
      inProgress =
        Set.fromList $
          runC $
            unitsSelf obs
              .| mapC (view #orders)
              .| concatC
              .| mapC (view #abilityId)
              .| CL.mapMaybe (fmap TechUnit . abilityToUnitSafe traits . toEnum')

      goal' = Set.fromList $ foldl' (\acc x -> acc ++ techPath HashMap.! x) [] goal
      traits = unitTraits si

      availTechs =
        Set.fromList $
          map TechUnit $
            mapMaybe (abilityToUnitSafe traits) (HashMap.foldl' (++) [] abilities)

      needToBuild = goal' `Set.difference` (currentTechs `Set.union` inProgress)
      pathTobuild = Set.toList $ availTechs `Set.intersection` needToBuild
  traceM . fmt $ "goal'" +|| goal' ||+ ""
  traceM . fmt $ "needToBuild" +|| needToBuild ||+ ""
  traceM . fmt $ "currentTechs" +|| currentTechs ||+ ""
  traceM . fmt $ "availTech" +|| availTechs ||+ ""
  traceM . fmt $ "Path towards goal" +|| pathTobuild ||+ ""
  let toBuild = listToMaybe pathTobuild
  case toBuild of
    Just (TechUnit u) -> do
      planned <- expectedCount u
      when (planned == 0) $
        if isUnitStructure u
          then void (planBuild u)
          else void (planTrain u)
    Just (TechUpgrade upgrade) -> do
      let upgradeAbility = researchDeps HashMap.! upgrade
          producer =
            head $
              runC $
                unitsSelf obs
                  -- .| unitIdleC
                  .| unitTypeC (abilityExecutor HashMap.! upgradeAbility)
      issueSelfCommandReserveAware upgradeAbility [producer]
    Nothing -> pure ()
    _ -> error "not implemented"

data BotPhase
  = Opening
  | BuildOrderExecutor PlanNodeRef Observation UnitAbilities
  | BuildArmyAndWin Observation [Tech]

strBotPhase :: BotPhase -> String
strBotPhase (Opening) = "Opening"
strBotPhase (BuildOrderExecutor{}) = "BuildOrderExecutor"
strBotPhase (BuildArmyAndWin{}) = "BuildArmyAndWin Observation"

unitsData :: [Proto.UnitTypeData] -> UnitTraits
unitsData raw =
  HashMap.fromList . runConduitPure $
    yieldMany raw
      .| mapC (\a -> (toEnum' $ a ^. #unitId, a))
      .| sinkList

canAffordCopies :: (HasObs d, HasPlanGraph d) => UnitTypeId -> Int -> StepMonad d Bool
canAffordCopies uid count = do
  obs <- agentObs
  reserved <- agentGetReservedCost
  unitCost <- agentUnitCost uid
  let totalCost = sum (replicate count unitCost)
  pure $ obsResources obs + reserved >= totalCost

issueSelfCommandReserveAware ::
  (HasObs d, HasPlanGraph d) => AbilityId -> [Units.Unit] -> StepMonad d ()
issueSelfCommandReserveAware _ [] = pure ()
issueSelfCommandReserveAware ability executors = do
  si <- agentStatic
  case abilityToUnitSafe (unitTraits si) ability of
    Just uid -> do
      canAfford <- canAffordCopies uid (length executors)
      when canAfford $ command [SelfCommand ability executors]
    Nothing -> command [SelfCommand ability executors]

trainProbes :: (HasObs d, HasPlanGraph d) => StepMonad d ()
trainProbes = do
  obs <- agentObs
  expectedProbes <- expectedCount ProtossProbe
  scheduledProbes <- scheduledCount ProtossProbe
  let units = unitsSelf obs
      assimCount = runConduitPure $ units .| unitTypeC ProtossAssimilator .| lengthC
      nexuses :: [Units.Unit]
      nexuses =
        runC $
          units
            .| unitTypeC ProtossNexus
            .| filterC (\n -> (n ^. #buildProgress) == 1 && null (n ^. #orders))
            .| unitIdleC
      nexusCount = length nexuses
      optimalCount = assimCount * 3 + nexusCount * 16
      tasksToSchedule = min (optimalCount - expectedProbes) (nexusCount - scheduledProbes)
  traceM . fmt $
    "nexuses="
      +|| nexusCount
      ||+ "; optimal:"
      +|| optimalCount
      ||+ "; to schedule.."
      +|| tasksToSchedule
      ||+ ""
  replicateM_ (max 0 tasksToSchedule) (void (planTrain ProtossProbe))

-- `Utils.dbg` ("trainProbes: optCount" ++ show optimalCount ++ " probes: " ++ show probeCount )

intentExpandFull :: (HasPlanGraph d) => StepMonad d PlanNodeRef
intentExpandFull = composeBuildOrder $ do
  nexus <- build ProtossNexus
  pylon <- afterSpawn nexus (buildNear nexus ProtossPylon)
  _assimilator1 <- afterSpawn nexus (buildNear nexus ProtossAssimilator)
  afterSpawn nexus (buildNear nexus ProtossAssimilator)

tryExpand :: (HasObs d, HasPlanGraph d) => StepMonad d ()
tryExpand = do
  obs <- agentObs
  let units = unitsSelf obs
      mineralFields = obsUnitsC obs .| filterC isMineral -- .| filterC (\m -> m ^. #mineralContents > 0)
      countIf :: (a -> Bool) -> [a] -> Int
      countIf p xs = length $ filter p xs

      mineralsOfNexus n =
        runConduitPure $
          mineralFields
            .| filterC (\m -> distSquaredI m n < 15 ^ 2)
            .| mapC (view #mineralContents)
            .| sumC

      nexusesResources =
        runC $
          units
            .| unitTypeC ProtossNexus
            .| filterC ((== 1) . view #buildProgress)
            .| mapC (\n -> (tilePos $ n ^. #pos, mineralsOfNexus n))

      depletingBasesCount = countIf (\(_, m) -> m < 8 * 300) nexusesResources

  lift . traceM . fmt $ "!!!!!!! MINERALFIELDS:  " +|| length (runC mineralFields) ||+ ""
  let Cost minerals vespene = obsResources obs
  when (minerals > 2000 || length nexusesResources - depletingBasesCount < 1) $ do
    lift . traceM . fmt $
      "!!! EXPANDING:  "
        +|| nexusesResources
        ||+ "  depleting: "
        +|| depletingBasesCount
        ||+ " nexues: "
        +|| length nexusesResources
        ||+ ""

    expectedNexuses <- expectedCount ProtossNexus
    when (expectedNexuses == length nexusesResources) $
      void intentExpandFull

reassignIdleProbes :: (HasObs d) => StepMonad d ()
reassignIdleProbes = do
  obs <- agentObs
  let units = unitsSelf obs
      probes = units .| unitTypeC ProtossProbe

      mineralField =
        runConduitPure $
          probes
            .| filterC (\p -> HARVESTGATHERPROBE `elem` map (\o -> toEnum' (o ^. #abilityId)) (p ^. #orders))
            .| mapC
              ( \harvester -> head $ filter (\o -> HARVESTGATHERPROBE == toEnum' (o ^. #abilityId)) (harvester ^. #orders)
              )
            .| mapC (\harvestOrder -> harvestOrder ^. #targetUnitTag)
            .| mapC (getUnit obs)
            .| filterC isJust
            .| mapC fromJust
            .| headC

      harvesters =
        probes
          .| filterC unitIsHarvesting

      nexuses =
        runC $
          unitsSelf obs
            .| unitTypeC ProtossNexus
            .| filterC ((== 1) . view #buildProgress)

      assimilators =
        runC $
          unitsSelf obs
            .| filterC isAssimilator
            .| filterC ((== 1) . view #buildProgress)

      (vespeneHarversters, mineralHarvesters) = partition (unitIsVespeneHarvester assimilators) (runC harvesters)

      (nexusesUnder, nexusesIdeal, nexusesOver) = triPartition (\n -> (n ^. #assignedHarvesters) `compare` (n ^. #idealHarvesters)) nexuses
      (assimUnder, assimIdeal, assimOver) = triPartition (\n -> (n ^. #assignedHarvesters) `compare` (n ^. #idealHarvesters)) assimilators

      idleWorkers = runC $ probes .| unitIdleC

  -- trace ("nexuses: " ++ show (length nexusesUnder, length nexusesIdeal, length nexusesOver)) (return ())
  if not . null $ assimUnder
    then do
      -- trace "staffing assimilators: taking idle + nexuses" (return ())
      let probePool = idleWorkers ++ workersFromOverAssims ++ workersAroundIdealAndOverStaffedNexuses
          workersFromOverAssims = getOverWorkersFrom assimOver vespeneHarversters
          workersAroundIdealAndOverStaffedNexuses =
            runC $
              CL.sourceList mineralHarvesters
                .| filterC (unitIsAssignedToAny (nexusesOver ++ nexusesIdeal)) -- TODO: use manhattan
      command
        [ UnitCommand HARVESTGATHERPROBE [harvester] assimilator
        | (assimilator, harvester) <- zip assimUnder probePool
        ]
    else
      if not . null $ nexusesUnder
        then do
          -- assimilators are staffed, deal with nexuses
          -- trace "staffing nexusesUnder" (return ())
          let probePool = idleWorkers ++ workersFromOverAssims ++ workersAroundOverNexuses
              workersFromOverAssims = getOverWorkersFrom assimOver vespeneHarversters
              workersAroundOverNexuses = getOverWorkersFrom nexusesOver mineralHarvesters
              closestMineralTo :: Units.Unit -> Units.Unit
              closestMineralTo nexus =
                fromJust $
                  runConduitPure $
                    obsUnitsC obs
                      .| filterC isMineral
                      .| findC (\m -> distManhattan (m ^. #pos) (nexus ^. #pos) <= 12)
          command
            [ UnitCommand HARVESTGATHERPROBE [harvester] (closestMineralTo nexus)
            | (nexus, harvester) <- zip nexusesUnder probePool
            ]
        else do
          -- trace "staffing: just idle probes" (return ())
          let closestMineral to = runConduitPure $ obsUnitsC obs .| filterC isMineral .| closestC to
          -- TODO: obsolete, rewrite
          command
            [ UnitCommand HARVESTGATHERPROBE [idle] (fromJust $ mineralField <|> closestMineral idle)
            | idle <- idleWorkers
            ]

buildPylons :: (HasObs d, HasGrid d, HasPlanGraph d) => StepMonad d ()
buildPylons = do
  obs <- agentObs
  expectedPylons <- expectedCount ProtossPylon
  let foodCap = fromIntegral $ obs ^. (#playerCommon . #foodCap) -- `Utils.debug` ("minerals: " ++ show minerals)
      foodUsed = fromIntegral $ obs ^. (#playerCommon . #foodUsed)

      incompletePylonsCount =
        length $
          runC $
            unitsSelf obs
              .| unitTypeC ProtossPylon
              .| filterC (\x -> x ^. #buildProgress < 1)
      orderedPylonsCount =
        length $
          runC $
            unitsSelf obs
              .| unitTypeC ProtossProbe
              .| filterC (unitHasOrder PROTOSSBUILDPYLON)

      expectedFoodCap = 8 * incompletePylonsCount + 8 * orderedPylonsCount
      scheduledPylons = expectedPylons - length (runC (unitsSelf obs .| unitTypeC ProtossPylon))

  -- TODO:
  when (foodCap + expectedFoodCap + 8 * scheduledPylons - foodUsed < 2) $
    void (planBuild ProtossPylon)

debugUnitPos :: StepMonad BotDynamicState ()
debugUnitPos = do
  heatMap <- (^. heatGroundEnemiesL) <$> agentGet
  obs <- agentObs
  debugTexts
    [ (fmt $ "heat:  " +|| gridPixel heatMap (tilePos . view #pos $ c) ||+ "", c ^. #pos)
    | c <- runC $ unitsSelf obs
    ]

  let zLevel = defMessage & C.x .~ 0 & C.y .~ 0 & C.z .~ (1 + 10)
  si <- agentStatic
  debugTexts
    [ (fmt $ "Expand:  " +|| e ||+ "", (toPoint3D . toPoint2D $ e) + zLevel)
    | e <- expandsPos si
    ]

debugSquads :: StepMonad BotDynamicState ()
debugSquads = do
  ds <- agentGet
  (si, _) <- agentAsk
  let regionLookupMap = siRegionLookup si
      squads = armySquads . dsArmy $ ds

  mapM_ debugSquad squads

  squadUnitsList <- mapM squadUnits squads

  -- Pattern matching (u:_) safely extracts the first unit (leader)
  -- only from non-empty squads, preserving squad association.
  let squadAndLeaders = [(u, s) | (s, u : _) <- zip squads squadUnitsList]

  debugTexts
    [ ( fmt $
          "s "
            +|| (u ^. #tag)
            ||+ " at "
            +|| HashMap.lookup (tilePos (u ^. #pos)) regionLookupMap
            ||+ " "
            +|| (u ^. #facing)
            ||+ ""
      , u ^. #pos
      )
    | (u, _s) <- squadAndLeaders
    ]

agentResetGrid :: (HasObs d, HasGrid d) => StepMonad d ()
agentResetGrid =
  {-# SCC "agentResetGrid" #-}
  do
    obs <- agentObs
    gridPlacementStart <- gridFromImage . view (#startRaw . #placementGrid) . gameInfo <$> agentStatic
    gridPathingStart <- gridFromImage . view (#startRaw . #pathingGrid) . gameInfo <$> agentStatic

    let gridMerged = gridMerge pixelIsRamp gridPlacementStart gridPathingStart
        grid' = gridUpdate obs gridMerged

    agentModifyGrid (const grid')

squadAssign :: Squad -> StepMonad BotDynamicState Bool
squadAssign s = do
  canSeek <- squadSeek s
  canExplore <- squadAssignToExplore' s
  return $ canSeek || canExplore

-- | Finds the best target based on proximity and unit type.
findTargetC :: (Monad m) => Unit -> Int -> ConduitT Unit o m (Maybe Unit)
findTargetC leader range = do
  -- 1. Gather all enemies from the source
  allEnemies <- CC.sinkList

  -- 2. Separate them into army units and general enemies
  let armyUnits = filter isArmyUnit allEnemies
      armyInRange = filter (\u -> distSquaredI leader u <= range ^ 2) armyUnits

  -- 3. Apply your targeting logic
  return $
    if not (null armyInRange)
      then runConduitPure $ yieldMany armyInRange .| closestC leader
      else runConduitPure $ yieldMany allEnemies .| closestC leader

squadSeek :: Squad -> StepMonad BotDynamicState Bool
squadSeek squad = case squadState squad of
  -- SSEngage (FSEngageClose _) -> return True
  -- SSEngage (FSEngageFar _) -> return True
  _ ->
    do
      obs <- agentObs
      units <- squadUnits squad
      let leader = head units
      range <- floor <$> siUnitRange leader leader -- TODO: fix second param
      let closestEnemy =
            runConduitPure $
              obsUnitsC obs
                .| CC.filter isEnemy
                -- filter out "fogged" buildings
                .| CC.filter (\x -> (x ^. #displayType) /= Snapshot)
                .| findTargetC leader range
      case closestEnemy of
        Nothing -> return False
        (Just enemy) -> do
          let squad' = squad{squadState = SSEngage (FSEngageFar (enemy ^. #tag))}
          agentModifyArmy (\army -> army{armySquads = replaceSquad squad' (armySquads army)})
          return True

squadAssignToExploreBlind :: Squad -> StepMonad BotDynamicState Bool
squadAssignToExploreBlind squad = do
  si <- agentStatic
  units <- squadUnits squad

  case units of
    [] -> return False
    _ -> do
      command [PointCommand ATTACKATTACK units (toPoint2D (enemyStartLocation si))]
      return True

squadAssignToExplore :: Squad -> StepMonad BotDynamicState Bool
squadAssignToExplore s = do
  isJust <$> runMaybeT (assignSegmented s)
 where
  assignSegmented :: Squad -> MaybeStepMonad BotDynamicState Bool
  assignSegmented squad = do
    ds <- lift agentGet
    si <- lift agentStatic

    regionsById <- MaybeT . pure $ siRegionsResolved si
    regionPathToEnemy <- MaybeT . pure $ siRegionPathToEnemyResolved si
    guard (not (null regionPathToEnemy))

    let allRegions = HashSet.fromList regionPathToEnemy
        usedRegions = HashSet.fromList $ mapMaybe squadAssignedRegion (armySquads (dsArmy ds))
        availableRegionIds = HashSet.toList $ allRegions `HashSet.difference` usedRegions
    lift . traceM . fmt $ "assigning: all regions " +|| allRegions ||+ ""
    lift . traceM . fmt $ "assigning: used regions " +|| usedRegions ||+ ""
    lift . traceM . fmt $ "assigning: availableRegionIds " +|| availableRegionIds ||+ ""

    rid <- MaybeT . pure $ listToMaybe availableRegionIds
    let region = regionsById HashMap.! rid
        squad' = squad{squadState = SSExploreRegion (FSExploreRegion rid region)}
    lift $ agentModifyArmy (\army -> army{armySquads = replaceSquad squad' (armySquads army)})
    pure True

squadAssignToExplore' :: Squad -> StepMonad BotDynamicState Bool
squadAssignToExplore' s = do
  canExplore <- squadAssignToExplore s
  if canExplore then return True else squadAssignToExploreBlind s

agentAssignIdleSquads :: StepMonad BotDynamicState ()
agentAssignIdleSquads = do
  ds <- agentGet
  let army = dsArmy ds
      squads = armySquads army

  fullIdleSquads <- filter isSquadIdle <$> filterM isSquadFull squads
  mapM_ squadAssign fullIdleSquads

agentTryEngage :: StepMonad BotDynamicState ()
agentTryEngage = do
  ds <- agentGet
  let army = dsArmy ds
      squads = armySquads army

  mapM_ squadSeek squads

agentArmyControl :: StepMonad BotDynamicState ()
agentArmyControl = do
  agentAssignIdleSquads
  agentTryEngage
  ds <- agentGet
  let army = dsArmy ds
      squads = armySquads army
  squads' <- mapM processSquad squads
  agentModifyArmy (\current -> current{armySquads = squads'})

data Env = Env
  { chokeQueue :: TQueue ()
  , chokeVar :: TVar (Maybe AsyncStaticInfo)
  }

makeEnv :: IO Env
makeEnv = do
  queue <- newTQueueIO
  var <- newTVarIO Nothing
  pure $ Env queue var

startChokeWorker :: Env -> Grid -> TilePos -> TilePos -> IO ()
startChokeWorker env grid startPos enemyPos =
  void . forkIO . forever $ do
    atomically $ readTQueue (chokeQueue env)
    let !(rays, gridChoked) = findAllChokePoints grid
        !regions = gridSegment gridChoked
        !regionsById = HashMap.fromList regions
        !regionLookup = complementRegionLookup (buildRegionLookup regions) (foldl' (++) [] rays)
        !regionGraph = buildRegionGraph regions regionLookup
        !pathToEnemy =
          maybe
            []
            (\(startRegion, enemyRegion) -> regionGraphBfs regionGraph startRegion enemyRegion)
            ((,) <$> HashMap.lookup startPos regionLookup <*> HashMap.lookup enemyPos regionLookup)
        !result =
          AsyncStaticInfo
            { asiRegionGraph = regionGraph
            , asiRegionLookup = regionLookup
            , asiRegions = regionsById
            , asiRegionPathToEnemy = pathToEnemy
            }
    atomically $ writeTVar (chokeVar env) (Just result)

data BotAgent
  = BotAgent
      { botPhase :: BotPhase
      , botStaticInfo :: StaticInfo
      , botDynState :: BotDynamicState
      , botEnv :: Env
      }
  | EmptyBotAgent

makeDynamicState :: Observation -> Grid -> IO BotDynamicState
makeDynamicState obs grid = do
  gen <- newStdGen
  return $
    BotDynamicState
      obs
      grid
      (Cost 0 0)
      gen
      emptyArmy
      emptyPlanGraph
      (ResourceRateState Seq.empty (ResourceRate (CostRate 0 0) (CostRate 0 0)))
      (istarEmpty grid)

actionErrorToPending :: Proto.ActionError -> Maybe PendingActionError
actionErrorToPending err =
  if rawTag == 0 || rawAbility == 0
    then Nothing
    else Just (PendingActionError (fromIntegral rawTag) (toEnum' (fromIntegral rawAbility)))
 where
  rawTag = err ^. #unitTag
  rawAbility = err ^. #abilityId

formatActionError :: Proto.ActionError -> String
formatActionError err =
  fmt $
    "{unitTag="
      +|| rawTag
      ||+ ", abilityId="
      +|| rawAbility
      ||+ " ("
      +|| Fmt.build abilityName
      ||+ "), result="
      +|| fromEnum rawResult
      ||+ " ("
      +|| Fmt.build resultName
      ||+ ")}"
 where
  rawTag = err ^. #unitTag
  rawAbility = err ^. #abilityId
  rawResult = err ^. #result
  abilityName =
    if rawAbility == 0 then "UnknownAbility" else show (toEnum' (fromIntegral rawAbility) :: AbilityId)
  resultName = show (rawResult :: E.ActionResult)

formatActionErrors :: [Proto.ActionError] -> String
formatActionErrors errs = show (map formatActionError errs)

trainMassUnit :: UnitTypeId -> StepMonad BotDynamicState ()
trainMassUnit uid = unlessM isFullLimit $ do
  ds <- agentGet
  obs <- agentObs
  si <- agentStatic
  urate <- unitCostRate uid
  let income = incomeRate . rate . dsResourceRateState $ ds
      spent = consumptionRate . rate . dsResourceRateState $ ds
      quota = income - spent
      ability = unitToAbility (unitTraits si) uid
      producerType = abilityExecutor HashMap.! ability

  let producerTarget =
        targetProducerCount
          quota
          urate
          ( 4
              * length
                ( runC $
                    unitsSelf obs
                      .| unitTypeC ProtossNexus
                      .| filterC ((== 1) . view #buildProgress)
                )
          )
      producersLen =
        (length $ runC $ unitsSelf obs .| unitTypeC producerType)
          + ( length $
                runC $
                  unitsSelf obs
                    .| unitTypeC ProtossProbe
                    .| filterC (\u -> unitHasOrder (unitToAbility (unitTraits si) producerType) u)
            )
      producersIdle =
        runC $
          unitsSelf obs .| unitTypeC producerType .| filterC ((== 1) . view #buildProgress) .| unitIdleC
      scheduledTrains =
        length
          [ ()
          | node <- Map.elems (pgNodes (dsPlanGraph ds))
          , pnStatus node `elem` [NodePending, NodeActive]
          , TrainUnit plannedUnit _ <- [pnProgram node]
          , plannedUnit == uid
          ]

  traceM . fmt $ "!!! TRAIN MAX: CAN BUILD " +|| producerTarget ||+ " " +|| uid ||+ ""
  traceM . fmt $ "!!! BUILD PRODUCERS:  " +|| producersLen ||+ " " +|| uid ||+ ""
  if producerTarget > producersLen
    then do
      expectedProducers <- expectedCount producerType
      mapM_ (const (void (planBuild producerType))) [expectedProducers + 1 .. producerTarget]
    -- spent minerals
    else
      mapM_ (const (void (planTrain uid))) [1 .. max 0 (length producersIdle - scheduledTrains)]

targetProducerCount :: CostRate -> CostRate -> Int -> Int
targetProducerCount quota unitRate producerCap =
  case resourceTargets of
    [] -> max 0 producerCap
    _ -> min (max 0 producerCap) (max 0 (ceiling (minimum resourceTargets)))
 where
  resourceTargets =
    [ mineralRate quota / mineralRate unitRate
    | mineralRate unitRate > 0
    ]
      ++ [ gasRate quota / gasRate unitRate
         | gasRate unitRate > 0
         ]

agentUpdateGridIfNeeded :: (HasGrid d, HasObs d) => Observation -> StepMonad d ()
agentUpdateGridIfNeeded oldObs = do
  newObs <- agentObs
  let buildingsHashMap obs = HashMap.fromList $ runC $ obsUnitsC obs .| filterC isBuilding .| mapC (\u -> (view #tag u, u))
      newBuildings = buildingsHashMap newObs
      oldBuildings = buildingsHashMap oldObs
      destroyed = HashMap.difference oldBuildings newBuildings
      emerged = HashMap.difference newBuildings oldBuildings
      addBuildings bs g = foldl' (\acc u -> gridPlace acc (toEnum' $ u ^. #unitType) (tilePos u)) g bs
      removeBuildings bs g = foldl' (\acc u -> gridRemove acc (toEnum' $ u ^. #unitType) (tilePos u)) g bs

  agentModifyGrid (\g -> g & addBuildings emerged & removeBuildings destroyed)

instance Agent BotAgent where
  makeAgent ::
    BotAgent ->
    Word32 ->
    Proto.ResponseGameInfo ->
    Proto.ResponseData ->
    Proto.ResponseObservation ->
    IO BotAgent
  makeAgent _ playerId gi gameDataResp obs0 = do
    let heightMap = gridFromImage $ gi ^. #startRaw . #terrainHeight
        obsRaw = obs0 ^. #observation
        unitTraits = unitsData $ gameDataResp ^. #units
        gridPlacement = gridFromImage $ gi ^. #startRaw . #placementGrid
        gridPathing = gridFromImage $ gi ^. #startRaw . #pathingGrid
        gridPathingClean = removeMark gridPathing (getFootprint ProtossNexus) (tilePos nexusPos)
        grid = gridMerge pixelIsRamp gridPlacement gridPathing
        nexusPos = view #pos $ head $ runC $ unitsSelf obsRaw .| unitTypeC ProtossNexus
        -- TODO: sort expands based on region connectivity: closest is not always the next one
        expansionDistances = gridDistances grid (tilePos nexusPos)
        expands = sortOn (\pos -> Map.findWithDefault 0 pos expansionDistances) $ findExpands obsRaw grid heightMap
        enemyStart = toTilePos $ enemyBaseLocation gi obsRaw

        playerInfos = gi ^. #playerInfo
        playerGameInfo = head $ filter (\gi -> gi ^. #playerId == playerId) playerInfos

        si = StaticInfo gi playerGameInfo unitTraits heightMap expands (tilePos nexusPos) enemyStart Nothing

    env <- makeEnv
    startChokeWorker env gridPathingClean (tilePos nexusPos) enemyStart
    atomically $ writeTQueue (chokeQueue env) ()

    traceM $ "+++ EXPANDPOSITIONS: " ++ show expands
    traceM $ "+++ EXPANDDIST: " ++ show expansionDistances
    traceM "create ds"
    dynamicState <- makeDynamicState obsRaw grid
    traceM "created ds"
    return $ BotAgent Opening si dynamicState env

  agentRace _ = Protoss

  agentStep EmptyBotAgent _ _ = error ("agent FSM broken")
  agentStep (BotAgent phase si ds env) obs abilities = do
    asyncResult <- readTVarIO (chokeVar env)
    let errors = obs ^. #actionErrors
        obsRaw = obs ^. #observation
        pendingErrors = mapMaybe actionErrorToPending errors
        si' = maybe si (\result -> si{siAsyncStaticInfo = Just result}) asyncResult
        (phase', plan, ds') =
          runStepM
            si'
            abilities
            ds{dsObs = obsRaw}
            (agentStepPhase phase >>= (\r -> updateResourceRateSM (botCommands plan) >> pure r))

        tracedResult = (BotAgent{botPhase = phase', botStaticInfo = si', botDynState = ds', botEnv = env}, plan)
    -- frameCost = sum $ mapMaybe (actionCostSafe si') (botCommands plan)

    -- traceM $ "!!! COMMANDS: " <> show commands
    -- traceM $
    --   "!!! actions: "
    --     <> (show $ botCommands plan)
    --     <> " income "
    --     <> (show $ obsResources obsRaw)
    traceM . fmt $ "!!! RESOURCE COLLECTION RATE: " +|| rate (dsResourceRateState ds') ||+ ""
    unless (null errors) $
      traceM $
        "!!! action errors: " <> formatActionErrors errors
    traceM $ "!!! actions: " <> show (obs ^. #actions)
    pure tracedResult

agentStepPhase :: BotPhase -> StepMonad BotDynamicState BotPhase
agentStepPhase Opening =
  {-# SCC "agentStep:Opening" #-}
  do
    obs <- agentObs

    agentModifyGrid (gridUpdate obs)
    void (planTrain ProtossProbe)
    rootToMonitor <-
      composeBuildOrder $ do
        startPylon <- build ProtossPylon
        _ <- afterSpawn startPylon (build ProtossAssimilator)
        gateway <- afterComplete startPylon (build ProtossGateway)
        _ <- afterSpawn gateway (build ProtossAssimilator)
        afterComplete gateway (build ProtossCyberneticsCore)
    -- expansionNexus <- afterSpawn core (build ProtossNexus)
    -- afterSpawn expansionNexus (buildNear expansionNexus ProtossPylon)
    return $ BuildOrderExecutor rootToMonitor obs (HashMap.fromList [])
agentStepPhase (BuildOrderExecutor rootToMonitor obsPrev abilitiesPrev) =
  {-# SCC "agentStep:BuildOrderExecutor" #-}
  do
    debugUnitPos
    agentUpdateGridIfNeeded obsPrev
    reassignIdleProbes
    stepIstar
    obs <- agentObs
    abilities <- agentAbilities
    buildPylons
    trainProbes
    outcomes <- runPlanGraph
    case Map.lookup rootToMonitor outcomes of
      Just PlanFailed -> do
        traceM . fmt $ "[build-order] BUILD ORDER EXECUTOR PHASE FAILURE : " +|| rootToMonitor ||+ ""
        pure (BuildArmyAndWin obs deathBall)
      Just PlanCompleted -> do
        seenEnemies <- istarSeenEnemies <$> getIstar
        traceM . fmt $ "[bot] BUILD ORDER EXECUTOR PHASE PlanCompleted : "
        traceM . fmt $ "[bot] SEEN ENEMIES " +|| seenEnemies ||+ ""

        pure (BuildArmyAndWin obs deathBall)
      _ -> pure (BuildOrderExecutor rootToMonitor obs abilities)
agentStepPhase (BuildArmyAndWin obsPrev deathBall) =
  {-# SCC "agentStep:BuildArmyAndWin" #-}
  do
    obs <- agentObs
    -- if new buildings spawned / destroyed / encountered - reset it
    agentUpdateGridIfNeeded obsPrev
    agentUpdateArmy obsPrev
    -- debugSquads
    stepIstar
    debugUnitPos
    reassignIdleProbes
    tryExpand
    agentArmyControl
    stepTowardsTechGoal deathBall
    buildPylons
    trainMassUnit ProtossStalker
    trainProbes
    _ <- runPlanGraph
    -- when (unitsChanged obs obsPrev) $ do
    --  agentPut (obs, gridUpdate obs (gridFromImage $ gameInfo si ^. (#startRaw . #placementGrid))) -- >> command [Chat $ pack "grid updated"]

    return $ BuildArmyAndWin obs deathBall
