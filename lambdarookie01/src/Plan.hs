{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Plan
  ( PlanOutcomeStore
  , PlanGraph (..)
  , emptyPlanGraph
  , PlanNode (..)
  , PlanNodeRef (..)
  , PlanNodeStatus (..)
  , NodeProgram (..)
  , BuildStructurePhase (..)
  , TrainUnitPhase (..)
  , EdgeTrigger (..)
  , HasPlanGraph (..)
  , runPlanGraph
  , BuildOrder
  , BuildOrderProgram
  , composeBuildOrder
  , submitBuildOrder
  , cancelPlanNodes
  , build
  , buildNear
  , afterIssue
  , afterSpawn
  , afterComplete
  , planBuild
  , planTrain
  , expectedCount
  , agentCanAfford
  , agentCanAffordWith
  , agentGetReservedCost
  , PlanStatus (..)
  , PendingActionError (..) -- TODO: fix or remove
  , scheduledCount
  ) where

import Actions (Action (PointCommand, SelfCommand, UnitCommand), UnitTag)
import AgentBulidUtils
import Conduit (filterC, findC, runConduitPure, (.|))
import Control.Monad (unless, void, when)
import Control.Monad.State.Strict (State, get, modify', put, runState)
import Data.Functor ((<&>))
import Data.HashMap.Strict qualified as HashMap
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromJust, isJust, isNothing, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Word (Word32)
import Debug.Trace (trace, traceM)
import Fmt (fmt, (+||), (||+))
import Fmt qualified
import Footprint (getFootprint)
import Lens.Micro (Lens', (%~), (.~), (^.))
import Lens.Micro.Extras
import Observation
  ( Cost (..)
  , getUnit
  , obsResources
  , unitsSelf
  )
import SC2.Grid
  ( addMark
  , removeMark
  )
import SC2.Ids.AbilityId
import SC2.Ids.UnitTypeId
  ( UnitTypeId (ProtossAssimilator, ProtossProbe, ProtossPylon)
  )
import SC2.Spatial
import SC2.TechTree (abilityExecutor, unitToAbility)
import SC2.TilePos
import StepMonad
import StepMonadUtils (abilityAvailableForUnit, agentUnitCost)
import Target (Target (..))
import Units (Unit, runC, unitIdleC, unitOrders, unitTypeC)

data PlanStatus
  = PlanRunning
  | PlanCompleted
  | PlanFailed
  | PlanNeedsPrerequisite UnitTypeId
  deriving (Eq, Show)

data BuildStructurePhase
  = BSReserving
  | BSWaitResources Cost
  | BSGathering Cost
  | BSMove Cost UnitTag Target Word32
  | BSIssued Cost UnitTag Target Word32
  | -- builder, unit, startFrame, distance
    BSAccepted UnitTag Target Word32 Word32
  | BSMonitoring UnitTag Target
  deriving (Show)

data TrainUnitPhase
  = TUWaiting Int
  | TUGathering Cost Int
  | TUAwaitSpawn UnitTag Int
  deriving (Show)

data EdgeTrigger
  = AfterIssue
  | AfterSpawn
  | AfterComplete
  deriving (Eq, Show)

data IntentPhase
  = PhaseIssued
  | PhaseSpawned
  | PhaseCompleted

newtype PlanNodeRef = PlanNodeRef Int
  deriving (Eq, Ord, Show)

data PlanNodeStatus
  = NodePending
  | NodeActive
  | NodeCompleted
  | NodeFailed
  deriving (Eq, Show)

data NodeProgram
  = ProgramEmpty
  | BuildStructure UnitTypeId BuildStructurePhase
  | TrainUnit UnitTypeId TrainUnitPhase
  deriving (Show)

data PlanNode = PlanNode
  { pnRef :: PlanNodeRef
  , pnDependencies :: [(PlanNodeRef, EdgeTrigger)]
  , pnAnchor :: Maybe PlanNodeRef
  , pnStatus :: PlanNodeStatus
  , pnProgram :: NodeProgram
  }
  deriving (Show)

data PlanGraph = PlanGraph
  { pgNextRef :: Int
  , pgNodes :: Map PlanNodeRef PlanNode
  }

emptyPlanGraph :: PlanGraph
emptyPlanGraph = PlanGraph 0 Map.empty

newtype BuildOrderProgram a = BuildOrderProgram (State (Int, [PlanNode]) a)
  deriving (Functor, Applicative, Monad)

type BuildOrder = (PlanNode, [PlanNode])

-- A single tick is a small transition algebra: stay blocked until next frame,
-- continue immediately in the current frame, finish, or request a prerequisite.
-- This fits behavior-tree style sequence/fallback composition better than Monad.
data StepResult next
  = StepBlock next
  | StepContinue next
  | StepStarted TilePos next
  | StepDone PlanStatus next (Maybe TilePos)
  | StepNeed UnitTypeId

instance Functor StepResult where
  fmap f result =
    case result of
      StepBlock next -> StepBlock (f next)
      StepContinue next -> StepContinue (f next)
      StepStarted pos next -> StepStarted pos (f next)
      StepDone status next result -> StepDone status (f next) result
      StepNeed uid -> StepNeed uid

type IntentStepResult = StepResult NodeProgram
type BuildPhaseStepResult = StepResult BuildStructurePhase
type TrainPhaseStepResult = StepResult TrainUnitPhase

data PendingActionError = PendingActionError
  { paeUnitTag :: UnitTag
  , paeAbilityId :: AbilityId
  }
  deriving (Eq, Show)

type PlanOutcomeStore = Map PlanNodeRef PlanStatus

class HasPlanGraph d where
  planGraphL :: Lens' d PlanGraph
  reservedCostL :: Lens' d Cost

agentCanAffordWith :: (HasObs d, HasPlanGraph d) => Cost -> UnitTypeId -> StepMonad d Bool
agentCanAffordWith localReserved uid = do
  obs <- agentObs
  reserved <- agentGetReservedCost
  cost <- agentUnitCost uid
  pure $ obsResources obs + reserved + localReserved >= cost

agentCanAfford :: (HasObs d, HasPlanGraph d) => UnitTypeId -> StepMonad d Bool
agentCanAfford = agentCanAffordWith (Cost 0 0)

agentGetReservedCost :: (HasPlanGraph d) => StepMonad d Cost
agentGetReservedCost = agentGet <&> (^. reservedCostL)

agentModifyReservedCost :: (HasPlanGraph d) => (Cost -> Cost) -> StepMonad d ()
agentModifyReservedCost f = agentModify (reservedCostL %~ f)

buildStartTimeoutFrames :: Word32
buildStartTimeoutFrames = 16 * 20

maxNodeTransitionsPerFrame :: Int
maxNodeTransitionsPerFrame = 8

composeBuildOrder :: BuildOrderProgram a -> BuildOrder
composeBuildOrder (BuildOrderProgram builder) =
  let (_, (nextRef, nodes)) = runState builder (0, [])
      rootRef = PlanNodeRef nextRef
      root =
        PlanNode
          { pnRef = rootRef
          , pnDependencies = [(pnRef node, AfterComplete) | node <- nodes]
          , pnAnchor = Nothing
          , pnStatus = NodePending
          , pnProgram = ProgramEmpty
          }
   in (root, nodes)

build :: UnitTypeId -> BuildOrderProgram PlanNodeRef
build = addBuildOrderNode Nothing

buildNear :: PlanNodeRef -> UnitTypeId -> BuildOrderProgram PlanNodeRef
buildNear anchor = addBuildOrderNode (Just anchor)

addBuildOrderNode :: Maybe PlanNodeRef -> UnitTypeId -> BuildOrderProgram PlanNodeRef
addBuildOrderNode anchor uid = BuildOrderProgram $ do
  (nextId, nodes) <- get
  let ref = PlanNodeRef nextId
      node =
        PlanNode
          { pnRef = ref
          , pnDependencies = []
          , pnAnchor = anchor
          , pnProgram = BuildStructure uid BSReserving
          , pnStatus = NodePending
          }
  put (nextId + 1, nodes ++ [node])
  pure ref

afterIssue ::
  PlanNodeRef ->
  BuildOrderProgram PlanNodeRef ->
  BuildOrderProgram PlanNodeRef
afterIssue = startAfter AfterIssue

afterSpawn ::
  PlanNodeRef ->
  BuildOrderProgram PlanNodeRef ->
  BuildOrderProgram PlanNodeRef
afterSpawn = startAfter AfterSpawn

afterComplete ::
  PlanNodeRef ->
  BuildOrderProgram PlanNodeRef ->
  BuildOrderProgram PlanNodeRef
afterComplete = startAfter AfterComplete

startAfter ::
  EdgeTrigger ->
  PlanNodeRef ->
  BuildOrderProgram PlanNodeRef ->
  BuildOrderProgram PlanNodeRef
startAfter trigger parent action = do
  child <- action
  BuildOrderProgram $ modify' $ \(nextId, nodes) ->
    ( nextId
    , map
        ( \node ->
            if pnRef node == child
              then
                node
                  { pnDependencies =
                      pnDependencies node ++ [(parent, trigger)]
                  }
              else node
        )
        nodes
    )
  pure child

submitBuildOrder ::
  (HasPlanGraph d) =>
  BuildOrder ->
  StepMonad d PlanNodeRef
submitBuildOrder (rootNode, buildOrder) = do
  graph <- agentGet <&> (^. planGraphL)
  let templateNodes = buildOrder ++ [rootNode]
      nextRef = pgNextRef graph
  let refs =
        [PlanNodeRef ref | ref <- [nextRef .. nextRef + length templateNodes - 1]]
      refMap = Map.fromList (zip (map pnRef templateNodes) refs)
      remap ref = refMap Map.! ref
      install node =
        node
          { pnRef = remap (pnRef node)
          , pnDependencies = [(remap ref, edge) | (ref, edge) <- pnDependencies node]
          , pnAnchor = remap <$> pnAnchor node
          }
      nodes = map install templateNodes
      graph' =
        graph
          { pgNextRef = nextRef + length nodes
          , pgNodes = foldl' (\current node -> Map.insert (pnRef node) node current) (pgNodes graph) nodes
          }
  agentModify (planGraphL .~ graph')
  pure (remap (pnRef rootNode))

cancelPlanNodes :: (HasGrid d, HasPlanGraph d) => [PlanNodeRef] -> StepMonad d ()
cancelPlanNodes refs = do
  graph <- agentGet <&> (^. planGraphL)
  mapM_
    ( \ref ->
        case Map.lookup ref (pgNodes graph) of
          Just node | pnStatus node == NodeActive -> cleanupNodeProgram (pnProgram node)
          _ -> pure ()
    )
    refs
  agentModify
    ( planGraphL
        %~ \current -> current{pgNodes = foldr Map.delete (pgNodes current) refs}
    )

planBuild :: (HasPlanGraph d) => UnitTypeId -> StepMonad d PlanNodeRef
planBuild uid = insertPlanNode Nothing [] (BuildStructure uid BSReserving)

planTrain :: (HasObs d, HasPlanGraph d) => UnitTypeId -> StepMonad d PlanNodeRef
planTrain uid = do
  targetCount <- (+ 1) <$> expectedCount uid
  insertPlanNode Nothing [] (TrainUnit uid (TUWaiting targetCount))

insertPlanNode ::
  (HasPlanGraph d) =>
  Maybe PlanNodeRef ->
  [(PlanNodeRef, EdgeTrigger)] ->
  NodeProgram ->
  StepMonad d PlanNodeRef
insertPlanNode anchor dependencies program = do
  graph <- agentGet <&> (^. planGraphL)
  let ref = PlanNodeRef (pgNextRef graph)
      node = PlanNode ref dependencies anchor NodePending program
  agentModify
    ( planGraphL
        .~ graph
          { pgNextRef = pgNextRef graph + 1
          , pgNodes = Map.insert ref node (pgNodes graph)
          }
    )
  pure ref

scheduledCount :: (HasPlanGraph d) => UnitTypeId -> StepMonad d Int
scheduledCount uid = do
  graph <- agentGet <&> (^. planGraphL)
  pure $
    length
      [ ()
      | node <- Map.elems (pgNodes graph)
      , pnStatus node `elem` [NodePending, NodeActive]
      , nodeContributes (pnProgram node)
      ]
 where
  nodeContributes program =
    case program of
      ProgramEmpty -> False
      BuildStructure unitType phase ->
        unitType == uid
          && case phase of
            BSMonitoring{} -> False
            _ -> True
      TrainUnit unitType _ -> unitType == uid

expectedCount :: (HasObs d, HasPlanGraph d) => UnitTypeId -> StepMonad d Int
expectedCount uid = do
  obs <- agentObs
  scheduled <- scheduledCount uid
  let observed = length $ runC $ unitsSelf obs .| unitTypeC uid
  pure (observed + scheduled)

releaseLandTarget :: (HasGrid d) => UnitTypeId -> Target -> StepMonad d ()
releaseLandTarget uid (TargetPos pos) =
  agentModifyGrid (\grid -> removeMark grid (getFootprint uid) pos)
releaseLandTarget _ (TargetUnit _) = pure ()

cleanupNodeProgram :: (HasGrid d, HasPlanGraph d) => NodeProgram -> StepMonad d ()
cleanupNodeProgram ProgramEmpty = pure ()
cleanupNodeProgram (BuildStructure uid phase) =
  case phase of
    BSReserving -> pure ()
    BSWaitResources cost -> agentModifyReservedCost (+ cost)
    BSGathering cost -> agentModifyReservedCost (+ cost)
    BSMove cost _ _ _ -> agentModifyReservedCost (+ cost)
    BSIssued cost _ target _ -> do
      agentModifyReservedCost (+ cost)
      releaseLandTarget uid target
    BSAccepted _ target _ _ -> releaseLandTarget uid target
    BSMonitoring _ _ -> pure ()
cleanupNodeProgram (TrainUnit _ phase) =
  case phase of
    TUWaiting _ -> pure ()
    -- Training reserve is released eagerly when the train command is issued.
    TUGathering _ _ -> pure ()
    TUAwaitSpawn _ _ -> pure ()

stepBlockResult :: next -> StepMonad d (StepResult next)
stepBlockResult = pure . StepBlock

stepContinueResult :: next -> StepMonad d (StepResult next)
stepContinueResult = pure . StepContinue

stepStartedResult :: TilePos -> next -> StepMonad d (StepResult next)
stepStartedResult pos = pure . StepStarted pos

stepDoneResult :: next -> PlanStatus -> Maybe TilePos -> StepMonad d (StepResult next)
stepDoneResult next status = pure . StepDone status next

stepNeedResult :: UnitTypeId -> StepMonad d (StepResult next)
stepNeedResult = pure . StepNeed

triggerPhase :: EdgeTrigger -> IntentPhase
triggerPhase AfterIssue = PhaseIssued
triggerPhase AfterSpawn = PhaseSpawned
triggerPhase AfterComplete = PhaseCompleted

isPhaseReached :: IntentPhase -> NodeProgram -> Bool
isPhaseReached PhaseIssued program =
  case program of
    BuildStructure _ (BSIssued _ _ _ _) -> True
    BuildStructure _ (BSAccepted _ _ _ _) -> True
    BuildStructure _ BSMonitoring{} -> True
    TrainUnit _ (TUGathering _ _) -> True
    TrainUnit _ TUAwaitSpawn{} -> True
    _ -> False
isPhaseReached PhaseSpawned program =
  case program of
    BuildStructure _ BSMonitoring{} -> True
    _ -> False
isPhaseReached PhaseCompleted _ = False

dependenciesReached :: PlanGraph -> PlanNode -> Bool
dependenciesReached graph node =
  all dependencyReached (pnDependencies node)
 where
  dependencyReached (ref, trigger) =
    case Map.lookup ref (pgNodes graph) of
      Nothing -> False
      Just parent ->
        case trigger of
          AfterComplete -> pnStatus parent == NodeCompleted
          AfterSpawn ->
            pnStatus parent == NodeCompleted
              || isPhaseReached (triggerPhase trigger) (pnProgram parent)
          AfterIssue ->
            pnStatus parent == NodeCompleted
              || isPhaseReached (triggerPhase trigger) (pnProgram parent)

nodePosition :: NodeProgram -> Maybe TilePos
nodePosition ProgramEmpty = Nothing
nodePosition (BuildStructure _ phase) =
  case phase of
    BSMove _ _ target _ -> Just (tilePos target)
    BSIssued _ _ target _ -> Just (tilePos target)
    BSAccepted _ target _ _ -> Just (tilePos target)
    BSMonitoring _ target -> Just (tilePos target)
    _ -> Nothing
nodePosition _ = Nothing

findProducerTag :: (HasObs d) => UnitTypeId -> [UnitTag] -> StepMonad d (Maybe UnitTag)
findProducerTag producerType unavailableTags = do
  obs <- agentObs
  pure . fmap (view #tag) . runConduitPure $
    unitsSelf obs
      .| unitTypeC producerType
      .| filterC (\unit -> unit ^. #buildProgress == 1 && unit ^. #tag `notElem` unavailableTags)
      .| unitIdleC
      .| findC (const True)

commandBuild ::
  (HasObs d, HasGrid d) =>
  Unit ->
  UnitTypeId ->
  Target ->
  StepMonad d ()
commandBuild builder uid target = do
  si <- agentStatic
  let ability = unitToAbility (unitTraits si) uid
  case target of
    TargetPos pos -> do
      agentModifyGrid (\grid -> addMark grid (getFootprint uid) pos)
      command [PointCommand ability [builder] (toPoint2D pos)]
    TargetUnit targetUnit ->
      command [UnitCommand ability [builder] targetUnit]

commandMove ::
  (HasObs d) =>
  Unit ->
  Target ->
  StepMonad d ()
commandMove builder target = do
  case target of
    TargetPos pos -> do
      command [PointCommand MOVE [builder] (toPoint2D pos)]
    TargetUnit targetUnit ->
      command [PointCommand MOVE [builder] (toPoint2D . tilePos $ targetUnit)]

unitHasOrder :: AbilityId -> Unit -> Bool
unitHasOrder order u = order `elem` unitOrders u

formatUnitOrders :: Unit -> String
formatUnitOrders = show . unitOrders

traceBuilderOrders :: (HasObs d) => PlanNodeRef -> BuildStructurePhase -> StepMonad d ()
traceBuilderOrders iid phase =
  case phase of
    BSIssued _ builder _ _ -> logOrders builder
    BSMove _ builder _ _ -> logOrders builder
    BSAccepted builder _ _ _ -> logOrders builder
    BSMonitoring builder _ -> logOrders builder
    _ -> pure ()
 where
  logOrders builder = do
    obs <- agentObs
    case getUnit obs builder of
      Nothing -> traceM . fmt $ "[builder-orders][" +|| iid ||+ "] builder missing: " +|| builder ||+ ""
      Just unit ->
        traceM . fmt $
          "[builder-orders]["
            +|| iid
            ||+ "] builder="
            +|| builder
            ||+ " orders="
            +|| Fmt.build (formatUnitOrders unit)

targetInProgress :: (HasObs d) => Target -> UnitTypeId -> StepMonad d Bool
targetInProgress target uid = do
  obs <- agentObs
  pure $
    not . null $
      runC $
        unitsSelf obs
          .| unitTypeC uid
          .| filterC
            ( \x ->
                let dist = distSquaredI (x ^. #pos) target
                 in trace
                      ( fmt $
                          "[targetInProgress] unit pos: "
                            +|| (x ^. #pos)
                            ||+ ", target: "
                            +|| target
                            ||+ ", dist: "
                            +|| dist
                            ||+ ""
                      )
                      (dist <= 1)
            )

findTargetUnit :: (HasObs d) => Target -> UnitTypeId -> StepMonad d (Maybe Unit)
findTargetUnit target uid = do
  obs <- agentObs
  pure . listToMaybe $
    runC $
      unitsSelf obs
        .| unitTypeC uid
        .| filterC (\unit -> distSquaredI (unit ^. #pos) target <= 1)

expectingPylons :: (HasObs d) => StepMonad d Bool
expectingPylons = do
  obs <- agentObs
  let pylonsInProgress =
        not . null $
          runC $
            unitsSelf obs
              .| unitTypeC ProtossPylon
              .| filterC (\u -> u ^. #buildProgress < 1)
      pylonsOrdered =
        not . null $
          runC $
            unitsSelf obs
              .| unitTypeC ProtossProbe
              .| filterC (unitHasOrder PROTOSSBUILDPYLON)
  pure (pylonsInProgress || pylonsOrdered)

buildPhaseTimedOut :: Word32 -> Word32 -> Word32 -> Bool
buildPhaseTimedOut now startedAt distance =
  now >= startedAt
    -- TODO: naive penalty add some time to reach the target
    && now - startedAt > buildStartTimeoutFrames + distance * 5

liftTrainStepResult :: UnitTypeId -> TrainPhaseStepResult -> IntentStepResult
liftTrainStepResult = liftLeafStepResult TrainUnit

liftLeafStepResult ::
  (UnitTypeId -> leafPhase -> NodeProgram) -> UnitTypeId -> StepResult leafPhase -> IntentStepResult
liftLeafStepResult wrap outer = fmap (wrap outer)

tickBuildPhase ::
  (HasObs d, HasGrid d, HasPlanGraph d) =>
  PlanNodeRef ->
  UnitTypeId ->
  Maybe TilePos ->
  BuildStructurePhase ->
  StepMonad d BuildPhaseStepResult
tickBuildPhase iid uid placementAnchor currentPhase =
  let goNextFrame = stepBlockResult
      goNextTick = stepContinueResult
      retryNextFrame = goNextFrame currentPhase
      startMonitoring reserved builder target = do
        agentModifyReservedCost (+ reserved)
        stepStartedResult (tilePos target) (BSMonitoring builder target)
   in case currentPhase of
        BSReserving -> do
          ucost <- agentUnitCost uid
          agentModifyReservedCost (\c -> c - ucost)
          goNextTick (BSWaitResources ucost)
        BSWaitResources reserved -> do
          canAfford <- agentCanAffordWith reserved uid
          canProduce <- abilityAvailableForUnit uid
          if not (canAfford && canProduce)
            then retryNextFrame
            else goNextTick (BSGathering reserved)
        BSGathering reserved -> do
          mbBuilder <- agentFindBuilder
          case mbBuilder of
            Nothing -> retryNextFrame
            Just builder -> do
              placement <-
                maybe
                  (findPlacementTarget uid)
                  (findPlacementTargetNear uid)
                  placementAnchor
              expectingPylonSupport <- expectingPylons
              case placement of
                Nothing ->
                  case uid of
                    ProtossAssimilator -> retryNextFrame
                    _ ->
                      if expectingPylonSupport
                        then retryNextFrame
                        else stepNeedResult ProtossPylon
                Just target -> do
                  commandMove builder target
                  frame <- (^. #gameLoop) <$> agentObs
                  goNextFrame (BSMove reserved (builder ^. #tag) target frame)
        BSMove reserved builder target startFrame -> do
          frame <- (^. #gameLoop) <$> agentObs
          mbBuilder <- (`getUnit` builder) <$> agentObs
          let timedOut = buildPhaseTimedOut frame startFrame 0
              distToTarget = maybe 999999 (`distManhattan` target) mbBuilder
              advanceIssuedPhase
                | isNothing mbBuilder = stepDoneResult currentPhase PlanFailed Nothing
                | distToTarget < 5 = do
                    commandBuild (fromJust mbBuilder) uid target
                    goNextFrame (BSIssued reserved builder target frame)
                | timedOut = stepDoneResult currentPhase PlanFailed Nothing
                | otherwise = retryNextFrame
          advanceIssuedPhase
        BSIssued reserved builder target startFrame -> do
          obs <- agentObs
          si <- agentStatic
          frame <- (^. #gameLoop) <$> agentObs
          let ability = unitToAbility (unitTraits si) uid
              mbBuilder = getUnit obs builder
              timedOut = buildPhaseTimedOut frame startFrame 0
          started <- targetInProgress target uid
          let advanceIssuedPhase
                | started = startMonitoring reserved builder target
                | isNothing mbBuilder = stepDoneResult currentPhase PlanFailed Nothing
                | maybe False (unitHasOrder ability) mbBuilder = do
                    traceM . fmt $
                      "[plan]["
                        +|| iid
                        ||+ "][build] command accepted; waiting for start uid="
                        +|| uid
                        ||+ " builder="
                        +|| builder
                        ||+ " frame="
                        +|| frame
                        ||+ ""
                    let distToTarget = distManhattan (fromJust mbBuilder) target
                    agentModifyReservedCost (+ reserved)
                    goNextFrame (BSAccepted builder target frame (fromIntegral distToTarget))
                | timedOut = stepDoneResult currentPhase PlanFailed Nothing
                | otherwise = retryNextFrame
          advanceIssuedPhase
        BSAccepted builder target acceptedFrame distanceToTarget -> do
          obs <- agentObs
          frame <- (^. #gameLoop) <$> agentObs
          let timedOut = buildPhaseTimedOut frame acceptedFrame distanceToTarget
              builderMissing = isNothing (getUnit obs builder)
          started <- targetInProgress target uid
          let advanceAcceptedPhase
                | started = stepStartedResult (tilePos target) (BSMonitoring builder target)
                | builderMissing = stepDoneResult currentPhase PlanFailed Nothing
                | timedOut = stepDoneResult currentPhase PlanFailed Nothing
                | otherwise = retryNextFrame
          advanceAcceptedPhase
        BSMonitoring _ target -> do
          building <- findTargetUnit target uid
          case building of
            Just unit
              | unit ^. #buildProgress >= 1 ->
                  stepDoneResult currentPhase PlanCompleted (Just (tilePos target))
            _ -> retryNextFrame

tickBuildStructure ::
  (HasObs d, HasGrid d, HasPlanGraph d) =>
  PlanNodeRef ->
  UnitTypeId ->
  Maybe TilePos ->
  BuildStructurePhase ->
  StepMonad d IntentStepResult
tickBuildStructure iid uid anchor phase =
  fmap (fmap (BuildStructure uid)) (tickBuildPhase iid uid anchor phase)

tickTrainUnit ::
  (HasObs d, HasPlanGraph d) =>
  PlanNodeRef ->
  UnitTypeId ->
  TrainUnitPhase ->
  StepMonad d IntentStepResult
tickTrainUnit iid uid phase = liftTrainStepResult uid <$> tickTrainPhase iid uid phase

tickTrainPhase ::
  (HasObs d, HasPlanGraph d) =>
  PlanNodeRef ->
  UnitTypeId ->
  TrainUnitPhase ->
  StepMonad d TrainPhaseStepResult
tickTrainPhase _ uid currentPhase =
  let goNextFrame = stepBlockResult
      goNextTick = stepContinueResult
      retryNextFrame = goNextFrame currentPhase
   in case currentPhase of
        TUWaiting targetCount -> do
          canAfford <- agentCanAfford uid
          canProduce <- abilityAvailableForUnit uid
          if not (canAfford && canProduce)
            then retryNextFrame
            else do
              ucost <- agentUnitCost uid
              agentModifyReservedCost (\c -> c - ucost)
              goNextTick (TUGathering ucost targetCount)
        TUGathering reserved targetCount -> do
          si <- agentStatic
          obs <- agentObs
          let ability = unitToAbility (unitTraits si) uid
              producerType = abilityExecutor HashMap.! ability
          graph <- agentGet <&> (^. planGraphL)
          let unavailableTags =
                [ tag
                | node <- Map.elems (pgNodes graph)
                , pnStatus node == NodeActive
                , TrainUnit _ (TUAwaitSpawn tag _) <- [pnProgram node]
                ]
          producer <- findProducerTag producerType unavailableTags
          case producer of
            Nothing -> retryNextFrame
            Just tag ->
              case getUnit obs tag of
                Nothing -> stepDoneResult currentPhase PlanFailed Nothing
                Just executor -> do
                  command [SelfCommand ability [executor]]
                  agentModifyReservedCost (+ reserved)
                  goNextFrame (TUAwaitSpawn tag targetCount)
        TUAwaitSpawn _ targetCount -> do
          obs <- agentObs
          let currentCount = length (runC (unitsSelf obs .| unitTypeC uid))
          if currentCount >= targetCount
            then stepDoneResult currentPhase PlanCompleted Nothing
            else retryNextFrame

tickProgram ::
  (HasObs d, HasGrid d, HasPlanGraph d) =>
  Maybe TilePos ->
  PlanNodeRef ->
  NodeProgram ->
  StepMonad d IntentStepResult
tickProgram _ _ ProgramEmpty = stepDoneResult ProgramEmpty PlanCompleted Nothing
tickProgram anchor ref (BuildStructure uid phase) = tickBuildStructure ref uid anchor phase
tickProgram _ ref (TrainUnit uid phase) = tickTrainUnit ref uid phase

runNodeProgram ::
  (HasObs d, HasGrid d, HasPlanGraph d) =>
  Maybe TilePos ->
  PlanNodeRef ->
  NodeProgram ->
  StepMonad d (StepResult NodeProgram)
runNodeProgram anchor ref = stepLoop maxNodeTransitionsPerFrame
 where
  stepLoop 0 program = do
    traceM . fmt $ "[plan][" +|| ref ||+ "] transition budget exhausted for this frame"
    pure (StepBlock program)
  stepLoop budget program = do
    result <- tickProgram anchor ref program
    case result of
      StepContinue nextProgram -> stepLoop (budget - 1) nextProgram
      StepStarted _ nextProgram -> stepLoop (budget - 1) nextProgram
      _ -> pure result

runPlanGraph ::
  (HasObs d, HasGrid d, HasPlanGraph d) =>
  StepMonad d PlanOutcomeStore
runPlanGraph = do
  obs <- agentObs
  let frame = obs ^. #gameLoop
      resources = obsResources obs
  reserved <- agentGetReservedCost
  graph <- agentGet <&> (^. planGraphL)
  let refs = Map.keys (pgNodes graph)
  traceM . fmt $
    "==================== "
      +|| frame
      ||+ " ==================== minerals: "
      +|| mineralCost resources
      ||+ " vespene: "
      +|| gasCost resources
      ||+ " reserved penalty: "
      +|| reserved
      ||+ " nodes num: "
      +|| length refs
      ||+ ""
  traceM . fmt $ "[" +|| frame ||+ "][planGraph] running nodes: " +|| length refs ||+ ""
  mapM_ runNode refs
  finalGraph <- agentGet <&> (^. planGraphL)
  let outcomes =
        Map.fromList
          [ (pnRef node, status)
          | node <- Map.elems (pgNodes finalGraph)
          , status <- case pnStatus node of
              NodeCompleted -> [PlanCompleted]
              NodeFailed -> [PlanFailed]
              _ -> []
          ]
      graph' = pruneFinishedNodes finalGraph
  agentModify (planGraphL .~ graph')
  pure outcomes
 where
  runNode ref = do
    graph <- agentGet <&> (^. planGraphL)
    case Map.lookup ref (pgNodes graph) of
      Nothing -> pure ()
      Just node ->
        case pnStatus node of
          NodeCompleted -> pure ()
          NodeFailed -> pure ()
          _ -> do
            let failedDependency =
                  any
                    (\(dependency, _) -> maybe False ((== NodeFailed) . pnStatus) (Map.lookup dependency (pgNodes graph)))
                    (pnDependencies node)
                dependenciesReady = dependenciesReached graph node
                anchor = pnAnchor node >>= (`Map.lookup` pgNodes graph)
                anchorPosition = anchor >>= nodePosition . pnProgram
            if failedDependency
              then do
                when (pnStatus node == NodeActive) (cleanupNodeProgram (pnProgram node))
                setNode node{pnDependencies = [], pnStatus = NodeFailed}
              else
                if not dependenciesReady || (isJust (pnAnchor node) && isNothing anchorPosition)
                  then pure ()
                  else do
                    let readyNode = node{pnDependencies = []}
                    case pnProgram node of
                      ProgramEmpty -> pure ()
                      BuildStructure _ phase -> traceBuilderOrders ref phase
                      TrainUnit _ _ -> pure ()
                    result <- runNodeProgram anchorPosition ref (pnProgram readyNode)
                    let (program', status) =
                          case result of
                            StepBlock program -> (program, NodeActive)
                            StepContinue program -> (program, NodeActive)
                            StepStarted _ program -> (program, NodeActive)
                            StepDone PlanCompleted program _ -> (program, NodeCompleted)
                            StepDone PlanFailed program _ -> (program, NodeFailed)
                            StepDone PlanRunning program _ -> (program, NodeActive)
                            StepDone (PlanNeedsPrerequisite _) program _ -> (program, NodeActive)
                            StepNeed _ -> (pnProgram readyNode, NodeActive)
                    case result of
                      StepDone PlanCompleted program _ -> cleanupNodeProgram program
                      StepDone PlanFailed program _ -> cleanupNodeProgram program
                      StepDone (PlanNeedsPrerequisite uid) _ _ -> ensurePrerequisite uid
                      StepNeed uid -> ensurePrerequisite uid
                      _ -> pure ()
                    setNode readyNode{pnProgram = program', pnStatus = status}

  setNode node =
    agentModify (planGraphL %~ \graph -> graph{pgNodes = Map.insert (pnRef node) node (pgNodes graph)})

  ensurePrerequisite uid = do
    graph <- agentGet <&> (^. planGraphL)
    let alreadyScheduled =
          any
            ( \node ->
                pnStatus node `elem` [NodePending, NodeActive]
                  && case pnProgram node of
                    BuildStructure unitType _ -> unitType == uid
                    _ -> False
            )
            (Map.elems (pgNodes graph))
    unless alreadyScheduled (void (planBuild uid))

  pruneFinishedNodes graph =
    let referenced =
          Set.fromList $
            concatMap
              (\node -> map fst (pnDependencies node) ++ maybeToList (pnAnchor node))
              (filter (\node -> pnStatus node `elem` [NodePending, NodeActive]) (Map.elems (pgNodes graph)))
        keep node =
          pnStatus node `notElem` [NodeCompleted, NodeFailed]
            || pnRef node `Set.member` referenced
     in graph{pgNodes = Map.filter keep (pgNodes graph)}
