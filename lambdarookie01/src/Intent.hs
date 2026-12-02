{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Intent
  ( IntentOutcomeStore
  , IntentStore
  , HasBuildIntents (..)
  , runTasks
  , IntentProgram (..)
  , IntentId (..)
  , workflow
  , build
  , buildNear
  , afterIssue
  , afterSpawn
  , afterComplete
  , intentBuildStructure
  , intentTrainUnit
  , agentGetReservedCost
  -- PlanM(TODO: merge with new module and remove)
  , intentExists
  , IntentStatus (..)
  , spawnIntent
  , spawnIntentUnique
  , PendingActionError (..) -- TODO: fix or remove
  ) where

import Actions (Action (PointCommand, SelfCommand, UnitCommand), UnitTag)
import AgentBulidUtils
import Conduit (filterC, findC, runConduitPure, (.|))
import Control.Monad (foldM)
import Control.Monad.State.Strict (State, get, modify', put, runState)
import Data.Function (on)
import Data.Functor ((<&>))
import Data.HashMap.Strict qualified as HashMap
import Data.List (find, sortBy)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromJust, fromMaybe, isJust, isNothing, listToMaybe)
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
  , Observation
  , findNexus
  , getNexus
  , getUnit
  , obsResources
  , obsUnitsC
  , unitsSelf
  )
import SC2.Geometry
import SC2.Grid
  ( Grid
  , addMark
  , canPlaceBuilding
  , findPlacementPoint
  , removeMark
  )
import SC2.Ids.AbilityId
import SC2.Ids.UnitTypeId
  ( UnitTypeId (ProtossAssimilator, ProtossNexus, ProtossProbe, ProtossPylon)
  )
import SC2.Spatial
import SC2.TechTree (abilityExecutor, unitToAbility)
import SC2.TilePos
import StepMonad
import StepMonadUtils (abilityAvailableForUnit, agentUnitCost)
import Target (Target (..))
import Units (Unit, isGeyser, mapTilePosC, runC, toEnum', unitOrders, unitTypeC)

newtype IntentId = IntentId [Char]
  deriving (Eq, Ord, Show)

data IntentStatus
  = IntentRunning
  | IntentCompleted
  | IntentFailed
  | IntentNeedsPrerequisite UnitTypeId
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
  = TUWaiting
  | TUGathering Cost
  deriving (Show)

{- | A workflow is declared with ordinary do-notation, then interpreted as a
graph whose nodes are existing build/train intents and whose edges use task
milestones. Independent nodes remain runnable while other nodes are active.
-}
data EdgeTrigger
  = AfterIssue
  | AfterSpawn
  | AfterComplete
  deriving (Eq, Show)

data IntentPhase
  = PhaseIssued
  | PhaseSpawned
  | PhaseCompleted

newtype IntentNodeRef = IntentNodeRef Int
  deriving (Eq, Ord, Show)

data WorkflowNodeStatus
  = NodePending
  | NodeActive
  | NodeCompleted
  | NodeFailed
  deriving (Eq, Show)

data WorkflowNode d = WorkflowNode
  { workflowNodeRef :: IntentNodeRef
  , workflowNodeDependencies :: [(IntentNodeRef, EdgeTrigger)]
  , workflowNodeAnchor :: Maybe IntentNodeRef
  , workflowNodeProgram :: IntentProgram d
  , workflowNodeStatus :: WorkflowNodeStatus
  }
  deriving (Show)

newtype IntentWorkflow d a = IntentWorkflow (State (Int, [WorkflowNode d]) a)
  deriving (Functor, Applicative, Monad)

data IntentProgram d
  = PBuildStructure UnitTypeId BuildStructurePhase
  | PTrainUnit UnitTypeId TrainUnitPhase
  | PWorkflow [WorkflowNode d]
  deriving (Show)

-- A single tick is a small transition algebra: stay blocked until next frame,
-- continue immediately in the current frame, finish, or request a prerequisite.
-- This fits behavior-tree style sequence/fallback composition better than Monad.
data StepResult next
  = StepBlock next
  | StepContinue next
  | StepStarted TilePos next
  | StepDone IntentStatus next (Maybe TilePos)
  | StepNeed UnitTypeId

instance Functor StepResult where
  fmap f result =
    case result of
      StepBlock next -> StepBlock (f next)
      StepContinue next -> StepContinue (f next)
      StepStarted pos next -> StepStarted pos (f next)
      StepDone status next result -> StepDone status (f next) result
      StepNeed uid -> StepNeed uid

type IntentStepResult d = StepResult (IntentProgram d)
type BuildPhaseStepResult = StepResult BuildStructurePhase
type TrainPhaseStepResult = StepResult TrainUnitPhase
type WorkflowStepResult d = StepResult (IntentProgram d)

data PendingActionError = PendingActionError
  { paeUnitTag :: UnitTag
  , paeAbilityId :: AbilityId
  }
  deriving (Eq, Show)

data IssuedCommand = IssuedCommand
  { icIntentId :: IntentId
  , icFrame :: Word32
  , icUnitTag :: UnitTag
  , icAbilityId :: AbilityId
  }
  deriving (Eq, Show)

data IntentRuntime d = IntentRuntime
  { intentId :: IntentId
  , intentProgram :: IntentProgram d
  , intentStartedFrame :: Word32
  }

advanceRuntime :: IntentProgram d -> IntentRuntime d -> IntentRuntime d
advanceRuntime nextProgram runtime = runtime{intentProgram = nextProgram}

type IntentStore d = Map IntentId (IntentRuntime d)
type IntentOutcomeStore = Map IntentId IntentStatus

class HasBuildIntents d where
  buildIntentsL :: Lens' d (IntentStore d)
  reservedCostL :: Lens' d Cost

agentCanAffordWith :: (HasObs d, HasBuildIntents d) => Cost -> UnitTypeId -> StepMonad d Bool
agentCanAffordWith localReserved uid = do
  obs <- agentObs
  reserved <- agentGetReservedCost
  cost <- agentUnitCost uid
  pure $ obsResources obs + reserved + localReserved >= cost

agentCanAfford :: (HasObs d, HasBuildIntents d) => UnitTypeId -> StepMonad d Bool
agentCanAfford = agentCanAffordWith (Cost 0 0)

agentGetReservedCost :: (HasBuildIntents d) => StepMonad d Cost
agentGetReservedCost = agentGet <&> (^. reservedCostL)

agentModifyReservedCost :: (HasBuildIntents d) => (Cost -> Cost) -> StepMonad d ()
agentModifyReservedCost f = agentModify (reservedCostL %~ f)

buildStartTimeoutFrames :: Word32
buildStartTimeoutFrames = 16 * 20

maxIntentTransitionsPerFrame :: Int
maxIntentTransitionsPerFrame = 8

feedbackRetentionFrames :: Word32
feedbackRetentionFrames = 32

intentBuildStructure :: UnitTypeId -> IntentProgram d
intentBuildStructure uid = PBuildStructure uid BSReserving

intentTrainUnit :: UnitTypeId -> IntentProgram d
intentTrainUnit uid = PTrainUnit uid TUWaiting

workflow :: IntentWorkflow d a -> IntentProgram d
workflow (IntentWorkflow builder) =
  let (_, (_, nodes)) = runState builder (0, [])
   in PWorkflow nodes

build :: UnitTypeId -> IntentWorkflow d IntentNodeRef
build = addWorkflowNode Nothing

buildNear :: IntentNodeRef -> UnitTypeId -> IntentWorkflow d IntentNodeRef
buildNear anchor = addWorkflowNode (Just anchor)

addWorkflowNode :: Maybe IntentNodeRef -> UnitTypeId -> IntentWorkflow d IntentNodeRef
addWorkflowNode anchor uid = IntentWorkflow $ do
  (nextId, nodes) <- get
  let ref = IntentNodeRef nextId
      node =
        WorkflowNode
          { workflowNodeRef = ref
          , workflowNodeDependencies = []
          , workflowNodeAnchor = anchor
          , workflowNodeProgram = intentBuildStructure uid
          , workflowNodeStatus = NodePending
          }
  put (nextId + 1, nodes ++ [node])
  pure ref

afterIssue ::
  IntentNodeRef ->
  IntentWorkflow d IntentNodeRef ->
  IntentWorkflow d IntentNodeRef
afterIssue = startAfter AfterIssue

afterSpawn ::
  IntentNodeRef ->
  IntentWorkflow d IntentNodeRef ->
  IntentWorkflow d IntentNodeRef
afterSpawn = startAfter AfterSpawn

afterComplete ::
  IntentNodeRef ->
  IntentWorkflow d IntentNodeRef ->
  IntentWorkflow d IntentNodeRef
afterComplete = startAfter AfterComplete

startAfter ::
  EdgeTrigger ->
  IntentNodeRef ->
  IntentWorkflow d IntentNodeRef ->
  IntentWorkflow d IntentNodeRef
startAfter trigger parent action = do
  child <- action
  IntentWorkflow $ modify' $ \(nextId, nodes) ->
    ( nextId
    , map
        ( \node ->
            if workflowNodeRef node == child
              then
                node
                  { workflowNodeDependencies =
                      workflowNodeDependencies node ++ [(parent, trigger)]
                  }
              else node
        )
        nodes
    )
  pure child

matchIntentFromError :: [IssuedCommand] -> PendingActionError -> Maybe IntentId
matchIntentFromError issued err =
  icIntentId <$> find (isMatch err) (reverse issued)
 where
  isMatch e ic = paeUnitTag e == icUnitTag ic && paeAbilityId e == icAbilityId ic

releaseLandTarget :: (HasGrid d) => UnitTypeId -> Target -> StepMonad d ()
releaseLandTarget uid (TargetPos pos) =
  agentModifyGrid (\grid -> removeMark grid (getFootprint uid) pos)
releaseLandTarget _ (TargetUnit _) = pure ()

cleanupIntent :: (HasGrid d, HasBuildIntents d) => IntentProgram d -> StepMonad d ()
cleanupIntent (PBuildStructure uid phase) =
  case phase of
    BSReserving -> pure ()
    BSWaitResources cost -> agentModifyReservedCost (+ cost)
    BSGathering cost -> agentModifyReservedCost (+ cost)
    BSMove cost _ target _ -> do
      agentModifyReservedCost (+ cost)
    BSIssued cost _ target _ -> do
      agentModifyReservedCost (+ cost)
      releaseLandTarget uid target
    BSAccepted _ target _ _ -> releaseLandTarget uid target
    BSMonitoring _ _ -> pure ()
cleanupIntent (PTrainUnit _ phase) =
  case phase of
    TUWaiting -> pure ()
    -- Training reserve is released eagerly when the train command is issued.
    TUGathering _ -> pure ()
cleanupIntent (PWorkflow nodes) =
  mapM_ cleanupNode nodes
 where
  cleanupNode node =
    case workflowNodeStatus node of
      NodeActive -> cleanupIntent (workflowNodeProgram node)
      NodeFailed -> cleanupIntent (workflowNodeProgram node)
      _ -> pure ()

stepBlockResult :: next -> StepMonad d (StepResult next)
stepBlockResult = pure . StepBlock

stepContinueResult :: next -> StepMonad d (StepResult next)
stepContinueResult = pure . StepContinue

stepStartedResult :: TilePos -> next -> StepMonad d (StepResult next)
stepStartedResult pos = pure . StepStarted pos

stepDoneResult :: next -> IntentStatus -> Maybe TilePos -> StepMonad d (StepResult next)
stepDoneResult next status = pure . StepDone status next

stepNeedResult :: UnitTypeId -> StepMonad d (StepResult next)
stepNeedResult = pure . StepNeed

triggerPhase :: EdgeTrigger -> IntentPhase
triggerPhase AfterIssue = PhaseIssued
triggerPhase AfterSpawn = PhaseSpawned
triggerPhase AfterComplete = PhaseCompleted

isPhaseReached :: IntentPhase -> IntentProgram d -> Bool
isPhaseReached PhaseIssued program =
  case program of
    PBuildStructure _ (BSIssued _ _ _ _) -> True
    PBuildStructure _ (BSAccepted _ _ _ _) -> True
    PBuildStructure _ BSMonitoring{} -> True
    PTrainUnit _ (TUGathering _) -> True
    _ -> False
isPhaseReached PhaseSpawned program =
  case program of
    PBuildStructure _ BSMonitoring{} -> True
    _ -> False
isPhaseReached PhaseCompleted _ = False

tickWorkflow ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  IntentId ->
  [WorkflowNode d] ->
  StepMonad d (WorkflowStepResult d)
tickWorkflow iid nodes = do
  (nodes', need, failed, blocked) <-
    foldM tickNode (nodes, Nothing, False, False) (map workflowNodeRef nodes)
  let next = PWorkflow nodes'
  if failed
    then stepDoneResult next IntentFailed Nothing
    else case need of
      Just uid -> stepDoneResult next (IntentNeedsPrerequisite uid) Nothing
      Nothing
        | all ((== NodeCompleted) . workflowNodeStatus) nodes' ->
            stepDoneResult next IntentCompleted Nothing
        | blocked -> stepBlockResult next
        | otherwise -> stepContinueResult next
 where
  tickNode (currentNodes, need, failed, blocked) ref
    | failed || isJust need = pure (currentNodes, need, failed, blocked)
    | otherwise =
        case find ((== ref) . workflowNodeRef) currentNodes of
          Nothing -> pure (currentNodes, need, True, blocked)
          Just node ->
            case workflowNodeStatus node of
              NodeCompleted -> pure (currentNodes, need, False, blocked)
              NodeFailed -> pure (currentNodes, need, True, blocked)
              NodePending
                | not (dependenciesReached currentNodes node) ->
                    pure (currentNodes, need, False, True)
                | otherwise -> tickNodeProgram currentNodes node need failed blocked
              NodeActive -> tickNodeProgram currentNodes node need failed blocked

  tickNodeProgram currentNodes node need failed blocked = do
    let anchor = workflowNodeAnchor node >>= \ref -> find (matchesRef ref) currentNodes
        anchorPosition = anchor >>= nodePosition . workflowNodeProgram
    case (workflowNodeAnchor node, anchorPosition) of
      (Just _, Nothing) -> pure (currentNodes, need, failed, True)
      _ -> do
        result <- tickProgram anchorPosition iid (workflowNodeProgram node)
        case result of
          StepDone IntentCompleted program _ -> cleanupIntent program
          _ -> pure ()
        let (program', status', nextNeed, nodeBlocked, nodeFailed) =
              case result of
                StepBlock program -> (program, NodeActive, need, True, failed)
                StepContinue program -> (program, NodeActive, need, blocked, failed)
                StepStarted _ program -> (program, NodeActive, need, blocked, failed)
                StepDone IntentCompleted program _ -> (program, NodeCompleted, need, blocked, failed)
                StepDone IntentFailed program _ -> (program, NodeFailed, need, blocked, True)
                StepDone (IntentNeedsPrerequisite uid) program _ ->
                  (program, NodeActive, Just uid, True, failed)
                StepNeed uid -> (workflowNodeProgram node, NodeActive, Just uid, True, failed)
        let updated =
              node
                { workflowNodeProgram = program'
                , workflowNodeStatus = status'
                }
            updatedNodes =
              map
                (\n -> if workflowNodeRef n == workflowNodeRef node then updated else n)
                currentNodes
        pure (updatedNodes, nextNeed, nodeFailed, nodeBlocked)

  matchesRef ref node = workflowNodeRef node == ref

dependenciesReached :: [WorkflowNode d] -> WorkflowNode d -> Bool
dependenciesReached nodes node =
  all dependencyReached (workflowNodeDependencies node)
 where
  dependencyReached (ref, trigger) =
    case find ((== ref) . workflowNodeRef) nodes of
      Nothing -> False
      Just parent ->
        case trigger of
          AfterComplete -> workflowNodeStatus parent == NodeCompleted
          AfterSpawn ->
            workflowNodeStatus parent == NodeCompleted
              || isPhaseReached (triggerPhase trigger) (workflowNodeProgram parent)
          AfterIssue ->
            workflowNodeStatus parent == NodeCompleted
              || isPhaseReached (triggerPhase trigger) (workflowNodeProgram parent)

nodePosition :: IntentProgram d -> Maybe TilePos
nodePosition (PBuildStructure _ phase) =
  case phase of
    BSMove _ _ target _ -> Just (tilePos target)
    BSIssued _ _ target _ -> Just (tilePos target)
    BSAccepted _ target _ _ -> Just (tilePos target)
    BSMonitoring _ target -> Just (tilePos target)
    _ -> Nothing
nodePosition _ = Nothing

findProducerTag :: (HasObs d) => UnitTypeId -> StepMonad d (Maybe UnitTag)
findProducerTag producerType = do
  obs <- agentObs
  -- pure $ (^. #tag) <$> find ((== 1) . (^. #buildProgress)) (runC $ unitsSelf obs .| unitTypeC producerType)
  pure . fmap (view #tag) . runConduitPure $
    unitsSelf obs
      .| unitTypeC producerType
      .| findC ((== 1) . (^. #buildProgress))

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

traceBuilderOrders :: (HasObs d) => IntentId -> BuildStructurePhase -> StepMonad d ()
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

liftTrainStepResult :: UnitTypeId -> TrainPhaseStepResult -> IntentStepResult d
liftTrainStepResult = liftLeafStepResult PTrainUnit

liftLeafStepResult ::
  (outer -> leafPhase -> IntentProgram d) -> outer -> StepResult leafPhase -> IntentStepResult d
liftLeafStepResult wrap outer = fmap (wrap outer)

tickBuildPhase ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  IntentId ->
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
                | isNothing mbBuilder = stepDoneResult currentPhase IntentFailed Nothing
                | distToTarget < 5 = do
                    commandBuild (fromJust mbBuilder) uid target
                    goNextFrame (BSIssued reserved builder target frame)
                | timedOut = stepDoneResult currentPhase IntentFailed Nothing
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
                | isNothing mbBuilder = stepDoneResult currentPhase IntentFailed Nothing
                | maybe False (unitHasOrder ability) mbBuilder = do
                    traceM . fmt $
                      "[intent]["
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
                | timedOut = stepDoneResult currentPhase IntentFailed Nothing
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
                | builderMissing = stepDoneResult currentPhase IntentFailed Nothing
                | timedOut = stepDoneResult currentPhase IntentFailed Nothing
                | otherwise = retryNextFrame
          advanceAcceptedPhase
        BSMonitoring _ target -> do
          building <- findTargetUnit target uid
          case building of
            Just unit
              | unit ^. #buildProgress >= 1 ->
                  stepDoneResult currentPhase IntentCompleted (Just (tilePos target))
            _ -> retryNextFrame

tickBuildStructure ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  IntentId ->
  UnitTypeId ->
  Maybe TilePos ->
  BuildStructurePhase ->
  StepMonad d (IntentStepResult d)
tickBuildStructure iid uid anchor phase =
  fmap (fmap (PBuildStructure uid)) (tickBuildPhase iid uid anchor phase)

tickTrainUnit ::
  (HasObs d, HasBuildIntents d) =>
  IntentId ->
  UnitTypeId ->
  TrainUnitPhase ->
  StepMonad d (IntentStepResult d)
tickTrainUnit iid uid phase = liftTrainStepResult uid <$> tickTrainPhase iid uid phase

tickTrainPhase ::
  (HasObs d, HasBuildIntents d) =>
  IntentId ->
  UnitTypeId ->
  TrainUnitPhase ->
  StepMonad d TrainPhaseStepResult
tickTrainPhase _ uid currentPhase =
  let goNextFrame = stepBlockResult
      goNextTick = stepContinueResult
      retryNextFrame = goNextFrame currentPhase
   in case currentPhase of
        TUWaiting -> do
          canAfford <- agentCanAfford uid
          canProduce <- abilityAvailableForUnit uid
          if not (canAfford && canProduce)
            then retryNextFrame
            else do
              ucost <- agentUnitCost uid
              agentModifyReservedCost (\c -> c - ucost)
              goNextTick (TUGathering ucost)
        TUGathering reserved -> do
          si <- agentStatic
          obs <- agentObs
          let ability = unitToAbility (unitTraits si) uid
              producerType = abilityExecutor HashMap.! ability
          producer <- findProducerTag producerType
          case producer of
            Nothing -> retryNextFrame
            Just tag ->
              case getUnit obs tag of
                Nothing -> stepDoneResult currentPhase IntentFailed Nothing
                Just executor -> do
                  command [SelfCommand ability [executor]]
                  agentModifyReservedCost (+ reserved)
                  stepDoneResult currentPhase IntentCompleted Nothing

tickProgram ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  Maybe TilePos ->
  IntentId ->
  IntentProgram d ->
  StepMonad d (IntentStepResult d)
tickProgram anchor iid (PBuildStructure uid phase) = tickBuildStructure iid uid anchor phase
tickProgram _ iid (PTrainUnit uid phase) = tickTrainUnit iid uid phase
tickProgram _ iid (PWorkflow nodes) = tickWorkflow iid nodes

runIntent ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  IntentRuntime d ->
  StepMonad d (IntentRuntime d, IntentStatus)
runIntent = stepLoop maxIntentTransitionsPerFrame
 where
  stepLoop 0 rt = do
    traceM . fmt $ "[intent][" +|| intentId rt ||+ "] transition budget exhausted for this frame"
    pure (rt, IntentRunning)
  stepLoop budget rt = do
    result <- intentTick rt
    case result of
      StepContinue nextProgram -> stepLoop (budget - 1) (advanceRuntime nextProgram rt)
      StepBlock nextProgram -> pure (advanceRuntime nextProgram rt, IntentRunning)
      StepStarted _ nextProgram -> stepLoop (budget - 1) (advanceRuntime nextProgram rt)
      StepDone status nextProgram _ -> pure (advanceRuntime nextProgram rt, status)
      StepNeed uid -> pure (rt, IntentNeedsPrerequisite uid)

intentTick ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  IntentRuntime d ->
  StepMonad d (IntentStepResult d)
intentTick rt = do
  traceM . fmt $ "[intent][" +|| intentId rt ||+ "] " +|| intentProgram rt ||+ ""
  case intentProgram rt of
    PBuildStructure _ phase -> traceBuilderOrders (intentId rt) phase
    PTrainUnit _ _ -> pure ()
    PWorkflow _ -> pure ()
  tickProgram Nothing (intentId rt) (intentProgram rt)

spawnIntentUnique :: (HasBuildIntents d, HasObs d) => IntentId -> IntentProgram d -> StepMonad d ()
spawnIntentUnique iid intent = do
  active <- intentExists iid
  traceM . fmt $ "[spawnIntentUnique] is_active:" +|| active ||+ ""
  if active then pure () else spawnIntent iid intent

runTasks ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  StepMonad d IntentOutcomeStore
runTasks = do
  obs <- agentObs
  let frame = obs ^. #gameLoop
      resources = obsResources obs
  reserved <- agentGetReservedCost
  intents <- agentGet <&> (^. buildIntentsL) <&> Map.toList
  traceM . fmt $
    "==================== "
      +|| frame
      ||+ " ==================== minerals: "
      +|| mineralCost resources
      ||+ " vespene: "
      +|| gasCost resources
      ||+ " reserved penalty: "
      +|| reserved
      ||+ " intents num: "
      +|| length intents
      ||+ ""
  traceM . fmt $ "[" +|| frame ||+ "][intentEngine] running intents: " +|| length intents ||+ ""
  outcomes <-
    mapM
      ( \(iid, i) -> do
          (i', status) <- runIntent i
          traceM . fmt $ "[" +|| frame ||+ "][intentEngine][" +|| iid ||+ "status: " +|| status ||+ ""
          case status of
            IntentCompleted -> do
              removeIntent iid
              pure $ Just (iid, IntentCompleted)
            IntentFailed -> do
              cleanupIntent (intentProgram i')
              removeIntent iid
              pure $ Just (iid, IntentFailed)
            IntentNeedsPrerequisite uid ->
              updateIntent i'
                >> spawnIntentUnique (IntentId (fmt $ "prereq-" +|| uid ||+ "")) (intentBuildStructure uid)
                >> pure Nothing
            _ -> updateIntent i' >> pure Nothing
      )
      intents
  pure $ Map.fromList (catMaybes outcomes)

spawnIntent ::
  (HasObs d, HasBuildIntents d) =>
  IntentId ->
  IntentProgram d ->
  StepMonad d ()
spawnIntent iid program = do
  traceM . fmt $ "spawnIntent " +|| iid ||+ ""
  frame <- (^. #gameLoop) <$> agentObs
  agentModify (buildIntentsL %~ Map.insert iid (IntentRuntime iid program frame))

intentExists :: (HasBuildIntents d) => IntentId -> StepMonad d Bool
intentExists iid = Map.member iid . (^. buildIntentsL) <$> agentGet

lookupIntent :: (HasBuildIntents d) => IntentId -> StepMonad d (Maybe (IntentRuntime d))
lookupIntent iid = Map.lookup iid . (^. buildIntentsL) <$> agentGet

updateIntent :: (HasBuildIntents d) => IntentRuntime d -> StepMonad d ()
updateIntent runtime = do
  traceM . fmt $ "updateIntent " +|| intentId runtime ||+ ""
  agentModify (buildIntentsL %~ Map.insert (intentId runtime) runtime)

removeIntent :: (HasBuildIntents d) => IntentId -> StepMonad d ()
removeIntent iid = do
  traceM . fmt $ "removeIntent " +|| iid ||+ ""
  agentModify (buildIntentsL %~ Map.delete iid)

stepIntent ::
  (HasObs d, HasGrid d, HasBuildIntents d) =>
  IntentId ->
  StepMonad d IntentStatus
stepIntent iid = do
  current <- lookupIntent iid
  case current of
    Nothing -> pure IntentFailed
    Just runtime -> do
      (runtime', status) <- runIntent runtime
      traceM . fmt $ "[intent][" +|| iid ||+ "] " +|| status ||+ ""
      case status of
        IntentRunning -> updateIntent runtime' >> pure IntentRunning
        IntentCompleted -> do
          cleanupIntent (intentProgram runtime')
          removeIntent iid
          pure IntentCompleted
        IntentFailed -> do
          cleanupIntent (intentProgram runtime')
          removeIntent iid
          pure IntentFailed
        IntentNeedsPrerequisite uid -> updateIntent runtime' >> pure (IntentNeedsPrerequisite uid)
