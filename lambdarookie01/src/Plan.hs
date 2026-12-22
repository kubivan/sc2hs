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
  , BuildOrderProgram
  , composeBuildOrder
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
  , PendingActionError (..)
  , scheduledCount
  ) where

import Actions (Action (PointCommand, Queued, SelfCommand, UnitCommand), UnitTag)
import AgentBulidUtils
import Conduit (filterC, findC, runConduitPure, (.|))
import Control.Monad (unless, void, when)
import Control.Monad.State.Strict (StateT, lift, modify', runStateT)
import Data.Functor ((<&>))
import Data.HashMap.Strict qualified as HashMap
import Data.Map qualified as Map
import Data.Maybe (fromJust, fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Word (Word32)
import Debug.Trace (trace, traceM)
import Fmt (fmt, (+||), (||+))
import Fmt qualified
import Footprint (getFootprint)
import Lens.Micro ((%~), (.~), (^.))
import Lens.Micro.Extras
import Observation
  ( Cost (..)
  , getUnit
  , obsResources
  , obsUnitsC
  , unitsSelf
  )
import PlanGraph
import Proto.S2clientprotocol.Raw qualified as R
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
import Units (Unit, fromEnum', runC, toEnum', unitIdleC, unitOrders, unitTypeC)

data IntentPhase
  = PhaseIssued
  | PhaseSpawned
  | PhaseCompleted

newtype BuildOrderProgram d a = BuildOrderProgram (StateT [PlanNodeRef] (StepMonad d) a)
  deriving (Functor, Applicative, Monad)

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

composeBuildOrder ::
  (HasPlanGraph d) =>
  BuildOrderProgram d a ->
  StepMonad d PlanNodeRef
composeBuildOrder (BuildOrderProgram builder) = do
  (_, refs) <- runStateT builder []
  insertPlanNode Nothing [(ref, AfterComplete) | ref <- refs] ProgramEmpty

build :: (HasPlanGraph d) => UnitTypeId -> BuildOrderProgram d PlanNodeRef
build = addBuildOrderNode Nothing

buildNear :: (HasPlanGraph d) => PlanNodeRef -> UnitTypeId -> BuildOrderProgram d PlanNodeRef
buildNear anchor = addBuildOrderNode (Just anchor)

addBuildOrderNode ::
  (HasPlanGraph d) =>
  Maybe PlanNodeRef ->
  UnitTypeId ->
  BuildOrderProgram d PlanNodeRef
addBuildOrderNode anchor uid = BuildOrderProgram $ do
  ref <- lift (insertPlanNode anchor [] (BuildStructure uid BSReserving))
  modify' (++ [ref])
  pure ref

afterIssue ::
  (HasPlanGraph d) =>
  PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef
afterIssue = startAfter AfterIssue

afterSpawn ::
  (HasPlanGraph d) =>
  PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef
afterSpawn = startAfter AfterSpawn

afterComplete ::
  (HasPlanGraph d) =>
  PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef
afterComplete = startAfter AfterComplete

startAfter ::
  (HasPlanGraph d) =>
  EdgeTrigger ->
  PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef ->
  BuildOrderProgram d PlanNodeRef
startAfter trigger parent action = do
  child <- action
  BuildOrderProgram . lift $
    agentModify $
      planGraphL
        %~ \graph ->
          graph
            { pgNodes =
                Map.adjust
                  (\node -> node{pnDependencies = pnDependencies node ++ [(parent, trigger)]})
                  child
                  (pgNodes graph)
            }
  pure child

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

ensurePrerequisite :: (HasPlanGraph d) => UnitTypeId -> StepMonad d ()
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

-- releaseLandTarget :: (HasGrid d) => UnitTypeId -> Target -> StepMonad d ()
-- releaseLandTarget uid (TargetPos pos) =
--   agentModifyGrid (\grid -> removeMark grid (getFootprint uid) pos)
-- releaseLandTarget _ (TargetUnit _) = pure ()

reserveLandForTarget :: (HasPlanGraph d) => UnitTypeId -> Target -> StepMonad d ()
reserveLandForTarget uid target = do
  traceM $ "[plan] reserve target " ++ show (uid, target)
  graph <- agentGet <&> (^. planGraphL)
  let reservedTargets' = (uid, target) `Set.insert` pgReservedTargets graph
  traceM $ "[plan] currently reserved " ++ show (reservedTargets')
  agentModify (planGraphL .~ graph{pgReservedTargets = reservedTargets'})

releaseReservedTarget :: (HasPlanGraph d) => UnitTypeId -> Target -> StepMonad d ()
releaseReservedTarget uid target = do
  traceM $ "[plan] release target " ++ show (uid, target)
  graph <- agentGet <&> (^. planGraphL)
  let reservedTargets' = (uid, target) `Set.delete` pgReservedTargets graph
  agentModify (planGraphL .~ graph{pgReservedTargets = reservedTargets'})

updateTarget :: (HasObs d) => Target -> StepMonad d Target
updateTarget (TargetUnit u) = do
  obs <- agentObs
  let target' =
        listToMaybe . runC $
          obsUnitsC obs
            .| unitTypeC (toEnum' $ u ^. #unitType :: UnitTypeId)
            .| filterC (\x -> tilePos x == tilePos u)
  pure . TargetUnit . fromMaybe u $ target'
updateTarget t@(TargetPos{}) = pure t

cleanupNodeProgram :: (HasGrid d, HasPlanGraph d) => NodeProgram -> StepMonad d ()
cleanupNodeProgram ProgramEmpty = pure ()
cleanupNodeProgram (BuildStructure uid phase) =
  case phase of
    BSReserving -> pure ()
    BSWaitResources cost -> agentModifyReservedCost (+ cost)
    BSGathering cost -> agentModifyReservedCost (+ cost)
    BSWaitBuilder cost _ target _ -> do
      agentModifyReservedCost (+ cost)
      releaseReservedTarget uid target
    BSMove cost _ target _ -> do
      agentModifyReservedCost (+ cost)
      releaseReservedTarget uid target
    BSIssued cost _ target _ -> do
      agentModifyReservedCost (+ cost)

      releaseReservedTarget uid target
    BSAccepted _ target _ _ -> do
      releaseReservedTarget uid target
    BSMonitoring _ target -> do
      releaseReservedTarget uid target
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
    BuildStructure _ (BSIssued{}) -> True
    BuildStructure _ (BSAccepted{}) -> True
    BuildStructure _ BSMonitoring{} -> True
    TrainUnit _ (TUGathering{}) -> True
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
    BSWaitBuilder _ _ target _ -> Just (tilePos target)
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
  (HasObs d) =>
  Unit ->
  UnitTypeId ->
  Target ->
  Bool ->
  StepMonad d ()
commandBuild builder uid target isQueued = do
  si <- agentStatic
  let ability = unitToAbility (unitTraits si) uid
      action =
        case target of
          TargetPos pos -> PointCommand ability [builder] (toPoint2D pos)
          TargetUnit targetUnit -> UnitCommand ability [builder] targetUnit
  if isQueued then command [Queued action] else command [action]

commandBuildAction ::
  (HasObs d) =>
  Unit ->
  UnitTypeId ->
  Target ->
  Bool ->
  StepMonad d Action
commandBuildAction builder uid target isQueued = do
  si <- agentStatic
  let ability = unitToAbility (unitTraits si) uid
      action =
        case target of
          TargetPos pos -> PointCommand ability [builder] (toPoint2D pos)
          TargetUnit targetUnit -> UnitCommand ability [builder] targetUnit
  if isQueued then pure (Queued action) else pure action

commandMoveToTarget ::
  (HasObs d, HasPlanGraph d) =>
  Unit ->
  Target ->
  Bool ->
  StepMonad d ()
commandMoveToTarget builder target queued = do
  graph <- agentGet <&> (^. planGraphL)
  let moveAction = PointCommand MOVE [builder] (toPoint2D . tilePos $ target)
      action
        | queued = Queued moveAction
        | otherwise = moveAction
  command [action]

unitHasOrder :: AbilityId -> Unit -> Bool
unitHasOrder order u = order `elem` unitOrders u

formatUnitOrders :: Unit -> String
formatUnitOrders = show . unitOrders

traceBuilderOrders ::
  (HasObs d) => PlanNodeRef -> BuildStructurePhase -> UnitTypeId -> StepMonad d ()
traceBuilderOrders iid phase uid =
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
      Nothing ->
        traceM . fmt $
          "[plan][builder-orders][" +|| iid ||+ "] " +|| uid ||+ " builder missing: " +|| builder ||+ ""
      Just unit ->
        traceM . fmt $
          "[plan][builder-orders]["
            +|| iid
            ||+ "]"
            +|| uid
            ||+ " builder="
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
                          "[plan][targetInProgress] unit pos: "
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

buildPhaseTimedOut :: Word32 -> Word32 -> Int -> Bool
buildPhaseTimedOut now startedAt distance =
  now >= startedAt
    -- TODO: naive penalty add some time to reach the target
    && now - startedAt > buildStartTimeoutFrames + (fromIntegral distance * 10)

liftTrainStepResult :: UnitTypeId -> TrainPhaseStepResult -> IntentStepResult
liftTrainStepResult = liftLeafStepResult TrainUnit

liftLeafStepResult ::
  (UnitTypeId -> leafPhase -> NodeProgram) -> UnitTypeId -> StepResult leafPhase -> IntentStepResult
liftLeafStepResult wrap outer = fmap (wrap outer)

isOrderActive :: Unit -> Target -> Bool
isOrderActive builder target =
  case listToMaybe (builder ^. #orders) of
    Nothing -> False
    Just order ->
      let ability = toEnum' (order ^. #abilityId)
       in if ability == MOVE
            then orderTargetsPosition order target
            else False -- ability == buildAbility && orderTargetsTarget order target
 where
  orderTargetsPosition :: R.UnitOrder -> Target -> Bool
  orderTargetsPosition order expected =
    case order ^. #maybe'target of
      Just (R.UnitOrder'TargetWorldSpacePos pos) ->
        tilePos pos == tilePos expected
      _ -> False

  orderTargetsTarget :: R.UnitOrder -> Target -> Bool
  orderTargetsTarget order expected =
    case order ^. #maybe'target of
      Just (R.UnitOrder'TargetWorldSpacePos pos) ->
        tilePos pos == tilePos expected
      Just (R.UnitOrder'TargetUnitTag tag) ->
        case expected of
          TargetUnit unit -> tag == unit ^. #tag
          TargetPos _ -> False
      _ -> False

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
          -- TODO: organize as goNextFrame = | guards
          placement <-
            maybe
              (findPlacementTarget uid)
              (findPlacementTargetNear uid)
              placementAnchor
          mbBuilder <- maybe (pure Nothing) agentFindBuilder placement
          case mbBuilder of
            Nothing -> retryNextFrame
            Just builder -> do
              traceM ("[plan][gathering] placement for " ++ show uid ++ " : " ++ show placement)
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
                  reserveLandForTarget uid target
                  let queued = not $ isUnitAvailable builder
                  frame <- (^. #gameLoop) <$> agentObs
                  if queued
                    then do
                      goNextFrame (BSWaitBuilder reserved (builder ^. #tag) target frame)
                    else do
                      commandMoveToTarget builder target False
                      commandBuild (fromJust mbBuilder) uid target True
                      goNextFrame (BSIssued reserved (builder ^. #tag) target frame)
        BSWaitBuilder reserved builder target startFrame -> do
          frame <- (^. #gameLoop) <$> agentObs
          mbBuilder <- (`getUnit` builder) <$> agentObs
          -- it's our builder, as soon as it idle or redirected back to harvesting - we can assign our task to it
          let isOurTurn = isUnitAvailable <$> mbBuilder
              builder = fromJust mbBuilder
              -- updating the target, so geyser snapshots (from fog of war) are replaced with actual units
              -- target <- updateTarget target
              advance
                | isNothing mbBuilder = do
                    traceM ("[plan][error]: missing builder for " ++ show target)
                    stepDoneResult currentPhase PlanFailed Nothing
                | isOurTurn == Just True = do
                    traceM ("[plan][BSWaitBuilder]: its our turn!" ++ show target)
                    commandMoveToTarget builder target False
                    goNextFrame (BSMove reserved (builder ^. #tag) target frame)
                | otherwise = retryNextFrame
          advance
        BSMove reserved builder target startFrame -> do
          frame <- (^. #gameLoop) <$> agentObs
          mbBuilder <- (`getUnit` builder) <$> agentObs
          -- updating the target, so geyser snapshots (from fog of war) are replaced with actual units
          target <- updateTarget target
          let mbDistToTarget = distManhattan target <$> mbBuilder
              timedOut = maybe False (buildPhaseTimedOut frame startFrame) mbDistToTarget
              advanceMovePhase
                | isNothing mbBuilder = do
                    traceM ("[plan][error]: missing builder for " ++ show target)
                    stepDoneResult currentPhase PlanFailed Nothing
                | maybe False (< 5) mbDistToTarget = do
                    traceM $ "[plan] target reached. issue build command" ++ show uid ++ " " ++ show target
                    obs <- agentObs
                    -- prepend build action to the list of already queued
                    let builderActions = unitOrdersToActions obs (fromJust mbBuilder)
                    buildAction <- commandBuildAction (fromJust mbBuilder) uid target False
                    command $ buildAction : [Queued a | a <- builderActions]
                    goNextFrame (BSIssued reserved builder target frame)
                | timedOut = do
                    traceM ("[error]: timeout for " ++ show (target, mbBuilder))
                    stepDoneResult currentPhase PlanFailed Nothing
                | otherwise = retryNextFrame
          traceM . fmt $
            "[plan][BSMove]: " +|| builder ||+ " dist target " +|| mbDistToTarget ||+ " " +|| target ||+ ""
          advanceMovePhase
        BSIssued reserved builder target startFrame -> do
          obs <- agentObs
          si <- agentStatic
          frame <- (^. #gameLoop) <$> agentObs
          let ability = unitToAbility (unitTraits si) uid
              mbBuilder = getUnit obs builder
              mbDistToTarget = distManhattan target <$> mbBuilder
              timedOut = maybe False (buildPhaseTimedOut frame startFrame) mbDistToTarget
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
                    agentModifyReservedCost (+ reserved)
                    goNextFrame (BSAccepted builder target frame (fromJust mbDistToTarget))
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
        TUAwaitSpawn producerTag targetCount -> do
          obs <- agentObs
          let currentCount = length (runC (unitsSelf obs .| unitTypeC uid))
              producerDestroyed = null . runC $ unitsSelf obs .| filterC (\x -> x ^. #tag == producerTag)
              nextStep
                | producerDestroyed = stepDoneResult currentPhase PlanFailed Nothing
                | currentCount >= targetCount = stepDoneResult currentPhase PlanCompleted Nothing
                | otherwise = retryNextFrame
          nextStep

tickProgram ::
  (HasObs d, HasGrid d, HasPlanGraph d) =>
  Maybe TilePos ->
  PlanNodeRef ->
  NodeProgram ->
  StepMonad d IntentStepResult
tickProgram _ _ ProgramEmpty = stepDoneResult ProgramEmpty PlanCompleted Nothing
tickProgram anchor ref (BuildStructure uid phase) = tickBuildStructure ref uid anchor phase
tickProgram _ ref (TrainUnit uid phase) = tickTrainUnit ref uid phase

runNodeProgramLoop ::
  (HasObs d, HasGrid d, HasPlanGraph d) =>
  Maybe TilePos ->
  PlanNodeRef ->
  NodeProgram ->
  StepMonad d (StepResult NodeProgram)
runNodeProgramLoop anchor ref pr = do
  result <- stepLoop maxNodeTransitionsPerFrame pr
  case result of
    StepDone PlanCompleted program _ -> cleanupNodeProgram program >> pure result
    StepDone PlanFailed program _ -> cleanupNodeProgram program >> pure result
    StepDone (PlanNeedsPrerequisite uid) _ _ -> ensurePrerequisite uid >> pure result
    StepNeed uid -> ensurePrerequisite uid >> pure result
    _ -> pure result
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
  traceM . show $ graph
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
          NodeCompleted -> void . traceM $ fmt ("[plan][" +|| node ||+ "][node] complete")
          NodeFailed -> void . traceM $ fmt ("[plan][error][" +|| node ||+ "][node] failed")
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
                traceM $ "[plan][error] failed dependency in node " ++ show node
                traceM $ "[plan][error] the status is " ++ show (pnStatus node)
                when (pnStatus node == NodeActive) (cleanupNodeProgram (pnProgram node))
                setNode node{pnDependencies = [], pnStatus = NodeFailed}
              else
                if not dependenciesReady || (isJust (pnAnchor node) && isNothing anchorPosition)
                  then pure ()
                  else do
                    let readyNode = node{pnDependencies = []}
                    case pnProgram node of
                      ProgramEmpty -> pure ()
                      BuildStructure uid phase -> traceBuilderOrders ref phase uid
                      TrainUnit _ _ -> pure ()
                    result <- runNodeProgramLoop anchorPosition ref (pnProgram readyNode)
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
                    setNode readyNode{pnProgram = program', pnStatus = status}

  setNode node =
    agentModify (planGraphL %~ \graph -> graph{pgNodes = Map.insert (pnRef node) node (pgNodes graph)})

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
