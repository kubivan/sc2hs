module Intent where

import Actions (Action (PointCommand, SelfCommand, UnitCommand), UnitTag)
import AgentBulidUtils
import Conduit (filterC, findC, runConduitPure, (.|))
import Data.Function (on)
import Data.Functor ((<&>))
import Data.HashMap.Strict qualified as HashMap
import Data.List (find, sortBy)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromJust, fromMaybe, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Word (Word32)
import Debug.Trace (trace, traceM)
import Fmt (build, fmt, (+||), (||+))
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
import StepMonadUtils (abilityAvailableForUnit, agentCanAfford, agentCanAffordWith, agentUnitCost)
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

{- | Declarative intent composition via sequential combinators and edge-triggered sequences.

Production usage pattern in stepTowardsTechGoal or build-order sequencing:
  buildPylonIntent `andThen` buildAssimilatorIntent

Semantics:
  - andThen: left completes -> run right; left fails/timeout → fail parent (fail-fast)
  - PThen: activate the right intent when the left intent reaches its edge
  - Cleanup: recursive walkthrough combinators; active sequence entries are cleaned
  - Timeout: uniform across all intents via buildPhaseTimedOut (build-phase only, no train timeout)
  - Status propagation: NeedPrerequisite blocks sequence progression; running propagates from active entries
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

data IntentProgram d
  = PBuildStructure UnitTypeId BuildStructurePhase
  | PTrainUnit UnitTypeId TrainUnitPhase
  | PAndThen (IntentProgram d) (IntentProgram d)
  | PThen EdgeTrigger (IntentProgram d) (IntentProgram d)
  | PThenRunning EdgeTrigger (IntentBranch d) (IntentBranch d)
  deriving (Show)

data IntentBranch d
  = BranchRunning (IntentProgram d)
  | BranchFinished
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

data IntentsRuntime d = IntentsRuntime
  { isrRunninIntents :: [IntentRuntime d]
  }

advanceRuntime :: IntentProgram d -> IntentRuntime d -> IntentRuntime d
advanceRuntime nextProgram runtime = runtime{intentProgram = nextProgram}

type IntentStore d = Map IntentId (IntentRuntime d)
type IntentOutcomeStore = Map IntentId IntentStatus

class HasBuildIntents d where
  buildIntentsL :: Lens' d (IntentStore d)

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

andThen :: IntentProgram d -> IntentProgram d -> IntentProgram d
andThen = PAndThen

pThen :: EdgeTrigger -> IntentProgram d -> IntentProgram d -> IntentProgram d
pThen = PThen

afterIssue :: IntentProgram d -> IntentProgram d -> IntentProgram d
afterIssue = pThen AfterIssue

afterSpawn :: IntentProgram d -> IntentProgram d -> IntentProgram d
afterSpawn = pThen AfterSpawn

afterComplete :: IntentProgram d -> IntentProgram d -> IntentProgram d
afterComplete = pThen AfterComplete

infixr 1 `afterIssue`, `afterSpawn`, `afterComplete`

intentExpandFull :: IntentProgram d
intentExpandFull =
  intentBuildStructure ProtossNexus
    `afterSpawn` intentBuildStructure ProtossAssimilator
    `afterSpawn` intentBuildStructure ProtossPylon
    `afterSpawn` intentBuildStructure ProtossAssimilator

matchIntentFromError :: [IssuedCommand] -> PendingActionError -> Maybe IntentId
matchIntentFromError issued err =
  icIntentId <$> find (isMatch err) (reverse issued)
 where
  isMatch e ic = paeUnitTag e == icUnitTag ic && paeAbilityId e == icAbilityId ic

releaseLandTarget :: (HasGrid d) => UnitTypeId -> Target -> StepMonad d ()
releaseLandTarget uid (TargetPos pos) =
  agentModifyGrid (\grid -> removeMark grid (getFootprint uid) pos)
releaseLandTarget _ (TargetUnit _) = pure ()

cleanupIntent :: (HasGrid d, HasReservedCost d) => IntentProgram d -> StepMonad d ()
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
    BSMonitoring _ target -> releaseLandTarget uid target
cleanupIntent (PTrainUnit _ phase) =
  case phase of
    TUWaiting -> pure ()
    -- Training reserve is released eagerly when the train command is issued.
    TUGathering _ -> pure ()
cleanupIntent (PAndThen left _) = cleanupIntent left
cleanupIntent (PThen _ left right) = cleanupIntent left >> cleanupIntent right
cleanupIntent (PThenRunning _ left right) =
  cleanupBranch left >> cleanupBranch right
 where
  cleanupBranch (BranchRunning program) = cleanupIntent program
  cleanupBranch BranchFinished = pure ()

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

stepBlock :: IntentProgram d -> StepMonad d (IntentStepResult d)
stepBlock = stepBlockResult

stepContinue :: IntentProgram d -> StepMonad d (IntentStepResult d)
stepContinue = stepContinueResult

stepNeed :: UnitTypeId -> StepMonad d (IntentStepResult d)
stepNeed = stepNeedResult

andThenStep ::
  IntentProgram d -> IntentStepResult d -> IntentStepResult d
andThenStep right leftStep =
  case leftStep of
    StepDone IntentCompleted _ _ -> StepContinue right
    StepDone status activeLeft result -> StepDone status (PAndThen activeLeft right) result
    StepNeed uid -> StepNeed uid
    _ -> fmap (`PAndThen` right) leftStep

pThenEdgeReached :: EdgeTrigger -> IntentProgram d -> IntentStepResult d -> Bool
pThenEdgeReached trigger = isPhaseReached (triggerPhase trigger)

triggerPhase :: EdgeTrigger -> IntentPhase
triggerPhase AfterIssue = PhaseIssued
triggerPhase AfterSpawn = PhaseSpawned
triggerPhase AfterComplete = PhaseCompleted

isPhaseReached :: IntentPhase -> IntentProgram d -> IntentStepResult d -> Bool
isPhaseReached PhaseIssued program _ =
  case program of
    PBuildStructure _ (BSIssued _ _ _ _) -> True
    PBuildStructure _ (BSAccepted _ _ _ _) -> True
    PBuildStructure _ BSMonitoring{} -> True
    PTrainUnit _ (TUGathering _) -> True
    _ -> False
isPhaseReached PhaseSpawned program result =
  case result of
    StepStarted _ _ -> True
    _ ->
      case program of
        PBuildStructure _ BSMonitoring{} -> True
        _ -> False
isPhaseReached PhaseCompleted _ result =
  case result of
    StepDone IntentCompleted _ _ -> True
    _ -> False

pThenStep ::
  (HasObs d, HasGrid d, HasReservedCost d) =>
  EdgeTrigger ->
  IntentId ->
  IntentProgram d ->
  IntentProgram d ->
  StepMonad d (IntentStepResult d)
pThenStep trigger iid left right =
  do
    leftResult <- tickProgram Nothing iid left
    case leftResult of
      StepNeed uid -> stepNeedResult uid
      StepDone IntentFailed nextLeft _ ->
        stepDoneResult (PThen trigger nextLeft right) IntentFailed Nothing
      StepDone IntentCompleted _ _ -> tickProgram Nothing iid right
      _ -> do
        let nextLeft =
              case leftResult of
                StepBlock program -> program
                StepContinue program -> program
                StepStarted _ program -> program
                StepDone status program hint -> program
                StepNeed _ -> left
        if pThenEdgeReached trigger nextLeft leftResult
          then do
            rightResult <- tickProgram Nothing iid right
            pThenRunningStepResult trigger (BranchRunning nextLeft) right rightResult
          else case leftResult of
            StepBlock _ -> stepBlockResult (PThen trigger nextLeft right)
            StepContinue _ -> stepContinueResult (PThen trigger nextLeft right)
            StepStarted pos _ -> pure (StepStarted pos (PThen trigger nextLeft right))
            StepDone status program hint -> stepDoneResult (PThen trigger program right) status hint
            StepNeed uid -> stepNeedResult uid

pThenRunningStepResult ::
  EdgeTrigger ->
  IntentBranch d ->
  IntentProgram d ->
  IntentStepResult d ->
  StepMonad d (IntentStepResult d)
pThenRunningStepResult trigger left right rightResult =
  case rightResult of
    StepNeed uid -> stepNeedResult uid
    StepDone IntentFailed nextRight _ ->
      stepDoneResult (PThenRunning trigger left (BranchRunning nextRight)) IntentFailed Nothing
    StepDone IntentCompleted _ _ ->
      stepBlockResult (PThenRunning trigger left BranchFinished)
    StepBlock nextRight ->
      stepBlockResult (PThenRunning trigger left (BranchRunning nextRight))
    StepContinue nextRight ->
      stepContinueResult (PThenRunning trigger left (BranchRunning nextRight))
    StepStarted pos nextRight ->
      pure (StepStarted pos (PThenRunning trigger left (BranchRunning nextRight)))

pThenRunningStep ::
  (HasObs d, HasGrid d, HasReservedCost d) =>
  EdgeTrigger ->
  IntentId ->
  IntentBranch d ->
  IntentBranch d ->
  StepMonad d (IntentStepResult d)
pThenRunningStep trigger iid left right = do
  leftResult <- tickBranch left
  rightResult <- tickBranch right

  let leftNeed = branchNeed leftResult
      rightNeed = branchNeed rightResult
      nextLeft = advanceBranch left leftResult
      nextRight = advanceBranch right rightResult
      leftFailed = branchFailed leftResult
      rightFailed = branchFailed rightResult
      blocked = branchBlocked leftResult || branchBlocked rightResult
  case (leftNeed, rightNeed) of
    (Just uid, _) -> stepNeedResult uid
    (_, Just uid) -> stepNeedResult uid
    (Nothing, Nothing) ->
      if leftFailed || rightFailed
        then
          stepDoneResult (PThenRunning trigger nextLeft nextRight) IntentFailed Nothing
        else case (nextLeft, nextRight) of
          (BranchFinished, BranchFinished) ->
            stepDoneResult (PThenRunning trigger BranchFinished BranchFinished) IntentCompleted Nothing
          _ ->
            let next = PThenRunning trigger nextLeft nextRight
             in if blocked then stepBlockResult next else stepContinueResult next
 where
  tickBranch BranchFinished = pure Nothing
  tickBranch (BranchRunning program) = Just <$> tickProgram Nothing iid program

  branchNeed Nothing = Nothing
  branchNeed (Just (StepNeed uid)) = Just uid
  branchNeed _ = Nothing

  branchFailed (Just (StepDone IntentFailed _ _)) = True
  branchFailed _ = False

  branchBlocked (Just (StepBlock _)) = True
  branchBlocked _ = False

  advanceBranch BranchFinished _ = BranchFinished
  advanceBranch (BranchRunning _) Nothing = BranchFinished
  advanceBranch _ (Just (StepDone IntentCompleted _ _)) = BranchFinished
  advanceBranch _ (Just (StepBlock next)) = BranchRunning next
  advanceBranch _ (Just (StepContinue next)) = BranchRunning next
  advanceBranch _ (Just (StepStarted _ next)) = BranchRunning next
  advanceBranch _ (Just (StepDone _ next _)) = BranchRunning next
  advanceBranch active (Just (StepNeed _)) = active

-- processActionErrorFeedback ::
--     (HasObs d, HasBuildIntents d, HasReservedCost d, HasGrid d) =>
--     StepMonad d IntentOutcomeStore
-- processActionErrorFeedback = do
--     frame <- (^. #gameLoop) <$> agentObs
--     ds <- agentGet
--     let errors = ds ^. pendingActionErrorsL
--         issued = ds ^. issuedCommandsL
--         matchedIntentIds = catMaybes (map (matchIntentFromError issued) errors)
--         prunedIssued = filter (not . tooOld frame) issued
--
--     agentModify (pendingActionErrorsL .~ [])
--     agentModify (issuedCommandsL .~ prunedIssued)
--
--     Map.fromList . catMaybes <$> mapM failIntentById matchedIntentIds
--   where
--     tooOld current ic = current >= icFrame ic && current - icFrame ic > feedbackRetentionFrames
--
--     failIntentById iid = do
--         current <- lookupIntent iid
--         case current of
--             Nothing -> pure Nothing
--             Just runtime -> do
--                 traceM ("[feedback] action error for " ++ show iid ++ ", failing intent")
--                 cleanupIntent (intentProgram runtime)
--                 removeIntent iid
--                 pure $ Just (iid, IntentFailed)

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
            +|| build (formatUnitOrders unit)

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
  (HasObs d, HasGrid d, HasReservedCost d) =>
  IntentId ->
  UnitTypeId ->
  BuildStructurePhase ->
  StepMonad d BuildPhaseStepResult
tickBuildPhase iid uid currentPhase =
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
              placement <- findPlacementTarget uid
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
  (HasObs d, HasGrid d, HasReservedCost d) =>
  IntentId ->
  UnitTypeId ->
  BuildStructurePhase ->
  StepMonad d (IntentStepResult d)
tickBuildStructure iid uid phase =
  fmap (fmap (PBuildStructure uid)) (tickBuildPhase iid uid phase)

tickTrainUnit ::
  (HasObs d, HasReservedCost d) =>
  IntentId ->
  UnitTypeId ->
  TrainUnitPhase ->
  StepMonad d (IntentStepResult d)
tickTrainUnit iid uid phase = liftTrainStepResult uid <$> tickTrainPhase iid uid phase

tickTrainPhase ::
  (HasObs d, HasReservedCost d) =>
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
  (HasObs d, HasGrid d, HasReservedCost d) =>
  Maybe TilePos ->
  IntentId ->
  IntentProgram d ->
  StepMonad d (IntentStepResult d)
tickProgram _ iid (PBuildStructure uid phase) = tickBuildStructure iid uid phase
tickProgram _ iid (PTrainUnit uid phase) = tickTrainUnit iid uid phase
tickProgram hint iid (PAndThen left right) = andThenStep right <$> tickProgram hint iid left
tickProgram _ iid (PThen trigger left right) = pThenStep trigger iid left right
tickProgram _ iid (PThenRunning trigger left right) = pThenRunningStep trigger iid left right

runIntent ::
  (HasObs d, HasGrid d, HasReservedCost d) =>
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
  (HasObs d, HasGrid d, HasReservedCost d) =>
  IntentRuntime d ->
  StepMonad d (IntentStepResult d)
intentTick rt = do
  traceM . fmt $ "[intent][" +|| intentId rt ||+ "] " +|| intentProgram rt ||+ ""
  case intentProgram rt of
    PBuildStructure _ phase -> traceBuilderOrders (intentId rt) phase
    PTrainUnit _ _ -> pure ()
    PAndThen _ _ -> pure ()
    PThen _ _ _ -> pure ()
    PThenRunning _ _ _ -> pure ()
  tickProgram Nothing (intentId rt) (intentProgram rt)

spawnIntentUnique :: (HasBuildIntents d, HasObs d) => IntentId -> IntentProgram d -> StepMonad d ()
spawnIntentUnique iid intent = do
  active <- intentExists iid
  traceM . fmt $ "[spawnIntentUnique] is_active:" +|| active ||+ ""
  if active then pure () else spawnIntent iid intent

intentEngine ::
  (HasObs d, HasGrid d, HasBuildIntents d, HasReservedCost d) =>
  StepMonad d IntentOutcomeStore
intentEngine = do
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
  (HasObs d, HasGrid d, HasBuildIntents d, HasReservedCost d) =>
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
