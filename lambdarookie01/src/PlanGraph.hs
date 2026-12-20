module PlanGraph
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
  , PlanStatus (..)
  , HasPlanGraph (..)
  , activeBuildAssignments
  , hasActiveBuildForBuilder
  )
where

import Actions (UnitTag)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Word (Word32)
import Lens.Micro (Lens')
import Observation (Cost)
import SC2.Ids.UnitTypeId (UnitTypeId)
import Target (Target)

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
  | -- wait until previous builder action is complete
    BSWaitBuilder Cost UnitTag Target Word32
  | BSMove Cost UnitTag Target Word32
  | BSIssued Cost UnitTag Target Word32
  | -- builder, unit, startFrame, distance
    BSAccepted UnitTag Target Word32 Int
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
  , pgReservedTargets :: Set.Set (UnitTypeId, Target)
  }
  deriving (Show)

hasActiveBuildForBuilder :: UnitTag -> PlanGraph -> Bool
hasActiveBuildForBuilder builder graph = any isAssignedBuild (Map.elems (pgNodes graph))
 where
  isAssignedBuild node =
    pnStatus node == NodeActive
      && case pnProgram node of
        BuildStructure _ phase -> fmap fst (buildPhaseAssignment phase) == Just builder
        _ -> False

activeBuildAssignments :: PlanGraph -> [(UnitTag, Target)]
activeBuildAssignments graph = mapMaybe assignment (Map.elems (pgNodes graph))
 where
  assignment node
    | pnStatus node /= NodeActive = Nothing
    | otherwise =
        case pnProgram node of
          BuildStructure _ phase -> buildPhaseAssignment phase
          _ -> Nothing

buildPhaseAssignment :: BuildStructurePhase -> Maybe (UnitTag, Target)
buildPhaseAssignment phase =
  case phase of
    BSMove _ tag target _ -> Just (tag, target)
    BSIssued _ tag target _ -> Just (tag, target)
    BSAccepted tag target _ _ -> Just (tag, target)
    BSMonitoring tag target -> Just (tag, target)
    _ -> Nothing

emptyPlanGraph :: PlanGraph
emptyPlanGraph = PlanGraph 0 Map.empty Set.empty

type PlanOutcomeStore = Map PlanNodeRef PlanStatus

class HasPlanGraph d where
  planGraphL :: Lens' d PlanGraph
  reservedCostL :: Lens' d Cost
