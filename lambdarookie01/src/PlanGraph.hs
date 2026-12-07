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
  )
where

import Actions (UnitTag)
import Data.Map (Map)
import Data.Map qualified as Map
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

emptyPlanGraph :: PlanGraph
emptyPlanGraph = PlanGraph 0 Map.empty Set.empty

type PlanOutcomeStore = Map PlanNodeRef PlanStatus

class HasPlanGraph d where
  planGraphL :: Lens' d PlanGraph
  reservedCostL :: Lens' d Cost
