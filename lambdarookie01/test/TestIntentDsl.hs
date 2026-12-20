{-# LANGUAGE OverloadedLabels #-}

module TestIntentDsl (intentDslTests) where

import BotDynamicState (BotDynamicState (dsPlanGraph))
import AgentBulidUtils (findClosestBuilder)
import Data.HashMap.Strict qualified as HashMap
import Data.Map qualified as Map
import Data.ProtoLens (defMessage)
import Plan
import Lens.Micro ((&), (.~))
import Observation (Cost (..))
import SC2.Grid (gridFromLines)
import SC2.Ids.AbilityId (AbilityId (PROTOSSBUILDPYLON))
import SC2.Ids.UnitTypeId (UnitTypeId (ProtossNexus, ProtossPylon, ProtossProbe))
import SC2.Proto.Data (Alliance (Self))
import PlanGraph (activeBuildAssignments, hasActiveBuildForBuilder)
import StepMonad (runStepM)
import Target (Target (TargetPos))
import Test.Hspec
import TestFixtures (mkDynamicState, mkObservation, mkStaticInfo, mockUnit)

intentDslTests :: Spec
intentDslTests = describe "Plan graph" $ do
  it "composes dependencies and anchors into graph nodes" $ do
    let grid = gridFromLines ["          "]
        ds = mkDynamicState (mkObservation [] 0) grid
        (submitted, _, ds') =
          runStepM (mkStaticInfo grid) HashMap.empty ds $
            composeBuildOrder $ do
              nexus <- build ProtossNexus
              pylon <- afterSpawn nexus (buildNear nexus ProtossPylon)
              afterComplete pylon (buildNear nexus ProtossPylon)
        nodes = Map.elems (pgNodes (dsPlanGraph ds'))

    submitted `shouldBe` PlanNodeRef 3
    map pnStatus nodes `shouldBe` replicate 4 NodePending
    map pnDependencies nodes
      `shouldBe` [ [], [(PlanNodeRef 0, AfterSpawn)], [(PlanNodeRef 1, AfterComplete)]
                 , [(PlanNodeRef 0, AfterComplete), (PlanNodeRef 1, AfterComplete), (PlanNodeRef 2, AfterComplete)]
                 ]
    map pnAnchor nodes `shouldBe` [Nothing, Just (PlanNodeRef 0), Just (PlanNodeRef 0), Nothing]

  it "completes the build-order root after all nodes and propagates node failure" $ do
    let grid = gridFromLines ["          "]
        staticInfo = mkStaticInfo grid
        ds = mkDynamicState (mkObservation [] 0) grid
        (submitted, _, dsSubmitted) =
          runStepM staticInfo HashMap.empty ds $
            composeBuildOrder $ do
              _ <- build ProtossNexus
              _ <- build ProtossPylon
              pure ()
        dsWithEmptyPrograms =
          dsSubmitted
            { dsPlanGraph =
                (dsPlanGraph dsSubmitted)
                  { pgNodes = Map.map (\node -> node{pnProgram = ProgramEmpty}) (pgNodes (dsPlanGraph dsSubmitted))
                  }
            }
        (successOutcomes, _, dsAfterSuccess) =
          runStepM staticInfo HashMap.empty dsWithEmptyPrograms runPlanGraph
        failedGraph =
          (dsPlanGraph dsWithEmptyPrograms)
            { pgNodes =
                Map.adjust
                  (\node -> node{pnStatus = NodeFailed})
                  (PlanNodeRef 0)
                  (pgNodes (dsPlanGraph dsWithEmptyPrograms))
            }
        dsWithFailedNode = dsWithEmptyPrograms{dsPlanGraph = failedGraph}
        (failureOutcomes, _, dsAfterFailure) =
          runStepM staticInfo HashMap.empty dsWithFailedNode runPlanGraph

    submitted `shouldBe` PlanNodeRef 2
    Map.lookup (PlanNodeRef 2) successOutcomes `shouldBe` Just PlanCompleted
    Map.lookup (PlanNodeRef 2) failureOutcomes `shouldBe` Just PlanFailed
    Map.null (pgNodes (dsPlanGraph dsAfterSuccess)) `shouldBe` True
    Map.null (pgNodes (dsPlanGraph dsAfterFailure)) `shouldBe` True

  it "adds standalone build and train tasks to the same graph and counts planned units" $ do
    let grid = gridFromLines ["          "]
        pylon = mockUnit 101 ProtossPylon Self (3, 3, 0)
        nexus = mockUnit 102 ProtossNexus Self (5, 5, 0)
        ds = mkDynamicState (mkObservation [pylon, nexus] 0) grid
        staticInfo = mkStaticInfo grid
        (counts, _, ds') =
          runStepM staticInfo HashMap.empty ds $ do
            _ <- planBuild ProtossPylon
            _ <- planTrain ProtossProbe
            pylonCount <- expectedCount ProtossPylon
            probeCount <- expectedCount ProtossProbe
            pure (pylonCount, probeCount)
        trainNode = Map.findWithDefault (error "train node was not inserted") (PlanNodeRef 1) (pgNodes (dsPlanGraph ds'))

    counts `shouldBe` (2, 1)
    case pnProgram trainNode of
      TrainUnit ProtossProbe (TUWaiting 1) -> pure ()
      _ -> expectationFailure "training node should include its scheduled count"

  it "does not count a structure twice after it has spawned" $ do
    let grid = gridFromLines ["          "]
        pylon = mockUnit 101 ProtossPylon Self (3, 3, 0) & #buildProgress .~ 0.5
        ds = mkDynamicState (mkObservation [pylon] 0) grid
        graph =
          PlanGraph
            { pgNextRef = 1
            , pgNodes =
                Map.singleton
                  (PlanNodeRef 0)
                  (PlanNode (PlanNodeRef 0) [] Nothing NodeActive (BuildStructure ProtossPylon (BSMonitoring 101 (TargetPos (3, 3))))
                  )
            }
        ds' = ds{dsPlanGraph = graph}
        (count, _, _) =
          runStepM (mkStaticInfo grid) HashMap.empty ds' (expectedCount ProtossPylon)

    count `shouldBe` 1

  it "recognizes builders assigned in another active build phase" $ do
    let activeMove =
          PlanNode
            (PlanNodeRef 0)
            []
            Nothing
            NodeActive
            (BuildStructure ProtossPylon (BSMove (Cost 0 0) 101 (TargetPos (3, 3)) 0))
        activeIssue =
          PlanNode
            (PlanNodeRef 1)
            []
            Nothing
            NodeActive
            (BuildStructure ProtossNexus (BSIssued (Cost 0 0) 202 (TargetPos (4, 4)) 0))
        completedMove =
          PlanNode
            (PlanNodeRef 2)
            []
            Nothing
            NodeCompleted
            (BuildStructure ProtossPylon (BSIssued (Cost 0 0) 303 (TargetPos (5, 5)) 0))
        graph =
          emptyPlanGraph
            { pgNodes =
                Map.fromList
                  [ (PlanNodeRef 0, activeMove)
                  , (PlanNodeRef 1, activeIssue)
                  , (PlanNodeRef 2, completedMove)
                  ]
            }

    hasActiveBuildForBuilder 101 graph `shouldBe` True
    hasActiveBuildForBuilder 202 graph `shouldBe` True
    hasActiveBuildForBuilder 303 graph `shouldBe` False

  it "selects an active builder by its planned target, not its unrelated orders" $ do
    let activeBuilder =
          mockUnit 101 ProtossProbe Self (0, 0, 0)
            & #orders
              .~ [defMessage & #abilityId .~ fromIntegral (fromEnum PROTOSSBUILDPYLON)]
        availableBuilder = mockUnit 202 ProtossProbe Self (4, 4, 0)
        assignedTarget = TargetPos (8, 8)
        target = TargetPos (4, 4)
        graph =
          emptyPlanGraph
            { pgNodes =
                Map.singleton
                  (PlanNodeRef 0)
                  ( PlanNode
                      (PlanNodeRef 0)
                      []
                      Nothing
                      NodeActive
                      (BuildStructure ProtossPylon (BSMove (Cost 0 0) 101 assignedTarget 0))
                  )
            }
        obs = mkObservation [activeBuilder, availableBuilder] 0

    activeBuildAssignments graph `shouldBe` [(101, assignedTarget)]
    findClosestBuilder obs graph target `shouldBe` Just activeBuilder
