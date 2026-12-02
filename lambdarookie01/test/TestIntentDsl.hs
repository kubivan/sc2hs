{-# LANGUAGE OverloadedLabels #-}

module TestIntentDsl (intentDslTests) where

import BotDynamicState (BotDynamicState (dsPlanGraph))
import Data.HashMap.Strict qualified as HashMap
import Data.Map qualified as Map
import Plan
import Lens.Micro ((&), (.~))
import SC2.Grid (gridFromLines)
import SC2.Ids.UnitTypeId (UnitTypeId (ProtossNexus, ProtossPylon, ProtossProbe))
import SC2.Proto.Data (Alliance (Self))
import StepMonad (runStepM)
import Target (Target (TargetPos))
import Test.Hspec
import TestFixtures (mkDynamicState, mkObservation, mkStaticInfo, mockUnit)

intentDslTests :: Spec
intentDslTests = describe "Plan graph" $ do
  it "composes dependencies and anchors into graph nodes" $ do
    let order =
          composeBuildOrder $ do
            nexus <- build ProtossNexus
            pylon <- afterSpawn nexus (buildNear nexus ProtossPylon)
            afterComplete pylon (buildNear nexus ProtossPylon)
        grid = gridFromLines ["          "]
        ds = mkDynamicState (mkObservation [] 0) grid
        (submitted, _, ds') =
          runStepM (mkStaticInfo grid) HashMap.empty ds (submitBuildOrder order)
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
        order =
          composeBuildOrder $ do
            _ <- build ProtossNexus
            _ <- build ProtossPylon
            pure ()
        (submitted, _, dsSubmitted) =
          runStepM staticInfo HashMap.empty ds (submitBuildOrder order)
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
