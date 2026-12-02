{-# LANGUAGE OverloadedLabels #-}

module TestStepFlow (stepFlowTests) where

import Bot (BotPhase (..), agentStepPhase, targetProducerCount)
import BotDynamicState (BotDynamicState (..))
import Data.HashMap.Strict qualified as HashMap
import Data.Map qualified as Map
import Data.ProtoLens (defMessage)
import Lens.Micro ((&), (.~))
import Observation (Cost (..))
import Plan
import ResourceFlow (CostRate (..))
import SC2.Grid (gridFromLines)
import SC2.Ids.UnitTypeId (UnitTypeId (ProtossAssimilator, ProtossNexus, ProtossProbe, ProtossPylon))
import SC2.Proto.Data (Alliance (Self))
import SC2.Proto.Data qualified as Proto
import StepMonad (StaticInfo (..), runStepM)
import Test.Hspec
import TestFixtures (mkDynamicState, mkObservation, mkStaticInfo, mockUnit)
import Units (fromEnum')

stepFlowTests :: Spec
stepFlowTests = describe "Step flow (mocked)" $ do
  it "ceil-scales producer count from income and respects the producer cap" $ do
    targetProducerCount (CostRate 150 60) (CostRate 100 50) 4 `shouldBe` 2
    targetProducerCount (CostRate 1000 1000) (CostRate 100 50) 4 `shouldBe` 4

  it "Opening schedules probe training in the shared graph" $ do
    let grid = gridFromLines (replicate 32 (replicate 32 ' '))
        nexus = mockUnit 1 ProtossNexus Self (3, 3, 0)
        obs0 = mkObservation [nexus] 0
        ds0 = mkDynamicState obs0 grid
        staticInfo = mkStaticInfo grid
        abilities = HashMap.empty
        (phase', _, ds') = runStepM staticInfo abilities ds0 (agentStepPhase Opening)

    phaseTag phase' `shouldBe` "BuildOrderExecutor"
    Map.elems (pgNodes (dsPlanGraph ds'))
      `shouldSatisfy` any
        (\node -> case pnProgram node of TrainUnit ProtossProbe _ -> True; _ -> False)
    case phase' of
      BuildOrderExecutor rootRef _ _ ->
        case Map.lookup rootRef (pgNodes (dsPlanGraph ds')) of
          Just root -> case pnProgram root of
            ProgramEmpty -> pure ()
            _ -> expectationFailure "build-order root should have an empty program"
          Nothing -> expectationFailure "build-order root should be installed in the graph"
      _ -> expectationFailure "Opening should enter BuildOrderExecutor"

  it "submits build-order tasks and their root into the shared graph" $ do
    let grid = gridFromLines ["          ", "          ", "          "]
        ds0 = mkDynamicState (mkObservation [] 0) grid
        opening =
          composeBuildOrder $ do
            pylon <- build ProtossPylon
            afterSpawn pylon (build ProtossAssimilator)
        (rootRef, _, ds') =
          runStepM (mkStaticInfo grid) HashMap.empty ds0 (submitBuildOrder opening)
        nodes = pgNodes (dsPlanGraph ds')

    Map.keys nodes `shouldBe` [PlanNodeRef 0, PlanNodeRef 1, PlanNodeRef 2]
    map pnDependencies (Map.elems nodes)
      `shouldBe` [ [], [(PlanNodeRef 0, AfterSpawn)]
                 , [(PlanNodeRef 0, AfterComplete), (PlanNodeRef 1, AfterComplete)]
                 ]
    rootRef `shouldBe` PlanNodeRef 2

  it "agentCanAfford applies global reserved penalty" $ do
    let grid = gridFromLines ["          "]
        pylonData :: Proto.UnitTypeData
        pylonData =
          defMessage
            & #unitId .~ fromIntegral (fromEnum' ProtossPylon)
            & #mineralCost .~ 80
            & #vespeneCost .~ 0
        staticInfo = (mkStaticInfo grid){unitTraits = HashMap.fromList [(ProtossPylon, pylonData)]}
        obs =
          mkObservation [] 0
            & #playerCommon . #minerals .~ 100
            & #playerCommon . #vespene .~ 0
        ds0 = (mkDynamicState obs grid){dsReservedCost = Cost (-25) 0}
        (result, _, _) = runStepM staticInfo HashMap.empty ds0 (agentCanAfford ProtossPylon)

    result `shouldBe` False

  it "intent-local reserve offsets global reserved penalty" $ do
    let grid = gridFromLines ["          "]
        pylonData :: Proto.UnitTypeData
        pylonData =
          defMessage
            & #unitId .~ fromIntegral (fromEnum' ProtossPylon)
            & #mineralCost .~ 80
            & #vespeneCost .~ 0
        staticInfo = (mkStaticInfo grid){unitTraits = HashMap.fromList [(ProtossPylon, pylonData)]}
        obs =
          mkObservation [] 0
            & #playerCommon . #minerals .~ 100
            & #playerCommon . #vespene .~ 0
        ds0 = (mkDynamicState obs grid){dsReservedCost = Cost (-25) 0}
        (result, _, _) = runStepM staticInfo HashMap.empty ds0 (agentCanAffordWith (Cost 20 0) ProtossPylon)

    result `shouldBe` True

phaseTag :: BotPhase -> String
phaseTag Opening = "Opening"
phaseTag BuildOrderExecutor{} = "BuildOrderExecutor"
phaseTag BuildArmyAndWin{} = "BuildArmyAndWin"
