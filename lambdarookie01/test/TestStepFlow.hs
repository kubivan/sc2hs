{-# LANGUAGE OverloadedLabels #-}

module TestStepFlow (stepFlowTests) where

import Actions (Action (..))
import Agent (StepPlan (..))
import Bot (BotPhase (..), agentStepPhase, targetProducerCount)
import BotDynamicState (BotDynamicState (..))
import Data.HashMap.Strict qualified as HashMap
import Data.Map qualified as Map
import Data.ProtoLens (defMessage)
import Lens.Micro ((&), (.~))
import Observation (Cost (..))
import Intent
import PlanM
import ResourceFlow (CostRate (..))
import SC2.Grid (gridFromLines)
import SC2.Ids.AbilityId (AbilityId (NEXUSTRAINPROBE))
import SC2.Ids.UnitTypeId (UnitTypeId (ProtossAssimilator, ProtossNexus, ProtossPylon))
import SC2.Proto.Data (Alliance (Self))
import SC2.Proto.Data qualified as Proto
import StepMonad (StaticInfo (..), runStepM)
import StepMonadUtils (agentCanAfford, agentCanAffordWith)
import Test.Hspec
import TestFixtures (mkDynamicState, mkObservation, mkStaticInfo, mockUnit)
import Units (fromEnum')

stepFlowTests :: Spec
stepFlowTests = describe "Step flow (mocked)" $ do
  it "ceil-scales producer count from income and respects the producer cap" $ do
    targetProducerCount (CostRate 150 60) (CostRate 100 50) 4 `shouldBe` 2
    targetProducerCount (CostRate 1000 1000) (CostRate 100 50) 4 `shouldBe` 4

  it "Opening schedules probe training and transitions into BuildOrderExecutor" $ do
    let grid = gridFromLines ["          ", "          ", "          "]
        nexus = mockUnit 1 ProtossNexus Self (3, 3, 0)
        obs0 = mkObservation [nexus] 0
        ds0 = mkDynamicState obs0 grid
        staticInfo = mkStaticInfo grid
        abilities = HashMap.empty
        (phase', StepPlan cmds _ _, _) = runStepM staticInfo abilities ds0 (agentStepPhase Opening)

    phaseTag phase' `shouldBe` "BuildOrderExecutor"
    cmds `shouldSatisfy` any isProbeTrain

  it "BuildOrderExecutor stores the opening as an edge-triggered intent chain" $ do
    let grid = gridFromLines ["          ", "          ", "          "]
        ds0 = mkDynamicState (mkObservation [] 0) grid
        opening =
          Just $
            pThen AfterSpawn
              (intentBuildStructure ProtossPylon)
              (intentBuildStructure ProtossAssimilator)
        (opening', _, ds') =
          runStepM (mkStaticInfo grid) HashMap.empty ds0 (runBO Map.empty opening)

    opening' `shouldSatisfy` maybe False (const True)
    case Map.lookup buildOrderIntentId (dsIntents ds') of
      Just runtime ->
        case intentProgram runtime of
          PThen AfterSpawn
            (PBuildStructure ProtossPylon BSReserving)
            (PBuildStructure ProtossAssimilator BSReserving) ->
              pure ()
          _ -> expectationFailure "build order should be stored as a chained intent"
      Nothing -> expectationFailure "build-order intent should be spawned"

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

isProbeTrain :: Action -> Bool
isProbeTrain (SelfCommand ability _) = ability == NEXUSTRAINPROBE
isProbeTrain _ = False
