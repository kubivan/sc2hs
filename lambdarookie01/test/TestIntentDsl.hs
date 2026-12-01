{-# LANGUAGE OverloadedLabels #-}

module TestIntentDsl (intentDslTests) where

import BotDynamicState (BotDynamicState)
import Data.HashMap.Strict qualified as HashMap
import Intent
import Observation (Cost (Cost))
import SC2.Grid (gridFromLines)
import SC2.Ids.UnitTypeId
  ( UnitTypeId
      ( ProtossAssimilator
      , ProtossGateway
      , ProtossProbe
      , ProtossPylon
      )
  )
import SC2.Proto.Data (Alliance (Self))
import Lens.Micro ((&), (.~))
import StepMonad (runStepM)
import Target (Target (TargetPos))
import Test.Hspec
import TestFixtures (mkDynamicState, mkObservation, mkStaticInfo, mockUnit)

intentDslTests :: Spec
intentDslTests = describe "Intent DSL combinators" $ do
  it "andThen executes next intent after completion" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "andThen-complete"
            , intentProgram =
                andThen
                  (PBuildStructure ProtossPylon (BSMonitoring 1 (TargetPos (3, 3))))
                  (PBuildStructure ProtossPylon (BSMonitoring 1 (TargetPos (4, 4))))
            , intentStartedFrame = 0
            }
        pylonA = mockUnit 101 ProtossPylon Self (3, 3, 0)
        pylonB = mockUnit 102 ProtossPylon Self (4, 4, 0)
        ds = mkDynamicState (mkObservation [pylonA, pylonB] 200) (gridFromLines ["          "])

    snd (runIntentInTest ds rt) `shouldBe` IntentCompleted

  it "andThen waits until the first structure is complete" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "andThen-waits-for-completion"
            , intentProgram =
                andThen
                  (PBuildStructure ProtossPylon (BSMonitoring 1 (TargetPos (3, 3))))
                  (PBuildStructure ProtossPylon (BSMonitoring 2 (TargetPos (4, 4))))
            , intentStartedFrame = 0
            }
        partialPylon = mockUnit 101 ProtossPylon Self (3, 3, 0) & #buildProgress .~ 0.5
        ds = mkDynamicState (mkObservation [partialPylon] 200) (gridFromLines ["          "])
        (runtime', status) = runIntentInTest ds rt

    status `shouldBe` IntentRunning
    case intentProgram runtime' of
      PAndThen (PBuildStructure ProtossPylon (BSMonitoring 1 _)) _ -> pure ()
      _ -> expectationFailure "the second branch should wait while the first is incomplete"

  it "andThen keeps the active branch when it fails in the same frame" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "andThen-active-failure"
            , intentProgram =
                andThen
                  (PBuildStructure ProtossPylon (BSMonitoring 1 (TargetPos (3, 3))))
                  (PBuildStructure ProtossPylon (BSAccepted 777 (TargetPos (4, 4)) 0 0))
            , intentStartedFrame = 0
            }
        pylon = mockUnit 101 ProtossPylon Self (3, 3, 0)
        ds = mkDynamicState (mkObservation [pylon] 200) (gridFromLines ["          "])
        (runtime', status) = runIntentInTest ds rt

    status `shouldBe` IntentFailed
    case intentProgram runtime' of
      PBuildStructure ProtossPylon (BSAccepted 777 _ _ _) -> pure ()
      _ -> expectationFailure "failure should retain the active second branch for cleanup"

  it "andThen fails fast when first branch fails" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "andThen-fail-fast"
            , intentProgram =
                andThen
                  (PBuildStructure ProtossPylon (BSAccepted 777 (TargetPos (20, 20)) 0 0))
                  (PBuildStructure ProtossPylon (BSMonitoring 1 (TargetPos (3, 3))))
            , intentStartedFrame = 0
            }
        pylon = mockUnit 101 ProtossPylon Self (3, 3, 0)
        ds = mkDynamicState (mkObservation [pylon] 200) (gridFromLines ["          "])

    snd (runIntentInTest ds rt) `shouldBe` IntentFailed

  it "andThen propagates NeedPrerequisite from active branch" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "andThen-need-propagation"
            , intentProgram =
                andThen
                  (PBuildStructure ProtossGateway (BSGathering (Cost 0 0)))
                  (PBuildStructure ProtossPylon (BSMonitoring 1 (TargetPos (3, 3))))
            , intentStartedFrame = 0
            }
        probe = mockUnit 301 ProtossProbe Self (2, 2, 0)
        ds = mkDynamicState (mkObservation [probe] 200) (gridFromLines ["          "])

    snd (runIntentInTest ds rt) `shouldBe` IntentNeedsPrerequisite ProtossPylon

  it "assimilator placement failure does not request a pylon" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "assimilator-no-geyser"
            , intentProgram =
                PBuildStructure ProtossAssimilator (BSGathering (Cost 75 0))
            , intentStartedFrame = 0
            }
        probe = mockUnit 303 ProtossProbe Self (2, 2, 0)
        ds = mkDynamicState (mkObservation [probe] 200) (gridFromLines ["          "])

    snd (runIntentInTest ds rt) `shouldBe` IntentRunning

  it "PThen AfterSpawn activates the right branch and keeps the left running" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "sequence-after-spawn"
            , intentProgram =
                PBuildStructure ProtossPylon (BSAccepted 101 (TargetPos (3, 3)) 0 0)
                  `afterSpawn`
                    PBuildStructure ProtossPylon (BSMonitoring 2 (TargetPos (4, 4)))
            , intentStartedFrame = 0
            }
        partialPylon = mockUnit 101 ProtossPylon Self (3, 3, 0) & #buildProgress .~ 0.5
        ds = mkDynamicState (mkObservation [partialPylon] 200) (gridFromLines ["          "])
        (runtime', status) = runIntentInTest ds rt

    status `shouldBe` IntentRunning
    case intentProgram runtime' of
      PThenRunning AfterSpawn
        (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring _ _)))
        (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring _ _))) ->
        pure ()
      _ -> expectationFailure "right branch should activate at the left structure spawn"

    let (runtimeNext, statusNext) = runIntentInTest ds runtime'
    statusNext `shouldBe` IntentRunning
    case intentProgram runtimeNext of
      PThenRunning AfterSpawn
        (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring _ _)))
        (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring _ _))) ->
          pure ()
      _ -> expectationFailure "running PThen should keep a flat running state across ticks"

  it "PThen AfterIssue activates the right branch after issue" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "sequence-after-issue"
            , intentProgram =
                pThen AfterIssue
                  (PBuildStructure ProtossPylon (BSIssued (Cost 100 0) 101 (TargetPos (3, 3)) 200))
                  (PBuildStructure ProtossPylon (BSMonitoring 102 (TargetPos (4, 4))))
            , intentStartedFrame = 0
            }
        builder = mockUnit 101 ProtossProbe Self (2, 2, 0)
        ds = mkDynamicState (mkObservation [builder] 200) (gridFromLines ["          "])
        (runtime', status) = runIntentInTest ds rt

    status `shouldBe` IntentRunning
    case intentProgram runtime' of
      PThenRunning AfterIssue
        (BranchRunning (PBuildStructure ProtossPylon (BSIssued _ 101 (TargetPos (3, 3)) _)))
        (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring 102 (TargetPos (4, 4))))) ->
          pure ()
      _ -> expectationFailure "right branch should activate at the left build issue"

  it "PThenRunning marks a completed branch without ticking it again" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "running-branch-completes"
            , intentProgram =
                PThenRunning AfterSpawn
                  (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring 101 (TargetPos (3, 3)))))
                  (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring 102 (TargetPos (4, 4)))))
            , intentStartedFrame = 0
            }
        leftPylon = mockUnit 101 ProtossPylon Self (3, 3, 0) & #buildProgress .~ 0.5
        rightPylon = mockUnit 102 ProtossPylon Self (4, 4, 0)
        ds = mkDynamicState (mkObservation [leftPylon, rightPylon] 200) (gridFromLines ["          "])
        (runtime', status) = runIntentInTest ds rt

    status `shouldBe` IntentRunning
    case intentProgram runtime' of
      PThenRunning AfterSpawn
        (BranchRunning (PBuildStructure ProtossPylon (BSMonitoring _ _)))
        BranchFinished ->
          pure ()
      _ -> expectationFailure "completed branches should be marked finished"

  it "PThen AfterComplete drops the head and starts the next intent" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "sequence-after-complete"
            , intentProgram =
                pThen AfterComplete
                  (PBuildStructure ProtossPylon (BSMonitoring 101 (TargetPos (3, 3))))
                  (PBuildStructure ProtossPylon (BSMonitoring 102 (TargetPos (4, 4))))
            , intentStartedFrame = 0
            }
        pylon = mockUnit 101 ProtossPylon Self (3, 3, 0)
        ds = mkDynamicState (mkObservation [pylon] 200) (gridFromLines ["          "])
        (runtime', status) = runIntentInTest ds rt

    status `shouldBe` IntentRunning
    case intentProgram runtime' of
      PBuildStructure ProtossPylon (BSMonitoring 102 (TargetPos (4, 4))) ->
        pure ()
      _ -> expectationFailure "completed head should be dropped and the next step started"

  it "andThen remains running when first branch blocks" $ do
    let rt =
          IntentRuntime
            { intentId = IntentId "andThen-running"
            , intentProgram =
                andThen
                  (PBuildStructure ProtossGateway (BSGathering (Cost 0 0)))
                  (PBuildStructure ProtossPylon (BSMonitoring 1 (TargetPos (3, 3))))
            , intentStartedFrame = 0
            }
        ds = mkDynamicState (mkObservation [] 200) (gridFromLines ["          "])

    snd (runIntentInTest ds rt) `shouldBe` IntentRunning

runIntentInTest ::
  BotDynamicState -> IntentRuntime BotDynamicState -> (IntentRuntime BotDynamicState, IntentStatus)
runIntentInTest ds rt =
  let staticInfo = mkStaticInfo (gridFromLines (replicate 12 "            "))
   in fst3 (runStepM staticInfo HashMap.empty ds (runIntent rt))

fst3 :: (a, b, c) -> a
fst3 (x, _, _) = x
