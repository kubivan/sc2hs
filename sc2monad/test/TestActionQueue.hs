{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedLabels #-}

module TestActionQueue (actionQueueTests) where

import Actions (Action (Queued, SelfCommand))
import Data.ProtoLens (decodeMessage, defMessage, encodeMessage)
import Lens.Micro ((&), (.~), (^.))
import Proto.S2clientprotocol.Raw_Fields qualified as R
import Proto.S2clientprotocol.Sc2api (Request)
import Proto.S2clientprotocol.Sc2api_Fields qualified as S
import SC2.Ids.AbilityId (AbilityId (HARVESTGATHERPROBE))
import SC2.Proto.Requests (requestAction)
import Test.Hspec

actionQueueTests :: Spec
actionQueueTests = describe "Action queue encoding" $ do
  it "queues an explicitly queued command even when it is first for the unit" $ do
    let unit = defMessage & #tag .~ 1
        request = requestAction [Queued (SelfCommand HARVESTGATHERPROBE [unit])] []
    case decodeMessage (encodeMessage request) :: Either String Request of
      Left err -> expectationFailure err
      Right decoded -> queueFlags decoded `shouldBe` [True]

  it "queues later commands for a unit in the same request" $ do
    let unit = defMessage & #tag .~ 1
        command = SelfCommand HARVESTGATHERPROBE [unit]
        request = requestAction [command, command] []
    case decodeMessage (encodeMessage request) :: Either String Request of
      Left err -> expectationFailure err
      Right decoded -> queueFlags decoded `shouldBe` [False, True]

queueFlags :: Request -> [Bool]
queueFlags request =
  map
    (^. S.actionRaw . R.unitCommand . R.queueCommand)
    (request ^. S.action . #actions)
