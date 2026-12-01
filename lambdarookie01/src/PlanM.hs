module PlanM where

import Control.Monad (foldM)
import Data.Map qualified as Map
import Debug.Trace (traceM)
import Fmt (fmt, (+||), (||+))
import Intent
import Lens.Micro
import SC2.Ids.UnitTypeId (UnitTypeId)
import StepMonad

type BuildOrder d = Maybe (IntentProgram d)

boFromUnits :: [UnitTypeId] -> BuildOrder d
boFromUnits [] = Nothing
boFromUnits (first : rest) =
  Just $ workflow $ do
    firstNode <- build first
    foldM (\previous uid -> afterComplete previous (build uid)) firstNode rest
    pure ()

buildOrderIntentId :: IntentId
buildOrderIntentId = IntentId "build-order"

runBO ::
  (HasObs d, HasGrid d, HasBuildIntents d, HasReservedCost d) =>
  IntentOutcomeStore -> BuildOrder d -> StepMonad d (BuildOrder d)
runBO _ Nothing = pure Nothing
runBO outcomes (Just program) = do
  frame <- agentObs <&> (^. #gameLoop)
  let boIntentId = buildOrderIntentId
  active <- intentExists boIntentId
  let status = Map.lookup boIntentId outcomes
  traceM . fmt $
    "["
      +|| frame
      ||+ "][runBo]["
      +|| boIntentId
      ||+ "] is_active: "
      +|| active
      ||+ " status: "
      +|| status
      ||+ ""
  if status == Just IntentCompleted
    then pure Nothing
    else
      if active
        then pure (Just program)
        else do
          spawnIntent boIntentId program
          pure (Just program)
