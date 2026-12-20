{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE ScopedTypeVariables #-}

module TestIntegrationRealGame (integrationRealGameTests) where

import Actions (getCmd, getExecutors)
import Agent (Agent (..), StepPlan (..))
import Bot (BotAgent (..), BotPhase (..))
import BotDynamicState (BotDynamicState (..))
import Conduit (filterC, (.|))
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, catch)
import Control.Monad (foldM, unless, void, when)
import Data.Function (on)
import Data.HashMap.Strict qualified as HashMap
import Data.List (find, groupBy, isInfixOf, sortOn)
import Data.Map qualified as Map
import Plan
  ( PlanGraph (pgNodes)
  , PlanNode (pnStatus)
  , PlanNodeStatus (NodeActive, NodePending)
  , afterSpawn
  , build
  , composeBuildOrder
  , runPlanGraph
  )
import Data.Maybe (catMaybes)
import Data.ProtoLens (defMessage)
import Data.ProtoLens.Labels ()
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import DummyBot (DummyBot (..))
import Lens.Micro ((&), (.~), (^.))
import Network.WebSockets qualified as WS
import Observation (Observation, findExpands, gridUpdate, obsUnitsC)
import PlanM (boFromUnits)
import Proto.S2clientprotocol.Common qualified as C
import Proto.S2clientprotocol.Error qualified as Error
import Proto.S2clientprotocol.Sc2api qualified as A
import SC2.Client (unitAbilities, unitAbilitiesRaw)
import SC2.Grid
import SC2.Ids.AbilityId (AbilityId (PROTOSSBUILDNEXUS), isBuildAbility)
import SC2.Ids.UnitTypeId
  ( UnitTypeId
      ( ProtossAssimilator
      , ProtossCyberneticsCore
      , ProtossGateway
      , ProtossNexus
      , ProtossPylon
      , ProtossProbe
      , ProtossRoboticsFacility
      )
  )
import SC2.Launcher.Participant (Participant (..))
import SC2.Proto.Data (Alliance (Self), Map (LocalMap))
import SC2.Proto.Requests qualified as Proto
import SC2.Spatial (distSquaredI, tilePos, toPoint2D)
import SC2.TilePos (TilePos)
import SC2.TechTree (unitToAbility)
import StepMonad (StaticInfo (unitTraits), runStepM)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeFileName)
import System.Process (readProcessWithExitCode)
import Test.Hspec
import Units (MapClusters, Unit, dbscan, isGeyser, isMineral, runC, toEnum')

integrationRealGameTests :: Spec
integrationRealGameTests =
  describe "Real game integration (opt-in)" $ do
    it "executes configured build order until buildings exist" $ do
      env <- integrationEnv
      case env of
        Nothing -> pendingWith "Set SC2_INTEGRATION=1 and SC2_TEST_MAP_PATH to run integration tests"
        Just cfg -> withGame cfg testBuildOrderCompletesBuildings
    it "matches grid expansion points with SC2 Nexus placement queries" $ do
      env <- integrationEnv
      case env of
        Nothing -> pendingWith "Set SC2_INTEGRATION=1 and SC2_TEST_MAP_PATH to run integration tests"
        Just cfg -> withGame cfg testNexusPlacementMatchesExpands
    it "queues several build commands in the builder's observed orders" $ do
      env <- integrationEnv
      case env of
        Nothing -> pendingWith "Set SC2_INTEGRATION=1 and SC2_TEST_MAP_PATH to run integration tests"
        Just cfg -> withGame cfg testQueueSimple
    it "completes queued pylon-assimilator-assimilator-pylon builds with one builder" $ do
      env <- integrationEnv
      case env of
        Nothing -> pendingWith "Set SC2_INTEGRATION=1 and SC2_TEST_MAP_PATH to run integration tests"
        Just cfg -> withGame cfg testQueueAssimilators

data IntegrationEnv = IntegrationEnv
  { ieMapPath :: FilePath
  , ieHost :: String
  , iePort :: Int
  , ieDockerImage :: String
  , ieContainerName :: String
  }

integrationEnv :: IO (Maybe IntegrationEnv)
integrationEnv = do
  enabled <- lookupEnv "SC2_INTEGRATION"
  case enabled of
    Just "1" -> do
      maybeMapPath <- lookupEnv "SC2_TEST_MAP_PATH"
      case maybeMapPath of
        Nothing -> pure Nothing
        Just mapPath -> do
          mapExists <- doesFileExist mapPath
          if not mapExists
            then pure Nothing
            else do
              host <- lookupEnvDefault "SC2_HOST" "127.0.0.1"
              port <- lookupEnvDefaultRead "SC2_PORT" 5555
              dockerImage <- lookupEnvDefault "SC2_DOCKER_IMAGE" "ghcr.io/kubivan/aiurgaze-sc2:latest"
              containerName <- lookupEnvDefault "SC2_CONTAINER_NAME" "sc2-int-test"
              pure $
                Just
                  IntegrationEnv
                    { ieMapPath = mapPath
                    , ieHost = host
                    , iePort = port
                    , ieDockerImage = dockerImage
                    , ieContainerName = containerName
                    }
    _ -> pure Nothing

lookupEnvDefault :: String -> String -> IO String
lookupEnvDefault key fallback = maybe fallback id <$> lookupEnv key

lookupEnvDefaultRead :: (Read a) => String -> a -> IO a
lookupEnvDefaultRead key fallback = do
  value <- lookupEnv key
  pure $ maybe fallback read value

withGame :: IntegrationEnv -> (WS.Connection -> IO ()) -> IO ()
withGame cfg testAction =
  bracket
    (startContainer cfg)
    ( \startMode -> case startMode of
        DockerStarted -> stopContainer (ieContainerName cfg)
        DockerReuseExisting -> pure ()
    )
    ( \_ -> do
        waitForSc2 (ieHost cfg) (iePort cfg)
        WS.runClient (ieHost cfg) (iePort cfg) "/sc2api" testAction
    )

data DockerStart
  = DockerStarted
  | DockerReuseExisting

startContainer :: IntegrationEnv -> IO DockerStart
startContainer cfg = do
  let mapDir = takeDirectory (ieMapPath cfg)
  _ <- readProcessWithExitCode "docker" ["rm", "-f", ieContainerName cfg] ""
  runDockerChecked ["pull", ieDockerImage cfg]
  let mapsMount = mapDir <> ":/StarCraftII/maps"
      portMap = show (iePort cfg) <> ":" <> show (iePort cfg)
  (exitCode, _out, err) <-
    readProcessWithExitCode
      "docker"
      [ "run"
      , "-d"
      , "--rm"
      , "--name"
      , ieContainerName cfg
      , "-p"
      , portMap
      , "-v"
      , mapsMount
      , ieDockerImage cfg
      ]
      ""

  case exitCode of
    ExitSuccess -> pure DockerStarted
    ExitFailure _
      | "port is already allocated" `isInfixOf` err -> pure DockerReuseExisting
      | otherwise -> error $ "docker run failed: " <> err

stopContainer :: String -> IO ()
stopContainer containerName = do
  _ <- readProcessWithExitCode "docker" ["rm", "-f", containerName] ""
  pure ()

runDockerChecked :: [String] -> IO ()
runDockerChecked args = do
  (exitCode, out, err) <- readProcessWithExitCode "docker" args ""
  case exitCode of
    ExitSuccess -> pure ()
    ExitFailure code ->
      error $
        "docker "
          <> unwords args
          <> " failed ("
          <> show code
          <> ")\nstdout:\n"
          <> out
          <> "\nstderr:\n"
          <> err

waitForSc2 :: String -> Int -> IO ()
waitForSc2 host port = loop (120 :: Int)
 where
  loop 0 = error "Timed out waiting for SC2 websocket"
  loop attemptsLeft = do
    result <-
      catch
        ( WS.runClient
            host
            port
            "/sc2api"
            (\conn -> Proto.sendRequestSync conn Proto.requestPing >> pure True)
        )
        (\(_ :: SomeException) -> pure False)
    if result
      then pure ()
      else threadDelay 1000000 >> loop (attemptsLeft - 1)

testBuildOrderCompletesBuildings :: WS.Connection -> IO ()
testBuildOrderCompletesBuildings conn = do
  agent0 <- initAgent conn
  responseObs <- Proto.sendRequestSync conn Proto.requestObservation
  let respObs = responseObs ^. #observation
  abilityRaw <- unitAbilitiesRaw conn respObs
  let abilityMap = unitAbilities abilityRaw
      obs = respObs ^. #observation
      fourGateBuild =
        [ ProtossPylon
        , ProtossAssimilator
        , ProtossGateway
        , ProtossCyberneticsCore
        , ProtossAssimilator
        , ProtossGateway
        ]
      expandBuild =
        [ ProtossNexus
        , ProtossRoboticsFacility
        , ProtossGateway
        , ProtossGateway
        , ProtossAssimilator
        , ProtossAssimilator
        ]
      targetBuildOrder = fourGateBuild ++ expandBuild

  injected <- case agent0 of
    EmptyBotAgent -> expectationFailure "agent unexpectedly became EmptyBotAgent" >> pure EmptyBotAgent
    BotAgent _ staticInfo ds env -> do
      let (rootRef, _, ds') =
            runStepM staticInfo abilityMap (ds{dsObs = obs}) $
              boFromUnits targetBuildOrder
      pure $ BotAgent (BuildOrderExecutor rootRef obs abilityMap) staticInfo ds' env

  waitUntilBuildOrderComplete conn 8000 injected

testQueueSimple :: WS.Connection -> IO ()
testQueueSimple conn = do
  let queuedTypes = [ProtossPylon, ProtossAssimilator]
  (agent, expectedAbilities) <- startQueuedBuilds conn queuedTypes False
  waitForObservedBuildOrders conn 8000 agent expectedAbilities

testQueueAssimilators :: WS.Connection -> IO ()
testQueueAssimilators conn = do
  let queuedTypes = [ProtossPylon, ProtossAssimilator, ProtossAssimilator, ProtossPylon]
  (agent, expectedAbilities) <- startQueuedBuilds conn queuedTypes True
  waitForQueuedBuildCompletion conn 8000 agent queuedTypes expectedAbilities

data QueueTestAgent = QueueTestAgent StaticInfo BotDynamicState

instance Agent QueueTestAgent where
  makeAgent _ _ _ _ _ =
    ioError $ userError "QueueTestAgent is initialized from the real-game BotAgent"

  agentRace _ = C.Protoss

  agentStep (QueueTestAgent staticInfo dynamicState) response abilities = do
    let obs = response ^. #observation
        stateForStep =
          dynamicState
            { dsObs = obs
            , dsGrid = gridUpdate obs (dsGrid dynamicState)
            }
        (_, plan, dynamicState') =
          runStepM
            staticInfo
            abilities
            stateForStep
            runPlanGraph
    pure (QueueTestAgent staticInfo dynamicState', plan)

startQueuedBuilds :: WS.Connection -> [UnitTypeId] -> Bool -> IO (QueueTestAgent, [Int])
startQueuedBuilds conn queuedTypes sequenceAfterSpawn = do
  botAgent <- initAgent conn
  response <- Proto.sendRequestSync conn Proto.requestObservation
  abilityRaw <- unitAbilitiesRaw conn (response ^. #observation)
  let abilityMap = unitAbilities abilityRaw
      obs = response ^. #observation . #observation
  case botAgent of
    EmptyBotAgent -> expectationFailure "agent unexpectedly became EmptyBotAgent" >> error "unreachable"
    BotAgent _ staticInfo dynamicState _ -> do
      let (_, _, dynamicState') =
            runStepM
              staticInfo
              abilityMap
              (dynamicState{dsObs = obs})
              (composeBuildOrder buildProgram)
          expectedAbilities = fromEnum . unitToAbility (unitTraits staticInfo) <$> queuedTypes
      pure (QueueTestAgent staticInfo dynamicState', expectedAbilities)
 where
  buildProgram
    | sequenceAfterSpawn
    , firstType : rest <- queuedTypes = do
        firstRef <- build firstType
        void $
          foldM
            (\parent uid -> afterSpawn parent (build uid))
            firstRef
            rest
    | otherwise = mapM_ (void . build) queuedTypes

waitForObservedBuildOrders :: WS.Connection -> Int -> QueueTestAgent -> [Int] -> IO ()
waitForObservedBuildOrders conn maxTicks startAgent expectedAbilities = go 0 startAgent
 where
  go n agent
    | n >= maxTicks =
        expectationFailure $
          "Timed out waiting for queued build orders " <> show expectedAbilities
    | otherwise = do
        (agent', _) <- runSingleTickChecked conn agent
        response <- Proto.sendRequestSync conn Proto.requestObservation
        let actionErrors = response ^. #observation . #actionErrors
        unless (null actionErrors) $
          expectationFailure $ "SC2 reported queued-build action errors: " <> show actionErrors
        let obs = response ^. #observation . #observation
            builderOrders =
              [ buildOrderAbilities unit
              | unit <- obs ^. #rawData . #units
              , unit ^. #alliance == Self
              , toEnum' (unit ^. #unitType) == ProtossProbe
              ]
        if any (expectedAbilities `isInfixOf`) builderOrders
          then pure ()
          else go (n + 1) agent'

  buildOrderAbilities :: Unit -> [Int]
  buildOrderAbilities unit =
    [ fromIntegral (order ^. #abilityId)
    | order <- unit ^. #orders
    , isBuildAbility (toEnum' (fromIntegral (order ^. #abilityId)))
    ]

waitForQueuedBuildCompletion ::
  WS.Connection ->
  Int ->
  QueueTestAgent ->
  [UnitTypeId] ->
  [Int] ->
  IO ()
waitForQueuedBuildCompletion conn maxTicks startAgent queuedTypes expectedAbilities = go 0 startAgent []
 where
  go n agent issuedCommands
    | n >= maxTicks =
        expectationFailure $
          "Timed out waiting for queued buildings; issued="
            <> show (map snd issuedCommands)
    | otherwise = do
        (agent', plan) <- runSingleTickChecked conn agent
        let buildCommands =
              [ (show action, (unit ^. #tag, fromEnum (getCmd action)))
              | action <- botCommands plan
              , isBuildAbility (getCmd action)
              , unit <- getExecutors action
              ]
            issuedCommands' = appendUniqueCommands issuedCommands buildCommands
        response <- Proto.sendRequestSync conn Proto.requestObservation
        let actionErrors = response ^. #observation . #actionErrors
        unless (null actionErrors) $
          expectationFailure $ "SC2 reported queued-build action errors: " <> show actionErrors
        let obs = response ^. #observation . #observation
            completed = countCompletedSelfBuildings obs
            allCompleted = allRequiredPresent (requiredTypeCounts queuedTypes) completed
            issuedAbilities = map (snd . snd) issuedCommands'
            issuedBuilderTags = Set.fromList (map (fst . snd) issuedCommands')
        if allCompleted
          then do
            issuedAbilities `shouldBe` expectedAbilities
            Set.size issuedBuilderTags `shouldBe` 1
          else go (n + 1) agent' issuedCommands'

  appendUniqueCommands previous next =
    foldl
      (\commands command@(key, _) ->
         if any ((== key) . fst) commands
           then commands
           else commands ++ [command]
      )
      previous
      next

requiredTypeCounts :: [UnitTypeId] -> HashMap.HashMap UnitTypeId Int
requiredTypeCounts = foldl (\counts unitType -> HashMap.insertWith (+) unitType 1 counts) HashMap.empty

testNexusPlacementMatchesExpands :: WS.Connection -> IO ()
testNexusPlacementMatchesExpands conn = do
  mapPath <- requiredEnv "SC2_TEST_MAP_PATH"
  let mapFileName = takeFileName mapPath
      containerMapPath = "/StarCraftII/maps/" <> mapFileName
      participants = [Player DummyBot, Computer C.Random A.VeryEasy Nothing]
  _ <-
    Proto.sendRequestSync conn $
      Proto.requestCreateGame (LocalMap (Text.pack containerMapPath) Nothing) participants
  _ <- Proto.sendRequestSync conn $ Proto.requestJoinGameVsAi C.Protoss
  responseGameInfo <- Proto.sendRequestSync conn Proto.requestGameInfo
  responseObservation <- Proto.sendRequestSync conn Proto.requestObservation
  let gameInfo = responseGameInfo ^. #gameInfo
      obs = responseObservation ^. #observation . #observation
      placementGrid = gridFromImage (gameInfo ^. #startRaw . #placementGrid)
      pathingGrid = gridFromImage (gameInfo ^. #startRaw . #pathingGrid)
      grid = gridUpdate obs (gridMerge pixelIsRamp placementGrid pathingGrid)
      heights = gridFromImage (gameInfo ^. #startRaw . #terrainHeight)
      expected = findExpands obs grid heights
      resourceFields = runC $ obsUnitsC obs .| filterC (\unit -> isMineral unit || isGeyser unit)
      marked = dbscan 10 2 resourceFields
      clusters = clusterUnitsFrom marked
  querySelected <- mapM (findApiExpansion conn grid) clusters
  let actual = catMaybes querySelected
  actual `shouldBe` expected

clusterUnitsFrom :: MapClusters -> [[Unit]]
clusterUnitsFrom marked =
  map (map fst) . groupBy ((==) `on` snd) . sortOn snd $ Map.toList marked

findApiExpansion :: WS.Connection -> Grid -> [Unit] -> IO (Maybe TilePos)
findApiExpansion _ _ [] = pure Nothing
findApiExpansion conn grid cluster@(firstUnit : _) = do
  let start = tilePos firstUnit
      candidates =
        filter (withinMineralRing cluster) $
          breadthFirstTiles grid start
  queryPlacementCandidates conn candidates
 where
  withinMineralRing units pos =
    all (\unit -> let distance = distSquaredI pos unit in distance >= 36 && distance < 81) units

breadthFirstTiles :: Grid -> TilePos -> [TilePos]
breadthFirstTiles grid start = go (Seq.singleton start) (Set.singleton start)
 where
  go Seq.Empty _ = []
  go (pos Seq.:<| queue) visited =
    pos : go queue' visited'
   where
    neighbors = filter (`Set.notMember` visited) (getAllNeighbors grid pos)
    visited' = foldr Set.insert visited neighbors
    queue' = queue Seq.>< Seq.fromList neighbors

queryPlacementCandidates :: WS.Connection -> [TilePos] -> IO (Maybe TilePos)
queryPlacementCandidates _ [] = pure Nothing
queryPlacementCandidates conn candidates = search candidates
 where
  search [] = pure Nothing
  search remaining = do
    let (batch, rest) = splitAt 128 remaining
        request =
          defMessage
            & #query
              .~ ( defMessage
                     & #placements
                       .~ [ defMessage
                              & #abilityId
                                .~ fromIntegral (fromEnum PROTOSSBUILDNEXUS)
                              & #targetPos
                                .~ toPoint2D pos
                          | pos <- batch
                          ]
                 )
    response <- Proto.sendRequestSync conn request
    let results = response ^. #query . #placements
    length results `shouldBe` length batch
    case find (\(_, placement) -> placement ^. #result == Error.Success) (zip batch results) of
      Just (pos, _) -> pure (Just pos)
      Nothing -> search rest

waitUntilBuildOrderComplete :: WS.Connection -> Int -> BotAgent -> IO ()
waitUntilBuildOrderComplete conn maxTicks startAgent = go 0 startAgent Nothing
 where
  requiredCounts =
    HashMap.fromList
      [ (ProtossPylon, 1)
      , (ProtossAssimilator, 4)
      , (ProtossGateway, 4)
      , (ProtossCyberneticsCore, 1)
      , (ProtossRoboticsFacility, 1)
      , (ProtossNexus, 2)
      ]

  interestingTypes =
    [ ProtossPylon
    , ProtossAssimilator
    , ProtossGateway
    , ProtossCyberneticsCore
    , ProtossRoboticsFacility
    , ProtossNexus
    ]

  phaseName :: BotPhase -> String
  phaseName Opening = "Opening"
  phaseName BuildOrderExecutor{} = "BuildOrderExecutor"
  phaseName BuildArmyAndWin{} = "BuildArmyAndWin"

  formatCounts :: HashMap.HashMap UnitTypeId Int -> String
  formatCounts counts =
    show
      [ (u, HashMap.lookupDefault 0 u counts)
      | u <- interestingTypes
      ]

  go n agent prevStatus
    | n >= maxTicks =
        expectationFailure $
          "Timed out waiting for build-order completion after " <> show maxTicks <> " ticks"
    | otherwise = do
        (agent', _) <- runSingleTick conn agent
        case agent' of
          EmptyBotAgent -> expectationFailure "agent unexpectedly became EmptyBotAgent"
          BotAgent phase _ ds _ -> do
            let obs = dsObs ds
                counts = countCompletedSelfBuildings obs
                allBuildingsPresent = allRequiredPresent requiredCounts counts
                activePlanCount =
                  length
                    [ ()
                    | node <- Map.elems (pgNodes (dsPlanGraph ds))
                    , pnStatus node `elem` [NodePending, NodeActive]
                    ]
                intentsCompleted = activePlanCount == 0
                queueCompleted =
                  case phase of
                    BuildArmyAndWin{} -> True
                    BuildOrderExecutor{} -> False
                    Opening -> False
                queueLens =
                  case phase of
                    BuildOrderExecutor{} -> (1, activePlanCount)
                    _ -> (0, activePlanCount)
                status =
                  ( phaseName phase
                  , fst queueLens
                  , snd queueLens
                  , allBuildingsPresent
                  )

            if n `mod` 100 == 0 || Just status /= prevStatus
              then
                putStrLn $
                  "[build-order-progress] tick="
                    <> show n
                    <> " phase="
                    <> phaseName phase
                    <> " boLeft="
                    <> show (fst queueLens)
                    <> " activeIntents="
                    <> show (snd queueLens)
                    <> " allBuildingsPresent="
                    <> show allBuildingsPresent
                    <> " counts="
                    <> formatCounts counts
              else pure ()

            if queueCompleted && intentsCompleted && allBuildingsPresent
              then pure ()
              else go (n + 1) agent' (Just status)

countCompletedSelfBuildings :: Observation -> HashMap.HashMap UnitTypeId Int
countCompletedSelfBuildings obs =
  foldl'
    ( \acc u ->
        let unitType = toEnum' (u ^. #unitType) :: UnitTypeId
         in HashMap.insertWith (+) unitType 1 acc
    )
    HashMap.empty
    [ u
    | u <- obs ^. #rawData . #units
    , u ^. #alliance == Self
    , u ^. #buildProgress >= 1
    ]

allRequiredPresent :: HashMap.HashMap UnitTypeId Int -> HashMap.HashMap UnitTypeId Int -> Bool
allRequiredPresent required actual =
  all
    (\(unitType, needed) -> HashMap.lookupDefault 0 unitType actual >= needed)
    (HashMap.toList required)

initAgent :: WS.Connection -> IO BotAgent
initAgent conn = do
  mapPath <- requiredEnv "SC2_TEST_MAP_PATH"
  let mapFileName = takeFileName mapPath
      containerMapPath = "/StarCraftII/maps/" <> mapFileName
      hostPlayer = Player EmptyBotAgent
      aiPlayer = Computer C.Random A.VeryEasy Nothing
      createReq = Proto.requestCreateGame (LocalMap (Text.pack containerMapPath) Nothing) [hostPlayer, aiPlayer]
      joinReq = Proto.requestJoinGameVsAi C.Protoss

  _ <- Proto.sendRequestSync conn createReq
  responseJoin <- Proto.sendRequestSync conn joinReq
  responseGameInfo <- Proto.sendRequestSync conn Proto.requestGameInfo
  responseData <- Proto.sendRequestSync conn Proto.requestData
  responseObs0 <- Proto.sendRequestSync conn Proto.requestObservation

  let playerId = responseJoin ^. #joinGame . #playerId
      gi = responseGameInfo ^. #gameInfo
      gd = responseData ^. #data'
      obs0 = responseObs0 ^. #observation

  makeAgent EmptyBotAgent playerId gi gd obs0

runSingleTick :: (Agent agent) => WS.Connection -> agent -> IO (agent, StepPlan)
runSingleTick = runSingleTickWithActionCheck False

runSingleTickChecked :: (Agent agent) => WS.Connection -> agent -> IO (agent, StepPlan)
runSingleTickChecked = runSingleTickWithActionCheck True

runSingleTickWithActionCheck ::
  (Agent agent) =>
  Bool ->
  WS.Connection ->
  agent ->
  IO (agent, StepPlan)
runSingleTickWithActionCheck checkActionResults conn agent = do
  responseObs <- Proto.sendRequestSync conn Proto.requestObservation
  abilityRaw <- unitAbilitiesRaw conn (responseObs ^. #observation)
  let abilityMap = unitAbilities abilityRaw

  (agent', plan@(StepPlan cmds chats dbgs)) <-
    agentStep agent (responseObs ^. #observation) abilityMap
  responseAction <- Proto.sendRequestSync conn (Proto.requestAction cmds chats)
  let actionResults = responseAction ^. #action . #result
      failedResults =
        [ (index, result, command)
        | (index, (result, command)) <- zip [0 :: Int ..] (zip actionResults cmds)
        , result /= Error.Success
        ]
  when (checkActionResults && not (null failedResults)) $
    expectationFailure $
      "SC2 rejected queued-test actions: "
        <> show failedResults
        <> "; commands="
        <> show cmds
  _ <- Proto.sendRequestSync conn (Proto.requestDebug dbgs)
  _ <- Proto.sendRequestSync conn Proto.requestStep
  pure (agent', plan)

requiredEnv :: String -> IO String
requiredEnv key = do
  maybeValue <- lookupEnv key
  case maybeValue of
    Just value -> pure value
    Nothing -> error $ "Missing required env var: " <> key
