{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

module Actions
  ( Action (..)
  , toAction
  , toChatAction
  , UnitTag
  , ChatMsg
  , toDebug
  , DebugCommand (..)
  , getCmd
  , getTarget
  , getExecutors
  , D.Color
  , D.Line
  ) where

import SC2.Geometry
import SC2.Ids.AbilityId
import SC2.Proto.Data (Point, Point2D, Unit)
import SC2.Proto.Data qualified as Proto
import SC2.Spatial

import Data.ProtoLens (defMessage)
import Data.ProtoLens.Labels ()
import Data.Text
import GHC.Word (Word64)
import Lens.Micro ((&), (.~), (^.))

import Proto.S2clientprotocol.Debug qualified as D
import Proto.S2clientprotocol.Debug_Fields

type UnitTag = Word64
type ChatMsg = Text

data Action
  = -- | forall a. Pointable a => PointCommand AbilityId UnitTag a
    PointCommand AbilityId [Unit] Point2D
  | UnitCommand AbilityId [Unit] Unit
  | SelfCommand AbilityId [Unit]
  | -- | Regular action `aborts` orders, queued - appeds to to the tail 
    Queued Action
  deriving (Show)

getExecutors :: Action -> [Unit]
getExecutors (UnitCommand _ us _) = us
getExecutors (SelfCommand _ us) = us
getExecutors (PointCommand _ us _) = us
getExecutors (Queued action) = getExecutors action

getCmd :: Action -> AbilityId
getCmd (UnitCommand a _ _) = a
getCmd (SelfCommand a _) = a
getCmd (PointCommand a _ _) = a
getCmd (Queued action) = getCmd action

getTarget :: Action -> Point2D
getTarget (PointCommand _ _ t) = t
getTarget (UnitCommand _ _ t) = toPoint2D (t ^. #pos)
getTarget (Queued action) = getTarget action

-- // Display debug text on screen.
-- message DebugText {
--   optional Color color = 1;
--   optional string text = 2;         // Text to display.
--   optional Point virtual_pos = 3;   // Virtualized position in 2D (the screen is 0..1, 0..1 for any resolution).
--   optional Point world_pos = 4;     // Position in the world.
--   optional uint32 size = 5;         // Pixel height of the text. Defaults to 8px.
-- }

-- message DebugLine {
--   optional Color color = 1;
--   optional Line line = 2;           // World space line.
-- }

data DebugCommand = DebugText Text Point | DebugLine [(D.Color, D.Line)]

toDebug :: DebugCommand -> D.DebugCommand
toDebug (DebugText t p) = defMessage & #draw .~ drawMsg
 where
  drawMsg :: D.DebugDraw
  drawMsg = defMessage & #text .~ [textMsg]
  textMsg :: D.DebugText
  textMsg = defMessage & #text .~ t & #worldPos .~ p
toDebug (DebugLine cls) = defMessage & #draw .~ drawMsg
 where
  drawMsg :: D.DebugDraw
  drawMsg = defMessage & #lines .~ [lineMsg c l | (c, l) <- cls]
  lineMsg :: D.Color -> D.Line -> D.DebugLine
  lineMsg c l = defMessage & #color .~ c & #line .~ l

toChatAction :: ChatMsg -> Proto.Action
toChatAction msg = defMessage & #actionChat .~ chat
 where
  chat =
    defMessage
      & #message -- cut the message because there is a limit
      .~ Data.Text.take 128 msg -- TODO: investigate exact limit

toAction :: Action -> Proto.Action
toAction = toActionWithQueue False

toActionWithQueue :: Bool -> Action -> Proto.Action
toActionWithQueue _ (Queued action) = toActionWithQueue True action
toActionWithQueue queueCommand (PointCommand ability us target) =
  defMessage
    & #actionRaw
    .~ attackRaw
 where
  attackRaw =
    defMessage
      & #unitCommand
      .~ attactCommand
  attactCommand =
    defMessage
      & #abilityId
      .~ fromIntegral (fromEnum ability)
      & #targetWorldSpacePos
      .~ target
      & #unitTags
      .~ [u ^. #tag | u <- us]
      & #queueCommand
      .~ queueCommand
toActionWithQueue queueCommand (UnitCommand ability us target) =
  defMessage
    & #actionRaw
    .~ attackRaw
 where
  attackRaw =
    defMessage
      & #unitCommand
      .~ attactCommand
  attactCommand =
    defMessage
      & #abilityId
      .~ fromIntegral (fromEnum ability)
      & #targetUnitTag
      .~ (target ^. #tag)
      & #unitTags
      .~ [u ^. #tag | u <- us]
      & #queueCommand
      .~ queueCommand
toActionWithQueue queueCommand (SelfCommand ability us) =
  defMessage
    & #actionRaw
    .~ attackRaw
 where
  attackRaw =
    defMessage
      & #unitCommand
      .~ attactCommand
  attactCommand =
    defMessage
      & #abilityId
      .~ fromIntegral (fromEnum ability)
      & #unitTags
      .~ [u ^. #tag | u <- us]
      & #queueCommand
      .~ queueCommand
