{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TypeOperators #-}

module Logic.Init where

import ECS.World
import Physics.Effect
import Runtime.AppState

import Apecs.Effectful (ECS)
import qualified B2.Collision as B2
import qualified B2.MathTypes as B2
import qualified B2.Types as B2
import Control.Loop (forLoop)
import Control.Monad (void, when)
import Effectful
import Effectful.State.Static.Shared (State, gets)
import Optics.Core ((%), (.~), (<&>))

createPhysicsScene ::
    (ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) => Bool -> Eff es ()
createPhysicsScene initial = do
    world <- gets asWorld
    when initial $ do
        groundBodyDef <-
            defaultBodyDef
                <&> (#position .~ B2.Pos 0 0)
                    . (#type .~ B2.StaticBody)
        groundBody <- createBody world groundBodyDef
        rot <- makeRot 0
        groundBox <- makeOffsetBox 1200 10 (B2.Vec2 0 750) rot
        groundShapeDef <- defaultShapeDef
        void $ createPolygonShape groundBody groundShapeDef groundBox
        side1Box <- makeOffsetBox 10 750 (B2.Vec2 0 375) rot
        void $ createPolygonShape groundBody groundShapeDef side1Box
        side2Box <- makeOffsetBox 10 750 (B2.Vec2 1200 375) rot
        void $ createPolygonShape groundBody groundShapeDef side2Box
    forLoop 0 (< 16) (+ 1) $ \i -> do
        bodyDef <-
            defaultBodyDef
                <&> (#position .~ B2.Pos (160 + i * 60) (120 + i))
                    . (#type .~ B2.DynamicBody)
        body <- createBody world bodyDef
        box <- makeBox 20 20
        shapeDef <-
            defaultShapeDef
                <&> (#material % #friction .~ 0.3)
                    . (#material % #restitution .~ 0.5 + (0.03 * i))
        void $ createPolygonShape body shapeDef box
    circleBodyDef <-
        defaultBodyDef
            <&> (#position .~ B2.Pos 170 240)
                . (#type .~ B2.DynamicBody)
    circleBody <- createBody world circleBodyDef
    let circle = B2.Circle (B2.Vec2 0 0) 20
    circleShapeDef <-
        defaultShapeDef
            <&> (#density .~ 0.5)
                . (#material % #friction .~ 0.1)
                . (#material % #restitution .~ 0.95)
    void $ createCircleShape circleBody circleShapeDef circle
