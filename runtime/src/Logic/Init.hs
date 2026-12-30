{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeOperators #-}

module Logic.Init where

import ECS.World
import Physics.Effect
import Physics.Types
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

pattern PI :: Float
pattern PI = 3.141592653589793

createGround ::
    (ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) => Eff es ()
createGround = do
    world <- gets asWorld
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

createBoxes ::
    (ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) => Eff es ()
createBoxes = do
    world <- gets asWorld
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

createCircle ::
    (ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) => Eff es ()
createCircle = do
    world <- gets asWorld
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

createCustomShape ::
    (ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) => Eff es ()
createCustomShape = do
    world <- gets asWorld
    ang1 <- makeRot (PI * 2 / 3)
    ang2 <- makeRot (PI * 4 / 3)
    let vec0 = B2.Vec2 0 (-20)
    vec1 <- rotateVector ang1 vec0
    vec2 <- rotateVector ang2 vec0
    bodyDef <-
        defaultBodyDef
            <&> (#position .~ B2.Pos 800 200)
                . (#type .~ B2.DynamicBody)
    body <- createBody world bodyDef
    let circle0 = B2.Circle vec0 10
        circle1 = B2.Circle vec1 10
        circle2 = B2.Circle vec2 10
    shapeDef <-
        defaultShapeDef
            <&> (#material % #friction .~ 0.1)
                . (#material % #restitution .~ 0.85)
    void $ createCircleShape body shapeDef circle0
    void $ createCircleShape body shapeDef circle1
    void $ createCircleShape body shapeDef circle2

createCustomBody ::
    (ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) => Eff es ()
createCustomBody = do
    world <- gets asWorld
    let circle = B2.Circle (B2.Vec2 0 0) 15
    shapeDef <-
        defaultShapeDef
            <&> (#material % #friction .~ 0.1)
                . (#material % #restitution .~ 0.85)
    body1Def <- bodyDef 625 200
    body1 <- createBody world body1Def
    void $ createCircleShape body1 shapeDef circle
    body2Def <- bodyDef 650 210
    body2 <- createBody world body2Def
    void $ createCircleShape body2 shapeDef circle
    body3Def <- bodyDef 675 200
    body3 <- createBody world body3Def
    void $ createCircleShape body3 shapeDef circle
    joint1Def <- distanceJointDef body1 body2
    void $ createDistanceJoint world joint1Def
    joint2Def <- distanceJointDef body2 body3
    void $ createDistanceJoint world joint2Def
    joint3Def <- distanceJointDef body3 body1
    void $ createDistanceJoint world joint3Def
  where
    bodyDef x y =
        defaultBodyDef
            <&> (#position .~ B2.Pos x y)
                . (#type .~ B2.DynamicBody)
    distanceJointDef bodyA bodyB =
        defaultDistanceJointDef
            <&> (#base % #bodyIdA .~ bBodyId bodyA)
                . (#base % #bodyIdB .~ bBodyId bodyB)
                . (#length .~ 40)
                . (#enableSpring .~ True)
                . (#hertz .~ 2)
                . (#dampingRatio .~ 0.0125)

createPhysicsScene ::
    (ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) => Bool -> Eff es ()
createPhysicsScene initial = do
    when initial createGround
    createBoxes
    createCircle
    createCustomShape
    createCustomBody
