{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TypeOperators #-}

module Logic.Init where

import ECS.World
import Physics.Effect
import Runtime.AppState

import Apecs.Effectful (ECS)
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
    forLoop 0 (< 16) (+ 1) $ \i -> do
        bodyDef <-
            defaultBodyDef
                <&> (#position .~ B2.Pos (160 + i * 60) (120 + i))
                    . (#type .~ B2.DynamicBody)
        body <- gets asWorld >>= (`createBody` bodyDef)
        box <- makeBox 20 20
        shapeDef <-
            defaultShapeDef
                <&> (#material % #friction .~ 0.3)
                    . (#material % #restitution .~ 0.5 + (0.0235 * i))
        void $ createPolygonShape body shapeDef box
    when initial $ do
        groundBodyDef <-
            defaultBodyDef
                <&> (#position .~ B2.Pos 0 750)
                    . (#type .~ B2.StaticBody)
        groundBody <- gets asWorld >>= (`createBody` groundBodyDef)
        groundBox <- makeBox 1200 10
        groundShapeDef <- defaultShapeDef
        void $ createPolygonShape groundBody groundShapeDef groundBox
