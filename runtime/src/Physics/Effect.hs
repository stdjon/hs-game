{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Effect where

import Physics.Body
import Physics.Shape
import Physics.World

import B2.Collision
import B2.Types
import Effectful
import Effectful.Dispatch.Dynamic

--

data PhysicsE :: Effect where
    CreateWorld :: PhysicsE m World
    DestroyWorld :: World -> PhysicsE m ()
    StepWorld :: World -> Float -> Int -> PhysicsE m ()
    CreateBody :: World -> BodyDef -> PhysicsE m Body
    DestroyBody :: Body -> PhysicsE m ()
    CreatePolygonShape :: Body -> ShapeDef -> Polygon -> PhysicsE m Shape
    DestroyShape :: Shape -> Bool -> PhysicsE m ()

type instance DispatchOf PhysicsE = Dynamic

createWorld :: (PhysicsE :> es) => Eff es World
createWorld = send CreateWorld

destroyWorld :: (PhysicsE :> es) => World -> Eff es ()
destroyWorld id' = send $ DestroyWorld id'

stepWorld :: (PhysicsE :> es) => World -> Float -> Int -> Eff es ()
stepWorld id' ts sc = send $ StepWorld id' ts sc

createBody :: (PhysicsE :> es) => World -> BodyDef -> Eff es Body
createBody w d = send $ CreateBody w d

destroyBody :: (PhysicsE :> es) => Body -> Eff es ()
destroyBody id' = send $ DestroyBody id'

createPolygonShape ::
    (PhysicsE :> es) => Body -> ShapeDef -> Polygon -> Eff es Shape
createPolygonShape b d p = send $ CreatePolygonShape b d p

destroyShape :: (PhysicsE :> es) => Shape -> Bool -> Eff es ()
destroyShape id' b = send $ DestroyShape id' b

runPhysicsE :: (IOE :> es) => Eff (PhysicsE : es) a -> Eff es a
runPhysicsE = interpret $ \env -> \case
    CreateWorld -> localSeqUnlift env $ const createWorld'
    DestroyWorld i -> localSeqUnlift env $ const (destroyWorld' i)
    StepWorld i t c -> localSeqUnlift env $ const (stepWorld' i t c)
    CreateBody w d -> localSeqUnlift env $ const (createBody' w d)
    DestroyBody i -> localSeqUnlift env $ const (destroyBody' i)
    CreatePolygonShape b d p -> localSeqUnlift env $ const (createPolygonShape' b d p)
    DestroyShape i b -> localSeqUnlift env $ const (destroyShape' i b)

--
