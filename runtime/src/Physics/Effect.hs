{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Effect where

import Physics.Body
import Physics.Shape
import Physics.Types
import Physics.World

import B2.Collision
import B2.Types
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.Prim.IORef (Prim)

--

data PhysicsE :: Effect where
    DefaultWorldDef :: PhysicsE m WorldDef
    CreateWorld :: WorldDef -> PhysicsE m World
    DestroyWorld :: World -> PhysicsE m ()
    StepWorld :: World -> Float -> Int -> PhysicsE m ()
    DefaultBodyDef :: PhysicsE m BodyDef
    CreateBody :: World -> BodyDef -> PhysicsE m Body
    DestroyBody :: Body -> PhysicsE m ()
    MakeBox :: Float -> Float -> PhysicsE m Polygon
    DefaultShapeDef :: PhysicsE m ShapeDef
    CreateCircleShape :: Body -> ShapeDef -> Circle -> PhysicsE m Shape
    CreatePolygonShape :: Body -> ShapeDef -> Polygon -> PhysicsE m Shape
    DestroyShape :: Shape -> Bool -> PhysicsE m ()

type instance DispatchOf PhysicsE = Dynamic

defaultWorldDef :: (PhysicsE :> es) => Eff es WorldDef
defaultWorldDef = send DefaultWorldDef

createWorld :: (PhysicsE :> es) => WorldDef -> Eff es World
createWorld d = send $ CreateWorld d

destroyWorld :: (PhysicsE :> es) => World -> Eff es ()
destroyWorld id' = send $ DestroyWorld id'

stepWorld :: (PhysicsE :> es) => World -> Float -> Int -> Eff es ()
stepWorld id' ts sc = send $ StepWorld id' ts sc

defaultBodyDef :: (PhysicsE :> es) => Eff es BodyDef
defaultBodyDef = send DefaultBodyDef

createBody :: (PhysicsE :> es) => World -> BodyDef -> Eff es Body
createBody w d = send $ CreateBody w d

destroyBody :: (PhysicsE :> es) => Body -> Eff es ()
destroyBody id' = send $ DestroyBody id'

makeBox :: (PhysicsE :> es) => Float -> Float -> Eff es Polygon
makeBox hw hh = send $ MakeBox hw hh

defaultShapeDef :: (PhysicsE :> es) => Eff es ShapeDef
defaultShapeDef = send DefaultShapeDef

createCircleShape ::
    (PhysicsE :> es) => Body -> ShapeDef -> Circle -> Eff es Shape
createCircleShape b d c = send $ CreateCircleShape b d c

createPolygonShape ::
    (PhysicsE :> es) => Body -> ShapeDef -> Polygon -> Eff es Shape
createPolygonShape b d p = send $ CreatePolygonShape b d p

destroyShape :: (PhysicsE :> es) => Shape -> Bool -> Eff es ()
destroyShape id' b = send $ DestroyShape id' b

runPhysicsE :: (IOE :> es, Prim :> es) => Eff (PhysicsE : es) a -> Eff es a
runPhysicsE = interpret $ \env -> \case
    DefaultWorldDef -> localSeqUnlift env $ const defaultWorldDef'
    CreateWorld d -> localSeqUnlift env $ const (createWorld' d)
    DestroyWorld i -> localSeqUnlift env $ const (destroyWorld' i)
    StepWorld i t c -> localSeqUnlift env $ const (stepWorld' i t c)
    DefaultBodyDef -> localSeqUnlift env $ const defaultBodyDef'
    CreateBody w d -> localSeqUnlift env $ const (createBody' w d)
    DestroyBody i -> localSeqUnlift env $ const (destroyBody' i)
    MakeBox hw hh -> localSeqUnlift env $ const (makeBox' hw hh)
    DefaultShapeDef -> localSeqUnlift env $ const defaultShapeDef'
    CreateCircleShape b d c -> localSeqUnlift env $ const (createCircleShape' b d c)
    CreatePolygonShape b d p -> localSeqUnlift env $ const (createPolygonShape' b d p)
    DestroyShape i b -> localSeqUnlift env $ const (destroyShape' i b)

--
