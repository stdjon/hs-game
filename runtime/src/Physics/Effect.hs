{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Effect where

import Physics.Body
import Physics.Joint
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
    IsValidWorld :: World -> PhysicsE m Bool
    DefaultBodyDef :: PhysicsE m BodyDef
    CreateBody :: World -> BodyDef -> PhysicsE m Body
    DestroyBody :: Body -> PhysicsE m ()
    IsValidBody :: Body -> PhysicsE m Bool
    MakeBox :: Float -> Float -> PhysicsE m Polygon
    DefaultShapeDef :: PhysicsE m ShapeDef
    CreateCircleShape :: Body -> ShapeDef -> Circle -> PhysicsE m Shape
    CreatePolygonShape :: Body -> ShapeDef -> Polygon -> PhysicsE m Shape
    DestroyShape :: Shape -> Bool -> PhysicsE m ()
    IsValidShape :: Shape -> PhysicsE m Bool
    DefaultDistanceJointDef :: PhysicsE m DistanceJointDef
    CreateDistanceJoint :: World -> DistanceJointDef -> PhysicsE m Joint
    DestroyJoint :: Joint -> PhysicsE m ()
    IsValidJoint :: Joint -> PhysicsE m Bool

type instance DispatchOf PhysicsE = Dynamic

defaultWorldDef :: (PhysicsE :> es) => Eff es WorldDef
defaultWorldDef = send DefaultWorldDef

createWorld :: (PhysicsE :> es) => WorldDef -> Eff es World
createWorld d = send $ CreateWorld d

destroyWorld :: (PhysicsE :> es) => World -> Eff es ()
destroyWorld id' = send $ DestroyWorld id'

stepWorld :: (PhysicsE :> es) => World -> Float -> Int -> Eff es ()
stepWorld id' ts sc = send $ StepWorld id' ts sc

isValidWorld :: (PhysicsE :> es) => World -> Eff es Bool
isValidWorld id' = send $ IsValidWorld id'

defaultBodyDef :: (PhysicsE :> es) => Eff es BodyDef
defaultBodyDef = send DefaultBodyDef

createBody :: (PhysicsE :> es) => World -> BodyDef -> Eff es Body
createBody w d = send $ CreateBody w d

destroyBody :: (PhysicsE :> es) => Body -> Eff es ()
destroyBody id' = send $ DestroyBody id'

isValidBody :: (PhysicsE :> es) => Body -> Eff es Bool
isValidBody id' = send $ IsValidBody id'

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

isValidShape :: (PhysicsE :> es) => Shape -> Eff es Bool
isValidShape id' = send $ IsValidShape id'

defaultDistanceJointDef :: (PhysicsE :> es) => Eff es DistanceJointDef
defaultDistanceJointDef = send DefaultDistanceJointDef

createDistanceJoint ::
    (PhysicsE :> es) => World -> DistanceJointDef -> Eff es Joint
createDistanceJoint w d = send $ CreateDistanceJoint w d

destroyJoint :: (PhysicsE :> es) => Joint -> Eff es ()
destroyJoint id' = send $ DestroyJoint id'

isValidJoint :: (PhysicsE :> es) => Joint -> Eff es Bool
isValidJoint id' = send $ IsValidJoint id'

runPhysicsE :: (IOE :> es, Prim :> es) => Eff (PhysicsE : es) a -> Eff es a
runPhysicsE = interpret $ \env -> \case
    DefaultWorldDef -> localSeqUnlift env $ const defaultWorldDef'
    CreateWorld d -> localSeqUnlift env $ const (createWorld' d)
    DestroyWorld i -> localSeqUnlift env $ const (destroyWorld' i)
    StepWorld i t c -> localSeqUnlift env $ const (stepWorld' i t c)
    IsValidWorld i -> localSeqUnlift env $ const (isValidWorld' i)
    DefaultBodyDef -> localSeqUnlift env $ const defaultBodyDef'
    CreateBody w d -> localSeqUnlift env $ const (createBody' w d)
    DestroyBody i -> localSeqUnlift env $ const (destroyBody' i)
    IsValidBody i -> localSeqUnlift env $ const (isValidBody' i)
    MakeBox hw hh -> localSeqUnlift env $ const (makeBox' hw hh)
    DefaultShapeDef -> localSeqUnlift env $ const defaultShapeDef'
    CreateCircleShape b d c -> localSeqUnlift env $ const (createCircleShape' b d c)
    CreatePolygonShape b d p -> localSeqUnlift env $ const (createPolygonShape' b d p)
    DestroyShape i b -> localSeqUnlift env $ const (destroyShape' i b)
    IsValidShape i -> localSeqUnlift env $ const (isValidShape' i)
    DefaultDistanceJointDef -> localSeqUnlift env $ const defaultDistanceJointDef'
    CreateDistanceJoint w d -> localSeqUnlift env $ const (createDistanceJoint' w d)
    DestroyJoint i -> localSeqUnlift env $ const (destroyJoint' i)
    IsValidJoint i -> localSeqUnlift env $ const (isValidJoint' i)

--
