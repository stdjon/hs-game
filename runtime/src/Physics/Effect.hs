{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Effect where

import ECS.World
import Physics.Body
import Physics.Joint
import Physics.Shape
import Physics.Types
import Physics.World

import Apecs.Effectful (ECS)
import qualified B2.Collision as B2
import qualified B2.MathTypes as B2
import qualified B2.Types as B2
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.Prim.IORef (Prim)
import Effectful.TH

--

data PhysicsE :: Effect where
    DefaultWorldDef :: PhysicsE m B2.WorldDef
    CreateWorld :: B2.WorldDef -> PhysicsE m World
    DestroyWorld :: World -> PhysicsE m ()
    StepWorld :: World -> Float -> Int -> PhysicsE m ()
    IsValidWorld :: World -> PhysicsE m Bool
    DefaultBodyDef :: PhysicsE m B2.BodyDef
    CreateBody :: World -> B2.BodyDef -> PhysicsE m Body
    DestroyBody :: Body -> PhysicsE m ()
    IsValidBody :: Body -> PhysicsE m Bool
    GetPositionBody :: Body -> PhysicsE m B2.Pos
    GetRotationBody :: Body -> PhysicsE m B2.Rot
    MakeBox :: Float -> Float -> PhysicsE m B2.Polygon
    DefaultShapeDef :: PhysicsE m B2.ShapeDef
    CreateCapsuleShape :: Body -> B2.ShapeDef -> B2.Capsule -> PhysicsE m Shape
    CreateCircleShape :: Body -> B2.ShapeDef -> B2.Circle -> PhysicsE m Shape
    CreatePolygonShape :: Body -> B2.ShapeDef -> B2.Polygon -> PhysicsE m Shape
    DestroyShape :: Shape -> Bool -> PhysicsE m ()
    IsValidShape :: Shape -> PhysicsE m Bool
    GetTypeShape :: Shape -> PhysicsE m B2.ShapeType
    GetPolygonShape :: Shape -> PhysicsE m B2.Polygon
    DefaultDistanceJointDef :: PhysicsE m B2.DistanceJointDef
    CreateDistanceJoint :: World -> B2.DistanceJointDef -> PhysicsE m Joint
    DefaultMoverJointDef :: PhysicsE m B2.MoverJointDef
    CreateMoverJoint :: World -> B2.MoverJointDef -> PhysicsE m Joint
    DefaultPogoJointDef :: PhysicsE m B2.PogoJointDef
    CreatePogoJoint :: World -> B2.PogoJointDef -> PhysicsE m Joint
    DestroyJoint :: Joint -> PhysicsE m ()
    IsValidJoint :: Joint -> PhysicsE m Bool

makeEffect ''PhysicsE

runPhysicsE ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => Eff (PhysicsE : es) a -> Eff es a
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
    GetPositionBody i -> localSeqUnlift env $ const (getPositionBody' i)
    GetRotationBody i -> localSeqUnlift env $ const (getRotationBody' i)
    MakeBox hw hh -> localSeqUnlift env $ const (makeBox' hw hh)
    DefaultShapeDef -> localSeqUnlift env $ const defaultShapeDef'
    CreateCapsuleShape b d c -> localSeqUnlift env $ const (createCapsuleShape' b d c)
    CreateCircleShape b d c -> localSeqUnlift env $ const (createCircleShape' b d c)
    CreatePolygonShape b d p -> localSeqUnlift env $ const (createPolygonShape' b d p)
    DestroyShape i b -> localSeqUnlift env $ const (destroyShape' i b)
    IsValidShape i -> localSeqUnlift env $ const (isValidShape' i)
    GetTypeShape i -> localSeqUnlift env $ const (getTypeShape' i)
    GetPolygonShape i -> localSeqUnlift env $ const (getPolygonShape' i)
    DefaultDistanceJointDef -> localSeqUnlift env $ const defaultDistanceJointDef'
    CreateDistanceJoint w d -> localSeqUnlift env $ const (createDistanceJoint' w d)
    DefaultMoverJointDef -> localSeqUnlift env $ const defaultMoverJointDef'
    CreateMoverJoint w d -> localSeqUnlift env $ const (createMoverJoint' w d)
    DefaultPogoJointDef -> localSeqUnlift env $ const defaultPogoJointDef'
    CreatePogoJoint w d -> localSeqUnlift env $ const (createPogoJoint' w d)
    DestroyJoint i -> localSeqUnlift env $ const (destroyJoint' i)
    IsValidJoint i -> localSeqUnlift env $ const (isValidJoint' i)

--
