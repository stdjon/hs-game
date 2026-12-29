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
import qualified B2.MathFunctions as B2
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
    WorldStep :: World -> Float -> Int -> PhysicsE m ()
    WorldIsValid :: World -> PhysicsE m Bool
    DefaultBodyDef :: PhysicsE m B2.BodyDef
    CreateBody :: World -> B2.BodyDef -> PhysicsE m Body
    DestroyBody :: Body -> PhysicsE m ()
    BodyIsValid :: Body -> PhysicsE m Bool
    BodyGetType :: Body -> PhysicsE m B2.BodyType
    BodyGetPosition :: Body -> PhysicsE m B2.Pos
    BodyGetRotation :: Body -> PhysicsE m B2.Rot
    MakeBox :: Float -> Float -> PhysicsE m B2.Polygon
    MakeOffsetBox :: Float -> Float -> B2.Vec2 -> B2.Rot -> PhysicsE m B2.Polygon
    DefaultShapeDef :: PhysicsE m B2.ShapeDef
    CreateCapsuleShape :: Body -> B2.ShapeDef -> B2.Capsule -> PhysicsE m Shape
    CreateCircleShape :: Body -> B2.ShapeDef -> B2.Circle -> PhysicsE m Shape
    CreatePolygonShape :: Body -> B2.ShapeDef -> B2.Polygon -> PhysicsE m Shape
    DestroyShape :: Shape -> Bool -> PhysicsE m ()
    ShapeIsValid :: Shape -> PhysicsE m Bool
    ShapeGetType :: Shape -> PhysicsE m B2.ShapeType
    ShapeGetCircle :: Shape -> PhysicsE m B2.Circle
    ShapeGetPolygon :: Shape -> PhysicsE m B2.Polygon
    DefaultDistanceJointDef :: PhysicsE m B2.DistanceJointDef
    CreateDistanceJoint :: World -> B2.DistanceJointDef -> PhysicsE m Joint
    DefaultFilterJointDef :: PhysicsE m B2.FilterJointDef
    CreateFilterJoint :: World -> B2.FilterJointDef -> PhysicsE m Joint
    DefaultMotorJointDef :: PhysicsE m B2.MotorJointDef
    CreateMotorJoint :: World -> B2.MotorJointDef -> PhysicsE m Joint
    DefaultMoverJointDef :: PhysicsE m B2.MoverJointDef
    CreateMoverJoint :: World -> B2.MoverJointDef -> PhysicsE m Joint
    DefaultPogoJointDef :: PhysicsE m B2.PogoJointDef
    CreatePogoJoint :: World -> B2.PogoJointDef -> PhysicsE m Joint
    DefaultPrismaticJointDef :: PhysicsE m B2.PrismaticJointDef
    CreatePrismaticJoint :: World -> B2.PrismaticJointDef -> PhysicsE m Joint
    DefaultRevoluteJointDef :: PhysicsE m B2.RevoluteJointDef
    CreateRevoluteJoint :: World -> B2.RevoluteJointDef -> PhysicsE m Joint
    DefaultWeldJointDef :: PhysicsE m B2.WeldJointDef
    CreateWeldJoint :: World -> B2.WeldJointDef -> PhysicsE m Joint
    DefaultWheelJointDef :: PhysicsE m B2.WheelJointDef
    CreateWheelJoint :: World -> B2.WheelJointDef -> PhysicsE m Joint
    DestroyJoint :: Joint -> PhysicsE m ()
    JointIsValid :: Joint -> PhysicsE m Bool
    MakeRot :: Float -> PhysicsE m B2.Rot
    RotateVector :: B2.Rot -> B2.Vec2 -> PhysicsE m B2.Vec2

makeEffect ''PhysicsE

runPhysicsE ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => Eff (PhysicsE : es) a -> Eff es a
runPhysicsE = interpret $ \env -> \case
    DefaultWorldDef -> localSeqUnlift env $ const defaultWorldDef'
    CreateWorld d -> localSeqUnlift env $ const (createWorld' d)
    DestroyWorld i -> localSeqUnlift env $ const (destroyWorld' i)
    WorldStep i t c -> localSeqUnlift env $ const (worldStep' i t c)
    WorldIsValid i -> localSeqUnlift env $ const (worldIsValid' i)
    DefaultBodyDef -> localSeqUnlift env $ const defaultBodyDef'
    CreateBody w d -> localSeqUnlift env $ const (createBody' w d)
    DestroyBody i -> localSeqUnlift env $ const (destroyBody' i)
    BodyIsValid i -> localSeqUnlift env $ const (bodyIsValid' i)
    BodyGetType i -> localSeqUnlift env $ const (bodyGetType' i)
    BodyGetPosition i -> localSeqUnlift env $ const (bodyGetPosition' i)
    BodyGetRotation i -> localSeqUnlift env $ const (bodyGetRotation' i)
    MakeBox hw hh -> localSeqUnlift env $ const (makeBox' hw hh)
    MakeOffsetBox hw hh p r -> localSeqUnlift env $ const (makeOffsetBox' hw hh p r)
    DefaultShapeDef -> localSeqUnlift env $ const defaultShapeDef'
    CreateCapsuleShape b d c -> localSeqUnlift env $ const (createCapsuleShape' b d c)
    CreateCircleShape b d c -> localSeqUnlift env $ const (createCircleShape' b d c)
    CreatePolygonShape b d p -> localSeqUnlift env $ const (createPolygonShape' b d p)
    DestroyShape i b -> localSeqUnlift env $ const (destroyShape' i b)
    ShapeIsValid i -> localSeqUnlift env $ const (shapeIsValid' i)
    ShapeGetType i -> localSeqUnlift env $ const (shapeGetType' i)
    ShapeGetCircle i -> localSeqUnlift env $ const (shapeGetCircle' i)
    ShapeGetPolygon i -> localSeqUnlift env $ const (shapeGetPolygon' i)
    DefaultDistanceJointDef -> localSeqUnlift env $ const defaultDistanceJointDef'
    CreateDistanceJoint w d -> localSeqUnlift env $ const (createDistanceJoint' w d)
    DefaultFilterJointDef -> localSeqUnlift env $ const defaultFilterJointDef'
    CreateFilterJoint w d -> localSeqUnlift env $ const (createFilterJoint' w d)
    DefaultMotorJointDef -> localSeqUnlift env $ const defaultMotorJointDef'
    CreateMotorJoint w d -> localSeqUnlift env $ const (createMotorJoint' w d)
    DefaultMoverJointDef -> localSeqUnlift env $ const defaultMoverJointDef'
    CreateMoverJoint w d -> localSeqUnlift env $ const (createMoverJoint' w d)
    DefaultPogoJointDef -> localSeqUnlift env $ const defaultPogoJointDef'
    CreatePogoJoint w d -> localSeqUnlift env $ const (createPogoJoint' w d)
    DefaultPrismaticJointDef -> localSeqUnlift env $ const defaultPrismaticJointDef'
    CreatePrismaticJoint w d -> localSeqUnlift env $ const (createPrismaticJoint' w d)
    DefaultRevoluteJointDef -> localSeqUnlift env $ const defaultRevoluteJointDef'
    CreateRevoluteJoint w d -> localSeqUnlift env $ const (createRevoluteJoint' w d)
    DefaultWeldJointDef -> localSeqUnlift env $ const defaultWeldJointDef'
    CreateWeldJoint w d -> localSeqUnlift env $ const (createWeldJoint' w d)
    DefaultWheelJointDef -> localSeqUnlift env $ const defaultWheelJointDef'
    CreateWheelJoint w d -> localSeqUnlift env $ const (createWheelJoint' w d)
    DestroyJoint i -> localSeqUnlift env $ const (destroyJoint' i)
    JointIsValid i -> localSeqUnlift env $ const (jointIsValid' i)
    MakeRot r -> localSeqUnlift env $ const (liftIO $ B2.makeRot r)
    RotateVector q v -> localSeqUnlift env $ const (liftIO $ B2.rotateVector q v)

--
