{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Joint where

import ECS.Components
import ECS.World
import Physics.Types

import Apecs.Effectful (ECS, destroy, newEntity, set)
import B2.Box2D as B2
import B2.Id as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, readIORef, writeIORef)

createJoint_ ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => World -> JointId -> Eff es Joint
createJoint_ world jointId = do
    let mapRef = wJoints world
    entity <- newEntity @ECSWorld ()
    let joint =
            Joint {
                jEntity = entity,
                jWorld = world,
                jJointId = jointId
            }
    map' <- readIORef mapRef
    set @ECSWorld entity $ JointCmpt joint
    writeIORef mapRef $ M.insert jointId joint map'
    return joint

defaultDistanceJointDef' :: (IOE :> es) => Eff es DistanceJointDef
defaultDistanceJointDef' = liftIO B2.defaultDistanceJointDef

createDistanceJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> DistanceJointDef -> Eff es Joint
createDistanceJoint' world def = do
    jointId <- liftIO $ B2.createDistanceJoint (wWorldId world) def
    createJoint_ world jointId

defaultFilterJointDef' :: (IOE :> es) => Eff es FilterJointDef
defaultFilterJointDef' = liftIO B2.defaultFilterJointDef

createFilterJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> FilterJointDef -> Eff es Joint
createFilterJoint' world def = do
    jointId <- liftIO $ B2.createFilterJoint (wWorldId world) def
    createJoint_ world jointId

defaultMotorJointDef' :: (IOE :> es) => Eff es MotorJointDef
defaultMotorJointDef' = liftIO B2.defaultMotorJointDef

createMotorJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> MotorJointDef -> Eff es Joint
createMotorJoint' world def = do
    jointId <- liftIO $ B2.createMotorJoint (wWorldId world) def
    createJoint_ world jointId

defaultMoverJointDef' :: (IOE :> es) => Eff es MoverJointDef
defaultMoverJointDef' = liftIO B2.defaultMoverJointDef

createMoverJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> MoverJointDef -> Eff es Joint
createMoverJoint' world def = do
    jointId <- liftIO $ B2.createMoverJoint (wWorldId world) def
    createJoint_ world jointId

defaultPogoJointDef' :: (IOE :> es) => Eff es PogoJointDef
defaultPogoJointDef' = liftIO B2.defaultPogoJointDef

createPogoJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> PogoJointDef -> Eff es Joint
createPogoJoint' world def = do
    jointId <- liftIO $ B2.createPogoJoint (wWorldId world) def
    createJoint_ world jointId

defaultPrismaticJointDef' :: (IOE :> es) => Eff es PrismaticJointDef
defaultPrismaticJointDef' = liftIO B2.defaultPrismaticJointDef

createPrismaticJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> PrismaticJointDef -> Eff es Joint
createPrismaticJoint' world def = do
    jointId <- liftIO $ B2.createPrismaticJoint (wWorldId world) def
    createJoint_ world jointId

defaultRevoluteJointDef' :: (IOE :> es) => Eff es RevoluteJointDef
defaultRevoluteJointDef' = liftIO B2.defaultRevoluteJointDef

createRevoluteJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> RevoluteJointDef -> Eff es Joint
createRevoluteJoint' world def = do
    jointId <- liftIO $ B2.createRevoluteJoint (wWorldId world) def
    createJoint_ world jointId

defaultWeldJointDef' :: (IOE :> es) => Eff es WeldJointDef
defaultWeldJointDef' = liftIO B2.defaultWeldJointDef

createWeldJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> WeldJointDef -> Eff es Joint
createWeldJoint' world def = do
    jointId <- liftIO $ B2.createWeldJoint (wWorldId world) def
    createJoint_ world jointId

defaultWheelJointDef' :: (IOE :> es) => Eff es WheelJointDef
defaultWheelJointDef' = liftIO B2.defaultWheelJointDef

createWheelJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    World -> WheelJointDef -> Eff es Joint
createWheelJoint' world def = do
    jointId <- liftIO $ B2.createWheelJoint (wWorldId world) def
    createJoint_ world jointId

destroyJoint' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => Joint -> Eff es ()
destroyJoint' joint = do
    let mapRef = wJoints $ jWorld joint
        jointId = jJointId joint
    map' <- readIORef mapRef
    destroy @JointCmpt @ECSWorld $ jEntity joint
    writeIORef mapRef $ M.delete jointId map'
    liftIO $ B2.destroyJoint jointId

jointIsValid' :: (IOE :> es) => Joint -> Eff es Bool
jointIsValid' joint = liftIO $ joint_IsValid $ jJointId joint
