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
