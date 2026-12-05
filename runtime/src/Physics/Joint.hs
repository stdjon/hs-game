{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Joint where

import Physics.Types

import B2.Box2D as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, readIORef, writeIORef)

defaultDistanceJointDef' :: (IOE :> es) => Eff es DistanceJointDef
defaultDistanceJointDef' = liftIO B2.defaultDistanceJointDef

createDistanceJoint' ::
    (IOE :> es, Prim :> es) => World -> DistanceJointDef -> Eff es Joint
createDistanceJoint' world def = do
    let mapRef = wJoints world
    jointId <- liftIO $ B2.createDistanceJoint (wWorldId world) def
    let joint =
            Joint {
                jWorld = world,
                jJointId = jointId
            }
    map' <- readIORef mapRef
    writeIORef mapRef $ M.insert jointId joint map'
    return joint

defaultMoverJointDef' :: (IOE :> es) => Eff es MoverJointDef
defaultMoverJointDef' = liftIO B2.defaultMoverJointDef

createMoverJoint' ::
    (IOE :> es, Prim :> es) => World -> MoverJointDef -> Eff es Joint
createMoverJoint' world def = do
    let mapRef = wJoints world
    jointId <- liftIO $ B2.createMoverJoint (wWorldId world) def
    let joint =
            Joint {
                jWorld = world,
                jJointId = jointId
            }
    map' <- readIORef mapRef
    writeIORef mapRef $ M.insert jointId joint map'
    return joint

defaultPogoJointDef' :: (IOE :> es) => Eff es PogoJointDef
defaultPogoJointDef' = liftIO B2.defaultPogoJointDef

createPogoJoint' ::
    (IOE :> es, Prim :> es) => World -> PogoJointDef -> Eff es Joint
createPogoJoint' world def = do
    let mapRef = wJoints world
    jointId <- liftIO $ B2.createPogoJoint (wWorldId world) def
    let joint =
            Joint {
                jWorld = world,
                jJointId = jointId
            }
    map' <- readIORef mapRef
    writeIORef mapRef $ M.insert jointId joint map'
    return joint

destroyJoint' :: (IOE :> es, Prim :> es) => Joint -> Eff es ()
destroyJoint' joint = do
    let mapRef = wJoints $ jWorld joint
        jointId = jJointId joint
    map' <- readIORef mapRef
    writeIORef mapRef $ M.delete jointId map'
    liftIO $ B2.destroyJoint jointId

isValidJoint' :: (IOE :> es) => Joint -> Eff es Bool
isValidJoint' joint = liftIO $ joint_IsValid $ jJointId joint
