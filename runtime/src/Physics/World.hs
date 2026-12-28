{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Physics.World where

import ECS.Components
import ECS.World
import Physics.Types

import Apecs.Effectful (ECS, destroy, newEntity, set)
import B2.Box2D as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, newIORef, writeIORef)

defaultWorldDef' :: (IOE :> es) => Eff es WorldDef
defaultWorldDef' = liftIO B2.defaultWorldDef

createWorld' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => WorldDef -> Eff es World
createWorld' def = do
    worldId <- liftIO $ B2.createWorld def
    bodies <- newIORef M.empty
    joints <- newIORef M.empty
    entity <- newEntity @ECSWorld ()
    let world =
            World {
                wEntity = entity,
                wWorldId = worldId,
                wBodies = bodies,
                wJoints = joints
            }
    set @ECSWorld entity $ WorldCmpt world
    return world

destroyWorld' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => World -> Eff es ()
destroyWorld' world = do
    writeIORef (wBodies world) M.empty
    writeIORef (wJoints world) M.empty
    destroy @WorldCmpt @ECSWorld $ wEntity world
    liftIO $ B2.destroyWorld $ wWorldId world

worldStep' :: (IOE :> es) => World -> Float -> Int -> Eff es ()
worldStep' world timeStep subStepCount =
    liftIO $ world_Step (wWorldId world) timeStep subStepCount

worldIsValid' :: (IOE :> es) => World -> Eff es Bool
worldIsValid' world = liftIO $ world_IsValid $ wWorldId world
