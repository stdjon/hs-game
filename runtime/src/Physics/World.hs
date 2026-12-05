{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.World where

import Physics.Types

import B2.Box2D as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, newIORef)

defaultWorldDef' :: (IOE :> es) => Eff es WorldDef
defaultWorldDef' = liftIO B2.defaultWorldDef

createWorld' :: (IOE :> es, Prim :> es) => WorldDef -> Eff es World
createWorld' def = do
    worldId <- liftIO $ B2.createWorld def
    bodies <- newIORef M.empty
    joints <- newIORef M.empty
    return
        World {
            wWorldId = worldId,
            wBodies = bodies,
            wJoints = joints
        }

destroyWorld' :: (IOE :> es) => World -> Eff es ()
destroyWorld' world = liftIO $ B2.destroyWorld $ wWorldId world

stepWorld' :: (IOE :> es) => World -> Float -> Int -> Eff es ()
stepWorld' world timeStep subStepCount =
    liftIO $ world_Step (wWorldId world) timeStep subStepCount

isValidWorld' :: (IOE :> es) => World -> Eff es Bool
isValidWorld' world = liftIO $ world_IsValid $ wWorldId world
