{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Body where

import ECS.Components
import ECS.World
import Physics.Types

import Apecs.Effectful (ECS, destroy, newEntity, set)
import B2.Box2D as B2
import B2.MathTypes as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, newIORef, readIORef, writeIORef)

defaultBodyDef' :: (IOE :> es) => Eff es BodyDef
defaultBodyDef' = liftIO B2.defaultBodyDef

createBody' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => World -> BodyDef -> Eff es Body
createBody' world def = do
    let mapRef = wBodies world
    bodyId <- liftIO $ B2.createBody (wWorldId world) def
    shapes <- newIORef M.empty
    entity <- newEntity @ECSWorld ()
    let body =
            Body {
                bEntity = entity,
                bWorld = world,
                bBodyId = bodyId,
                bShapes = shapes
            }
    map' <- readIORef mapRef
    set @ECSWorld entity $ BodyCmpt body
    writeIORef mapRef $ M.insert bodyId body map'
    return body

destroyBody' :: (IOE :> es, ECS ECSWorld :> es, Prim :> es) => Body -> Eff es ()
destroyBody' body = do
    writeIORef (bShapes body) M.empty
    let mapRef = wBodies $ bWorld body
        bodyId = bBodyId body
    map' <- readIORef mapRef
    destroy @BodyCmpt @ECSWorld $ bEntity body
    writeIORef mapRef $ M.delete bodyId map'
    liftIO $ B2.destroyBody bodyId

bodyIsValid' :: (IOE :> es) => Body -> Eff es Bool
bodyIsValid' body = liftIO $ body_IsValid $ bBodyId body

bodyGetType' :: (IOE :> es) => Body -> Eff es BodyType
bodyGetType' body = liftIO $ body_GetType $ bBodyId body

bodyGetPosition' :: (IOE :> es) => Body -> Eff es Pos
bodyGetPosition' body = liftIO $ body_GetPosition $ bBodyId body

bodyGetRotation' :: (IOE :> es) => Body -> Eff es Rot
bodyGetRotation' body = liftIO $ body_GetRotation $ bBodyId body
