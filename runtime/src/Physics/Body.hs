{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Body where

import Physics.Types

import B2.Box2D as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, newIORef, readIORef, writeIORef)

defaultBodyDef' :: (IOE :> es) => Eff es BodyDef
defaultBodyDef' = liftIO B2.defaultBodyDef

createBody' :: (IOE :> es, Prim :> es) => World -> BodyDef -> Eff es Body
createBody' world def = do
    let mapRef = wBodies world
    bodyId <- liftIO $ B2.createBody (wWorldId world) def
    shapes <- newIORef M.empty
    let body =
            Body {
                bWorld = world,
                bBodyId = bodyId,
                bShapes = shapes
            }
    map' <- readIORef mapRef
    writeIORef mapRef $ M.insert bodyId body map'
    return body

destroyBody' :: (IOE :> es, Prim :> es) => Body -> Eff es ()
destroyBody' body = do
    let mapRef = wBodies $ bWorld body
        bodyId = bBodyId body
    map' <- readIORef mapRef
    writeIORef mapRef $ M.delete bodyId map'
    liftIO $ B2.destroyBody bodyId

isValidBody' :: (IOE :> es) => Body -> Eff es Bool
isValidBody' body = liftIO $ body_IsValid $ bBodyId body
