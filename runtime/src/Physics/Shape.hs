{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Shape where

import Physics.Types

import B2.Box2D as B2
import B2.Collision as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, readIORef, writeIORef)

makeBox' :: (IOE :> es) => Float -> Float -> Eff es Polygon
makeBox' hw hh = liftIO $ B2.makeBox hw hh

defaultShapeDef' :: (IOE :> es) => Eff es ShapeDef
defaultShapeDef' = liftIO B2.defaultShapeDef

createCapsuleShape' ::
    (IOE :> es, Prim :> es) => Body -> ShapeDef -> Capsule -> Eff es Shape
createCapsuleShape' body def capsule = do
    let mapRef = bShapes body
    shapeId <- liftIO $ B2.createCapsuleShape (bBodyId body) def capsule
    let shape =
            Shape {
                sBody = body,
                sShapeId = shapeId
            }
    map' <- readIORef mapRef
    writeIORef mapRef $ M.insert shapeId shape map'
    return shape

createCircleShape' ::
    (IOE :> es, Prim :> es) => Body -> ShapeDef -> Circle -> Eff es Shape
createCircleShape' body def circle = do
    let mapRef = bShapes body
    shapeId <- liftIO $ B2.createCircleShape (bBodyId body) def circle
    let shape =
            Shape {
                sBody = body,
                sShapeId = shapeId
            }
    map' <- readIORef mapRef
    writeIORef mapRef $ M.insert shapeId shape map'
    return shape

createPolygonShape' ::
    (IOE :> es, Prim :> es) => Body -> ShapeDef -> Polygon -> Eff es Shape
createPolygonShape' body def poly = do
    let mapRef = bShapes body
    shapeId <- liftIO $ B2.createPolygonShape (bBodyId body) def poly
    let shape =
            Shape {
                sBody = body,
                sShapeId = shapeId
            }
    map' <- readIORef mapRef
    writeIORef mapRef $ M.insert shapeId shape map'
    return shape

destroyShape' :: (IOE :> es, Prim :> es) => Shape -> Bool -> Eff es ()
destroyShape' shape updateBodyMass = do
    let mapRef = bShapes $ sBody shape
        shapeId = sShapeId shape
    map' <- readIORef mapRef
    writeIORef mapRef $ M.delete shapeId map'
    liftIO $ B2.destroyShape (sShapeId shape) updateBodyMass

isValidShape' :: (IOE :> es) => Shape -> Eff es Bool
isValidShape' shape = liftIO $ shape_IsValid $ sShapeId shape
