{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Shape where

import ECS.Components
import ECS.World
import Physics.Types

import Apecs.Effectful (ECS, destroy, newEntity, set)
import B2.Box2D as B2
import B2.Collision as B2
import B2.Id as B2
import B2.MathTypes as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, readIORef, writeIORef)

createShape_ ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => Body -> ShapeId -> Eff es Shape
createShape_ body shapeId = do
    let mapRef = bShapes body
    entity <- newEntity @ECSWorld ()
    let shape =
            Shape {
                sEntity = entity,
                sBody = body,
                sShapeId = shapeId
            }
    map' <- readIORef mapRef
    set @ECSWorld entity (ShapeCmpt (shape, body))
    writeIORef mapRef $ M.insert shapeId shape map'
    return shape

makeBox' :: (IOE :> es) => Float -> Float -> Eff es Polygon
makeBox' hw hh = liftIO $ B2.makeBox hw hh

makeOffsetBox' :: (IOE :> es) => Float -> Float -> Vec2 -> Rot -> Eff es Polygon
makeOffsetBox' hw hh pos rot = liftIO $ B2.makeOffsetBox hw hh pos rot

defaultShapeDef' :: (IOE :> es) => Eff es ShapeDef
defaultShapeDef' = liftIO B2.defaultShapeDef

createCapsuleShape' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    Body -> ShapeDef -> Capsule -> Eff es Shape
createCapsuleShape' body def capsule = do
    shapeId <- liftIO $ B2.createCapsuleShape (bBodyId body) def capsule
    createShape_ body shapeId

createCircleShape' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    Body -> ShapeDef -> Circle -> Eff es Shape
createCircleShape' body def circle = do
    shapeId <- liftIO $ B2.createCircleShape (bBodyId body) def circle
    createShape_ body shapeId

createPolygonShape' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) =>
    Body -> ShapeDef -> Polygon -> Eff es Shape
createPolygonShape' body def poly = do
    shapeId <- liftIO $ B2.createPolygonShape (bBodyId body) def poly
    createShape_ body shapeId

destroyShape' ::
    (IOE :> es, ECS ECSWorld :> es, Prim :> es) => Shape -> Bool -> Eff es ()
destroyShape' shape updateBodyMass = do
    let mapRef = bShapes $ sBody shape
        shapeId = sShapeId shape
    map' <- readIORef mapRef
    destroy @ShapeCmpt @ECSWorld $ sEntity shape
    writeIORef mapRef $ M.delete shapeId map'
    liftIO $ B2.destroyShape (sShapeId shape) updateBodyMass

shapeIsValid' :: (IOE :> es) => Shape -> Eff es Bool
shapeIsValid' shape = liftIO $ shape_IsValid $ sShapeId shape

shapeGetType' :: (IOE :> es) => Shape -> Eff es ShapeType
shapeGetType' shape = liftIO $ shape_GetType $ sShapeId shape

shapeGetCircle' :: (IOE :> es) => Shape -> Eff es Circle
shapeGetCircle' shape = liftIO $ shape_GetCircle $ sShapeId shape

shapeGetPolygon' :: (IOE :> es) => Shape -> Eff es Polygon
shapeGetPolygon' shape = liftIO $ shape_GetPolygon $ sShapeId shape
