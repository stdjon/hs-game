{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Shape where

import Physics.Body

import B2.Box2D as B2
import B2.Collision as B2
import B2.Id as B2
import B2.Types as B2
import Effectful

newtype Shape = Shape {
    _shapeId :: ShapeId
}

makeBox' :: (IOE :> es) => Float -> Float -> Eff es Polygon
makeBox' hw hh = liftIO $ B2.makeBox hw hh

defaultShapeDef' :: (IOE :> es) => Eff es ShapeDef
defaultShapeDef' = liftIO B2.defaultShapeDef

createCircleShape' ::
    (IOE :> es) => Body -> ShapeDef -> Circle -> Eff es Shape
createCircleShape' (Body bodyId) def circle =
    liftIO $ Shape <$> B2.createCircleShape bodyId def circle

createPolygonShape' ::
    (IOE :> es) => Body -> ShapeDef -> Polygon -> Eff es Shape
createPolygonShape' (Body bodyId) def poly =
    liftIO $ Shape <$> B2.createPolygonShape bodyId def poly

destroyShape' :: (IOE :> es) => Shape -> Bool -> Eff es ()
destroyShape' (Shape id') updateBodyMass = liftIO $ B2.destroyShape id' updateBodyMass
