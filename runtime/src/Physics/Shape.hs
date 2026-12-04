{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Shape where

import Physics.Types

import B2.Box2D as B2
import B2.Collision as B2
import B2.Types as B2
import Effectful

makeBox' :: (IOE :> es) => Float -> Float -> Eff es Polygon
makeBox' hw hh = liftIO $ B2.makeBox hw hh

defaultShapeDef' :: (IOE :> es) => Eff es ShapeDef
defaultShapeDef' = liftIO B2.defaultShapeDef

createCircleShape' ::
    (IOE :> es) => Body -> ShapeDef -> Circle -> Eff es Shape
createCircleShape' body def circle =
    liftIO $ Shape <$> B2.createCircleShape (bBodyId body) def circle

createPolygonShape' ::
    (IOE :> es) => Body -> ShapeDef -> Polygon -> Eff es Shape
createPolygonShape' body def poly =
    liftIO $ Shape <$> B2.createPolygonShape (bBodyId body) def poly

destroyShape' :: (IOE :> es) => Shape -> Bool -> Eff es ()
destroyShape' shape updateBodyMass =
    liftIO $ B2.destroyShape (sShapeId shape) updateBodyMass
