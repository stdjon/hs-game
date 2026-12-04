module Physics.Types where

import B2.Id as B2
import qualified Data.Map as M
import Effectful.Prim.IORef (IORef)

data World = World {
    wWorldId :: WorldId,
    wBodies :: IORef (M.Map BodyId Body)
}

data Body = Body {
    bWorld :: World,
    bBodyId :: BodyId,
    bShapes :: IORef (M.Map ShapeId Shape)
}

data Shape = Shape {
    sBody :: Body,
    sShapeId :: ShapeId
}
