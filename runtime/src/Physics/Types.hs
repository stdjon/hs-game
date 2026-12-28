module Physics.Types where

import Apecs.Effectful (Entity)
import B2.Id as B2
import qualified Data.Map as M
import Effectful.Prim.IORef (IORef)

data World = World {
    wEntity :: Entity,
    wWorldId :: WorldId,
    wBodies :: IORef (M.Map BodyId Body),
    wJoints :: IORef (M.Map JointId Joint)
}
    deriving (Eq)

data Body = Body {
    bEntity :: Entity,
    bWorld :: World,
    bBodyId :: BodyId,
    bShapes :: IORef (M.Map ShapeId Shape)
}
    deriving (Eq)

data Shape = Shape {
    sEntity :: Entity,
    sBody :: Body,
    sShapeId :: ShapeId
}
    deriving (Eq)

data Joint = Joint {
    jEntity :: Entity,
    jWorld :: World,
    jJointId :: JointId
}
    deriving (Eq)
