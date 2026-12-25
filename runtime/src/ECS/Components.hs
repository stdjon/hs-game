{-# LANGUAGE TypeFamilies #-}

module ECS.Components where

import Apecs.Effectful
import B2.Id as B2

newtype BodyCmpt = BodyCmpt (BodyId) deriving (Eq)
instance Component BodyCmpt where type Storage BodyCmpt = Map BodyCmpt

newtype JointCmpt = JointCmpt (JointId) deriving (Eq)
instance Component JointCmpt where type Storage JointCmpt = Map JointCmpt

newtype ShapeCmpt = ShapeCmpt (ShapeId) deriving (Eq)
instance Component ShapeCmpt where type Storage ShapeCmpt = Map ShapeCmpt
