{-# LANGUAGE TypeFamilies #-}

module ECS.Components where

import Physics.Types

import Apecs.Effectful

newtype BodyCmpt = BodyCmpt (Body) deriving (Eq)
instance Component BodyCmpt where type Storage BodyCmpt = Map BodyCmpt

newtype JointCmpt = JointCmpt (Joint) deriving (Eq)
instance Component JointCmpt where type Storage JointCmpt = Map JointCmpt

newtype ShapeCmpt = ShapeCmpt (Shape, Body) deriving (Eq)
instance Component ShapeCmpt where type Storage ShapeCmpt = Map ShapeCmpt

newtype WorldCmpt = WorldCmpt (World) deriving (Eq)
instance Component WorldCmpt where type Storage WorldCmpt = Unique WorldCmpt
