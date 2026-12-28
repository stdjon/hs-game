{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TemplateHaskell #-}

module ECS.World where

import ECS.Components

import Apecs.Effectful

makeWorld "ECSWorld" [''BodyCmpt, ''JointCmpt, ''ShapeCmpt, ''WorldCmpt]
