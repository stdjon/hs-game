{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Effect where

import Physics.Body
import Physics.World

import B2.Types
import Effectful
import Effectful.Dispatch.Dynamic

--

data PhysicsE :: Effect where
    CreateWorld :: PhysicsE m World
    DestroyWorld :: World -> PhysicsE m ()
    StepWorld :: World -> Float -> Int -> PhysicsE m ()
    CreateBody :: World -> BodyDef -> PhysicsE m Body
    DestroyBody :: Body -> PhysicsE m ()

type instance DispatchOf PhysicsE = Dynamic

createWorld :: (PhysicsE :> es) => Eff es World
createWorld = send CreateWorld

destroyWorld :: (PhysicsE :> es) => World -> Eff es ()
destroyWorld id' = send $ DestroyWorld id'

stepWorld :: (PhysicsE :> es) => World -> Float -> Int -> Eff es ()
stepWorld id' ts sc = send $ StepWorld id' ts sc

createBody :: (PhysicsE :> es) => World -> BodyDef -> Eff es Body
createBody w d = send $ CreateBody w d

destroyBody :: (PhysicsE :> es) => Body -> Eff es ()
destroyBody id' = send $ DestroyBody id'

runPhysicsE :: (IOE :> es) => Eff (PhysicsE : es) a -> Eff es a
runPhysicsE = interpret $ \env -> \case
    CreateWorld -> localSeqUnlift env $ const createWorld'
    DestroyWorld i -> localSeqUnlift env $ const (destroyWorld' i)
    StepWorld i t c -> localSeqUnlift env $ const (stepWorld' i t c)
    CreateBody w d -> localSeqUnlift env $ const (createBody' w d)
    DestroyBody i -> localSeqUnlift env $ const (destroyBody' i)

--
