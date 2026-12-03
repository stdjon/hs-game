{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Physics.World where

import B2.Box2D as B2
import B2.Id as B2
import B2.MathTypes as B2
import B2.Types as B2
import Effectful
import Effectful.Dispatch.Dynamic
import Optics.Core ((.~), (<&>))

newtype World = World {
    _worldId :: WorldId
}

--

data PhysicsE :: Effect where
    CreateWorld :: PhysicsE m World
    DestroyWorld :: World -> PhysicsE m ()
    StepWorld :: World -> Float -> Int -> PhysicsE m ()

type instance DispatchOf PhysicsE = Dynamic

createWorld :: (PhysicsE :> es) => Eff es World
createWorld = send CreateWorld

destroyWorld :: (PhysicsE :> es) => World -> Eff es ()
destroyWorld id' = send $ DestroyWorld id'

stepWorld :: (PhysicsE :> es) => World -> Float -> Int -> Eff es ()
stepWorld id' ts sc = send $ StepWorld id' ts sc

runPhysicsE :: (IOE :> es) => Eff (PhysicsE : es) a -> Eff es a
runPhysicsE = interpret $ \env -> \case
    CreateWorld -> localSeqUnlift env $ const createWorld'
    DestroyWorld i -> localSeqUnlift env $ const (destroyWorld' i)
    StepWorld i t c -> localSeqUnlift env $ const (stepWorld' i t c)

--

createWorld' :: (IOE :> es) => Eff es World
createWorld' = liftIO $ do
    worldDef <- defaultWorldDef <&> #gravity .~ Vec2 0 (-10)
    worldId <- B2.createWorld worldDef
    return
        World {
            _worldId = worldId
        }

destroyWorld' :: (IOE :> es) => World -> Eff es ()
destroyWorld' (World id') = liftIO $ B2.destroyWorld id'

stepWorld' :: (IOE :> es) => World -> Float -> Int -> Eff es ()
stepWorld' (World id') timeStep subStepCount =
    liftIO $ world_Step id' timeStep subStepCount
