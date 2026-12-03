{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TypeOperators #-}

module Physics.World where

import B2.Box2D as B2
import B2.Id as B2
import B2.MathTypes as B2
import B2.Types as B2
import Effectful
import Optics.Core ((.~), (<&>))

newtype World = World {
    _worldId :: WorldId
}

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
