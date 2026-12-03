{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.World where

import B2.Box2D as B2
import B2.Id as B2
import B2.Types as B2
import Effectful

newtype World = World {
    _worldId :: WorldId
}

defaultWorldDef' :: (IOE :> es) => Eff es WorldDef
defaultWorldDef' = liftIO B2.defaultWorldDef

createWorld' :: (IOE :> es) => WorldDef -> Eff es World
createWorld' def = liftIO $ World <$> B2.createWorld def

destroyWorld' :: (IOE :> es) => World -> Eff es ()
destroyWorld' (World id') = liftIO $ B2.destroyWorld id'

stepWorld' :: (IOE :> es) => World -> Float -> Int -> Eff es ()
stepWorld' (World id') timeStep subStepCount =
    liftIO $ world_Step id' timeStep subStepCount
