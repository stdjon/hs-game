{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Body where

import Physics.World

import B2.Box2D as B2
import B2.Id as B2
import B2.Types as B2
import Effectful

newtype Body = Body {
    _bodyId :: BodyId
}

defaultBodyDef' :: (IOE :> es) => Eff es BodyDef
defaultBodyDef' = liftIO B2.defaultBodyDef

createBody' :: (IOE :> es) => World -> BodyDef -> Eff es Body
createBody' (World worldId) def = liftIO $ Body <$> B2.createBody worldId def

destroyBody' :: (IOE :> es) => Body -> Eff es ()
destroyBody' (Body id') = liftIO $ B2.destroyBody id'
