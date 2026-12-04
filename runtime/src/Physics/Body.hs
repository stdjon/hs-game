{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Physics.Body where

import Physics.Types

import B2.Box2D as B2
import B2.Types as B2
import qualified Data.Map as M
import Effectful
import Effectful.Prim.IORef (Prim, newIORef)

defaultBodyDef' :: (IOE :> es) => Eff es BodyDef
defaultBodyDef' = liftIO B2.defaultBodyDef

createBody' :: (IOE :> es, Prim :> es) => World -> BodyDef -> Eff es Body
createBody' world def = do
    bodyId <- liftIO $ B2.createBody (wWorldId world) def
    shapes <- newIORef M.empty
    return
        Body {
            bBodyId = bodyId,
            bShapes = shapes
        }

destroyBody' :: (IOE :> es) => Body -> Eff es ()
destroyBody' body = liftIO $ B2.destroyBody $ bBodyId body
