{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Render.Update where

import Runtime.Types
import SDL.Render

import Control.Monad (void)
import Effectful
import Effectful.State.Static.Local
import Linear (V4 (..))

renderUpdate :: (IOE :> es, RenderE :> es, State Runtime :> es) => Eff es ()
renderUpdate = do
    rnd' <- gets rtRenderer
    let rnd = rtrRenderer rnd'
    void $ setRenderDrawColour rnd (V4 63 63 63 255)
    void $ renderClear rnd
    void $ renderPresent rnd
    let k = rtrUpdateCount rnd'
    liftIO $ putStrLn $ "renderUpdate " <> show k
    modify $ \rt -> rt {rtRenderer = rnd (k + 1)}
