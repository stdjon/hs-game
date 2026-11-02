{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Render.Update where

import Runtime.Types
import SDL.Render

import Control.Monad (void)
import Effectful
import Effectful.State.Static.Local
import Linear (V4 (..))

renderUpdate ::
    (IOE :> es, RenderE :> es, State RtRenderer :> es) => Eff es ()
renderUpdate = do
    rnd <- gets rtrRenderer
    void $ setRenderDrawColour rnd (V4 63 63 63 255)
    void $ renderClear rnd
    void $ renderPresent rnd
    k <- gets rtrUpdateCount
    liftIO $ putStrLn $ "renderUpdate " <> show k
    put $ RtRenderer rnd (k + 1)
