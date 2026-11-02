{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Render.Update where

import SDL.Render

import Control.Monad (void)
import Effectful
import Effectful.State.Static.Local
import Linear (V4 (..))

renderUpdate :: (RenderE :> es, State Renderer :> es) => Eff es ()
renderUpdate = do
    rnd <- get
    void $ setRenderDrawColour rnd (V4 63 63 63 255)
    void $ renderClear rnd
    void $ renderPresent rnd
