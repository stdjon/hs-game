{-# LANGUAGE DataKinds #-}

module Runtime (startRuntime) where

import Runtime.Effect
import SDL.Events
import SDL.Render
import SDL.Video

import Control.Monad (forM_, when)
import Effectful
import Effectful.State.Static.Local (runState)

--

runInitialEffects ::
    Eff [CreateRuntimeE, VideoE, RenderE, EventsE, IOE] a -> IO a
runInitialEffects =
    runEff
        . runEventsE
        . runRenderE
        . runVideoE
        . runCreateRuntimeE

--

startRuntime :: IO ()
startRuntime =
    runInitialEffects $ do
        mRT <- createRuntime
        forM_ mRT $ \rt -> do
            runState rt $ runRuntimeE $ do
                update
                destroyRuntime
  where
    update =
        updateRuntime >>= flip when update
