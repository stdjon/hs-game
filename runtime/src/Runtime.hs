{-# LANGUAGE DataKinds #-}

module Runtime (startRuntime) where

import NK
import Runtime.Effect
import SDL.Events
import SDL.Font
import SDL.Gamepad
import SDL.Init
import SDL.Render
import SDL.Video

import Control.Monad (forM_, when)
import Effectful
import Effectful.State.Static.Local (runState)

--

runInitialEffects ::
    Eff
        [IOE, CreateRuntimeE, EventsE, FontE, GamepadE, InitE, NKE, RenderE, VideoE]
        a ->
    IO a
runInitialEffects =
    runEff
        . runInitE
        . runFontE
        . runNKE
        . runGamepadE
        . runEventsE
        . runRenderE
        . runVideoE
        . runCreateRuntimeE
        . inject

--

startRuntime :: IO ()
startRuntime =
    runInitialEffects $ do
        withSDL3_ $ withFont_ $ do
            mRT <- createRuntime
            forM_ mRT $ \rt -> do
                runState rt $ runRuntimeE $ do
                    update
                    destroyRuntime
  where
    update =
        updateRuntime >>= flip when update
