{-# LANGUAGE DataKinds #-}

module Runtime (startRuntime) where

import NK
import Runtime.Configuration
import Runtime.Effect
import Runtime.Options
import SDL.Events
import SDL.Font
import SDL.Gamepad
import SDL.Init
import SDL.Render
import SDL.Video

import Control.Monad (forM_)
import Control.Monad.Extra (whenM)
import Effectful
import Effectful.State.Static.Local (runState)
import Options.Applicative

--

runInitialEffects ::
    Eff
        [ IOE,
          ConfigurationE,
          CreateRuntimeE,
          EventsE,
          FontE,
          GamepadE,
          InitE,
          NKE,
          RenderE,
          VideoE
        ]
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
        . runConfigurationE
        . runCreateRuntimeE
        . inject

--

startRuntime :: IO ()
startRuntime =
    startRuntime' =<< execParser optsInfo
  where
    optsInfo =
        info
            (options <**> helper)
            ( fullDesc
                <> progDesc "Game"
                <> header "An interactive entertainment program."
            )

startRuntime' :: Options -> IO ()
startRuntime' opts =
    runInitialEffects $ do
        withSDL3_ $ withFont_ $ do
            mRT <- createRuntime opts
            forM_ mRT $ \rt -> do
                runState rt $ runRuntimeE $ do
                    update
                    destroyRuntime
  where
    update = whenM updateRuntime update
