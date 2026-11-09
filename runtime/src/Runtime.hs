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
import TCP.Client

import Control.Concurrent.MVar (takeMVar)
import Control.Monad (forM_)
import Control.Monad.Extra (whenM)
import Data.IORef (writeIORef)
import Effectful
import Effectful.State.Static.Local (runState)
import Options.Applicative
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)

--

runInitialEffects ::
    Eff
        [ IOE,
          ConfigurationE,
          ConnectTCPE,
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
        . runConnectTCPE
        . runConfigurationE
        . runCreateRuntimeE
        . inject

--

startRuntime :: IO ()
startRuntime = do
    hSetBuffering stdout LineBuffering
    hSetBuffering stderr LineBuffering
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
        (aliveRef, doneMVar) <- connectTCP (tcpclient opts)
        withSDL3_ $ withFont_ $ do
            mRT <- createRuntime opts
            forM_ mRT $ \rt -> do
                runState rt $ runRuntimeE $ do
                    update
                    destroyRuntime
        liftIO $ writeIORef aliveRef False
        liftIO $ takeMVar doneMVar
  where
    update = whenM updateRuntime update
