{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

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
import TCP.Packet

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (takeMVar)
import Control.Concurrent.STM (TChan, atomically, tryReadTChan, writeTChan)
import Control.Monad (forM_, void, when)
import Control.Monad.Extra (whenM)
import Data.IORef (IORef, readIORef, writeIORef)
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
        let tcpClient = tcpclient opts
        (aliveRef, doneMVar, tcFrom, tcTo) <- connectTCP tcpClient
        when tcpClient $ runPacketClient aliveRef tcFrom tcTo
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

runPacketClient ::
    (IOE :> es) => IORef Bool -> TChan Packet -> TChan Packet -> Eff es ()
runPacketClient aliveRef tChanFromServer tChanToServer = liftIO $ do
    void $ forkIO loop
  where
    loop = do
        alive <- readIORef aliveRef
        when alive $ do
            mPacketIn <- atomically $ tryReadTChan tChanFromServer
            case mPacketIn of
                Just packet@(PingPacket n) -> do
                    putStrLn $ "Client got " <> show packet
                    atomically $ writeTChan tChanToServer $ PongPacket (n + 1)
                _ -> return ()
            threadDelay 250000
            loop
