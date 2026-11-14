{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Runtime (startRuntime) where

import NK
import Runtime.AppState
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

import Control.Concurrent.MVar (takeMVar)
import Control.Monad (forM_, void, when)
import Control.Monad.Extra (whenM)
import Effectful
import Effectful.Concurrent (Concurrent, forkIO, runConcurrent, threadDelay)
import Effectful.Concurrent.STM (TChan, atomically, tryReadTChan, writeTChan)
import Effectful.Prim.IORef (IORef, Prim, readIORef, runPrim, writeIORef)
import Effectful.State.Static.Shared (State, modify, runState)
import Options.Applicative
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)

--

runInitialEffects ::
    Eff
        [ IOE,
          ConfigurationE,
          ConnectTCPE,
          CreateAppStateE,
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
        . runConcurrent
        . runPrim
        . runInitE
        . runFontE
        . runNKE
        . runGamepadE
        . runEventsE
        . runRenderE
        . runVideoE
        . runConnectTCPE
        . runConfigurationE
        . runCreateAppStateE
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
        runConcurrent $ runPrim $ do
            withSDL3_ $ withFont_ $ do
                mAS <- createAppState opts
                forM_ mAS $ \as -> do
                    runState as $ runAppStateE $ do
                        when tcpClient $ do
                            runPacketClient aliveRef tcFrom tcTo
                        update
                        destroyAppState
            writeIORef aliveRef False
            liftIO $ takeMVar doneMVar
  where
    update = whenM updateAppState update

runPacketClient ::
    (IOE :> es, Concurrent :> es, Prim :> es, State AppState :> es) =>
    IORef Bool -> TChan Packet -> TChan Packet -> Eff es ()
runPacketClient aliveRef tChanFromServer tChanToServer = do
    void $ forkIO loop
  where
    loop = do
        alive <- readIORef aliveRef
        when alive $ do
            mPacketIn <- atomically $ tryReadTChan tChanFromServer
            case mPacketIn of
                Just packet@(PingPacket n) -> do
                    liftIO $ putStrLn $ "Client got " <> show packet
                    atomically $ writeTChan tChanToServer $ PongPacket (n + 1)
                Just packet@(SetValuePacket n) -> do
                    liftIO $ putStrLn $ "Client got " <> show packet
                    modify $ \as -> as {asLogicValue = fromIntegral n}
                _ -> return ()
            threadDelay 250000
            loop

