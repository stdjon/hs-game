{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Runtime (startRuntime) where

import DB.Effect
import ECS.World
import Logic.Init
import NK
import Physics.Effect
import Runtime.AppState
import Runtime.Configuration
import Runtime.Effect
import Runtime.Options
import SDL.Events
import SDL.Font
import SDL.Gamepad
import SDL.Gfx.Primitives
import SDL.Init
import SDL.Render
import SDL.Video
import TCP.Client
import TCP.Packet

import Apecs.Effectful (ECS, runECS)
import Control.Concurrent.MVar (takeMVar)
import Control.Monad (forM_, void, when)
import Control.Monad.Extra (whenM)
import Effectful
import Effectful.Concurrent (Concurrent, forkIO, runConcurrent)
import Effectful.Concurrent.STM (TChan, atomically, readTChan, writeTChan)
import Effectful.Exception (finally)
import Effectful.Prim.IORef (IORef, Prim, readIORef, runPrim, writeIORef)
import Effectful.State.Static.Shared (State, modify, runState)
import Options.Applicative
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)

--

runInitialEffects ::
    Eff
        [ CreateAppStateE,
          ConfigurationE,
          ConnectTCPE,
          PhysicsE,
          ECS ECSWorld,
          VideoE,
          RenderE,
          EventsE,
          GamepadE,
          NKE,
          DBE,
          PrimitivesE,
          FontE,
          InitE,
          Prim,
          Concurrent,
          IOE
        ]
        a ->
    IO a
runInitialEffects =
    runEff
        . runConcurrent
        . runPrim
        . runInitE
        . runFontE
        . runPrimitivesE
        . runDBE
        . runNKE
        . runGamepadE
        . runEventsE
        . runRenderE
        . runVideoE
        . runECS initECSWorld
        . runPhysicsE
        . runConnectTCPE
        . runConfigurationE
        . runCreateAppStateE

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
        withSDL3_ $ withFont_ $ do
            mAS <- createAppState opts
            forM_ mAS $ \as -> do
                runState as $ runAppStateE $ do
                    createPhysicsScene True
                    finally
                        ( do
                            when tcpClient $ do
                                runPacketClient aliveRef tcFrom tcTo
                            update
                        )
                        destroyAppState
        writeIORef aliveRef False
        liftIO $ takeMVar doneMVar
  where
    update = whenM updateAppState update

runPacketClient ::
    (Concurrent :> es, Prim :> es, State AppState :> es) =>
    IORef Bool -> TChan Packet -> TChan Packet -> Eff es ()
runPacketClient aliveRef tChanFromServer tChanToServer = do
    void $ forkIO loop
  where
    loop = do
        alive <- readIORef aliveRef
        when alive $ do
            packetIn <- atomically $ readTChan tChanFromServer
            case packetIn of
                PingPacket n -> do
                    modify $ \as -> as {asPacketCount = fromIntegral n}
                    atomically $ writeTChan tChanToServer $ PongPacket (n + 1)
                SetValuePacket n -> do
                    modify $ \as -> as {asLogicValue = fromIntegral n}
                _ -> return ()
            loop
