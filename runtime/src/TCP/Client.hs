{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module TCP.Client (
    ConnectTCPE,
    runConnectTCPE,
    connectTCP,
) where

import TCP.Packet

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar)
import Control.Monad (void)
import Data.IORef
import Effectful
import Effectful.Dispatch.Dynamic
import Network.Simple.TCP (connect)

--

data ConnectTCPE :: Effect where
    ConnectTCP :: Bool -> ConnectTCPE m (IORef Bool, MVar ())

type instance DispatchOf ConnectTCPE = Dynamic

connectTCP :: (ConnectTCPE :> es) => Bool -> Eff es (IORef Bool, MVar ())
connectTCP b = send $ ConnectTCP b

runConnectTCPE ::
    (IOE :> es) => Eff (ConnectTCPE : es) a -> Eff es a
runConnectTCPE = interpret $ \env -> \case
    ConnectTCP b -> localSeqUnlift env $ const (connectTCP' b)

--

connectTCP' :: (IOE :> es) => Bool -> Eff es (IORef Bool, MVar ())
connectTCP' doConnect = do
    aliveRef <- liftIO $ newIORef True
    if doConnect
        then connectTCP_ aliveRef
        else do
            doneMVar <- liftIO $ newMVar ()
            return (aliveRef, doneMVar)

connectTCP_ :: (IOE :> es) => IORef Bool -> Eff es (IORef Bool, MVar ())
connectTCP_ aliveRef = do
    doneMVar <- liftIO newEmptyMVar
    void $ liftIO $ forkIO $ connect "localhost" "4202" $ \(socket, remoteAddr) -> do
        putStrLn $ "TCP connection to " <> show remoteAddr <> " " <> show socket
        loop socket aliveRef doneMVar
    return (aliveRef, doneMVar)
  where
    loop socket' aliveRef' doneMVar' = do
        mPacket <- liftIO $ recvPacket socket'
        case mPacket of
            Just packet@(PingPacket n) -> do
                putStrLn $ "Client got " <> show packet
                alive <- readIORef aliveRef'
                if alive
                    then do
                        liftIO $ sendPacket socket' $ PongPacket (n + 1)
                        liftIO $ threadDelay 1000000
                        loop socket' aliveRef' doneMVar'
                    else do
                        liftIO $ sendPacket socket' ByePacket
                        liftIO $ putMVar doneMVar' ()
            _ -> return ()
