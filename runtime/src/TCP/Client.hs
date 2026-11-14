{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module TCP.Client (
    ConnectTCPE,
    runConnectTCPE,
    connectTCP,
) where

import TCP.Packet

import Control.Monad (forM_, void)
import Effectful
import Effectful.Concurrent (Concurrent, forkIO, threadDelay)
import Effectful.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar)
import Effectful.Concurrent.STM (
    TChan,
    atomically,
    newTChanIO,
    tryReadTChan,
    writeTChan,
 )
import Effectful.Dispatch.Dynamic
import Effectful.Prim.IORef (IORef, Prim, newIORef, readIORef)
import Network.Simple.TCP (connect)
import Network.Socket (SocketOption (..), setSocketOption)

--

data ConnectTCPE :: Effect where
    ConnectTCP ::
        Bool -> ConnectTCPE m (IORef Bool, MVar (), TChan Packet, TChan Packet)

type instance DispatchOf ConnectTCPE = Dynamic

connectTCP ::
    (ConnectTCPE :> es) =>
    Bool -> Eff es (IORef Bool, MVar (), TChan Packet, TChan Packet)
connectTCP b = send $ ConnectTCP b

runConnectTCPE ::
    (IOE :> es, Concurrent :> es, Prim :> es) =>
    Eff (ConnectTCPE : es) a -> Eff es a
runConnectTCPE = interpret $ \env -> \case
    ConnectTCP b -> localSeqUnlift env $ const (connectTCP' b)

--

connectTCP' ::
    (IOE :> es, Concurrent :> es, Prim :> es) =>
    Bool -> Eff es (IORef Bool, MVar (), TChan Packet, TChan Packet)
connectTCP' doConnect = do
    aliveRef <- newIORef True
    tChanFromServer <- newTChanIO
    tChanToServer <- newTChanIO
    if doConnect
        then connectTCP_ aliveRef tChanFromServer tChanToServer
        else do
            doneMVar <- newMVar ()
            return (aliveRef, doneMVar, tChanFromServer, tChanToServer)

connectTCP_ ::
    (IOE :> es, Concurrent :> es, Prim :> es) =>
    IORef Bool ->
    TChan Packet ->
    TChan Packet ->
    Eff es (IORef Bool, MVar (), TChan Packet, TChan Packet)
connectTCP_ aliveRef tChanFromServer tChanToServer = do
    doneMVar <- newEmptyMVar
    void $ forkIO $ connect "localhost" "4202" $ \(socket, remoteAddr) -> do
        liftIO $ do
            putStrLn $ "TCP connection to " <> show remoteAddr <> " " <> show socket
            setSocketOption socket RecvTimeOut 500_000
        loop socket doneMVar
    return (aliveRef, doneMVar, tChanFromServer, tChanToServer)
  where
    loop socket' doneMVar' = do
        -- TODO: version of this loop that doesn't need threadDelay
        alive <- readIORef aliveRef
        if alive
            then do
                threadDelay 500_000
                sendPackets socket'
                mPacketIn <- liftIO $ recvPacket socket'
                case mPacketIn of
                    Just packet -> do
                        atomically $ writeTChan tChanFromServer packet
                    _ -> return ()
                loop socket' doneMVar'
            else do
                liftIO $ putStrLn "Sending ByePacket…"
                liftIO $ sendPacket socket' ByePacket
                putMVar doneMVar' ()
    sendPackets socket' = do
        mPacketOut <- atomically $ tryReadTChan tChanToServer
        forM_ mPacketOut $ \p -> do
            sendPacket socket' p
            sendPackets socket'
