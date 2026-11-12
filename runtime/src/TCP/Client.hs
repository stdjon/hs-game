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

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, newMVar, putMVar)
import Control.Concurrent.STM (
    TChan,
    atomically,
    newTChan,
    tryReadTChan,
    writeTChan,
 )
import Control.Monad (forM_, void)
import Data.IORef
import Effectful
import Effectful.Dispatch.Dynamic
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
    (IOE :> es) => Eff (ConnectTCPE : es) a -> Eff es a
runConnectTCPE = interpret $ \env -> \case
    ConnectTCP b -> localSeqUnlift env $ const (connectTCP' b)

--

connectTCP' ::
    (IOE :> es) => Bool -> Eff es (IORef Bool, MVar (), TChan Packet, TChan Packet)
connectTCP' doConnect = do
    aliveRef <- liftIO $ newIORef True
    tChanFromServer <- liftIO $ atomically newTChan
    tChanToServer <- liftIO $ atomically newTChan
    if doConnect
        then connectTCP_ aliveRef tChanFromServer tChanToServer
        else do
            doneMVar <- liftIO $ newMVar ()
            return (aliveRef, doneMVar, tChanFromServer, tChanToServer)

connectTCP_ ::
    (IOE :> es) =>
    IORef Bool ->
    TChan Packet ->
    TChan Packet ->
    Eff es (IORef Bool, MVar (), TChan Packet, TChan Packet)
connectTCP_ aliveRef tChanFromServer tChanToServer = do
    doneMVar <- liftIO newEmptyMVar
    void $ liftIO $ forkIO $ connect "localhost" "4202" $ \(socket, remoteAddr) -> do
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
                mPacketIn <- recvPacket socket'
                case mPacketIn of
                    Just packet -> do
                        atomically $ writeTChan tChanFromServer packet
                    _ -> return ()
                loop socket' doneMVar'
            else do
                putStrLn "Sending ByePacket…"
                sendPacket socket' ByePacket
                putMVar doneMVar' ()
    sendPackets socket' = do
        mPacketOut <- atomically $ tryReadTChan tChanToServer
        forM_ mPacketOut $ \p -> do
            sendPacket socket' p
            sendPackets socket'
