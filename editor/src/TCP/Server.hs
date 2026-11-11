module TCP.Server where

import TCP.Packet

import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Concurrent.STM (TChan, atomically, tryReadTChan, writeTChan)
import Control.Monad (forM_, void)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Network.Simple.TCP

serveTCP :: (MonadIO m) => TChan Packet -> TChan Packet -> m ThreadId
serveTCP tChanFromClient tChanToClient = liftIO $ do
    forkIO $ serve (Host "localhost") "4202" $ \(socket, remoteAddr) -> do
        putStrLn $ "TCP connection from " <> show remoteAddr <> " " <> show socket
        sendPacket socket $ PingPacket 0
        void $ loop socket
  where
    loop socket' = do
        -- TODO: version of this loop that doesn't need threadDelays
        threadDelay 500000
        sendPackets socket'
        threadDelay 500000
        mPacketIn <- recvPacket socket'
        case mPacketIn of
            Just ByePacket -> do
                putStrLn "Received ByePacket"
                return ()
            Just packet -> do
                atomically $ writeTChan tChanFromClient packet
                loop socket'
            _ -> return ()
    sendPackets socket' = do
        mPacketOut <- atomically $ tryReadTChan tChanToClient
        forM_ mPacketOut $ \p -> do
            sendPacket socket' p
            sendPackets socket'
