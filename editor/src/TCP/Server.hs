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
        mPacketOut <- atomically $ tryReadTChan tChanToClient
        forM_ mPacketOut (sendPacket socket')
        mPacketIn <- recvPacket socket' -- FIXME: see below
        case mPacketIn of
            Just ByePacket -> return ()
            Just packet -> do
                atomically $ writeTChan tChanFromClient packet
                -- FIXME: 1 second delay is needed here to prevent recvPacket
                --   above from blocking.
                threadDelay 1000000
                loop socket'
            _ -> return ()
