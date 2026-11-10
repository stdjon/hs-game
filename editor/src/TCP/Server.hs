module TCP.Server where

import TCP.Packet

import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.IORef (newIORef, readIORef, writeIORef)
import Network.Simple.TCP

serveTCP :: (MonadIO m) => m ThreadId
serveTCP = liftIO $ forkIO $ serve (Host "localhost") "4202" $ \(socket, remoteAddr) -> do
    putStrLn $ "TCP connection from " <> show remoteAddr <> " " <> show socket
    nRef <- newIORef 0
    sendPingPacket socket nRef
    void $ loop socket nRef
  where
    loop socket' nRef' = do
        mPacket <- recvPacket socket'
        case mPacket of
            Just ByePacket -> return ()
            Just packet@(PongPacket n') -> do
                putStrLn $ "Server got " <> show packet
                writeIORef nRef' n'
                threadDelay 1000000
                sendPingPacket socket' nRef'
                loop socket' nRef'
            _ -> return ()

    sendPingPacket socket' nRef' = do
        n <- readIORef nRef'
        sendPacket socket' $ PingPacket n
