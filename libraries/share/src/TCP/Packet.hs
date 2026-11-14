{-# LANGUAGE PatternSynonyms #-}

module TCP.Packet where

import Control.Concurrent (yield)
import Control.Exception (bracket)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.Binary.Get as G
import qualified Data.Binary.Put as P
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Word (Word32)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (plusPtr)
import Network.Simple.TCP
import Network.Socket (recvBufNoWait)

--

data Packet
    = ByePacket
    | PingPacket Word32
    | PongPacket Word32
    | SetValuePacket Word32
    deriving (Eq, Show)

--

pattern PACKET_HEADER :: String
pattern PACKET_HEADER = "PCKT"

pattern BYE_HEADER :: String
pattern BYE_HEADER = "bye!"

pattern PING_HEADER :: String
pattern PING_HEADER = "ping"

pattern PONG_HEADER :: String
pattern PONG_HEADER = "pong"

pattern SET_VALUE_HEADER :: String
pattern SET_VALUE_HEADER = "setv"

packetHeaderBS :: ByteString
packetHeaderBS = C.pack PACKET_HEADER

--

myRecv :: (MonadIO m) => Socket -> Int -> m (Maybe ByteString)
myRecv socket len = liftIO $ do
    bracket (mallocBytes len) free $
        \bytes -> recvBytes bytes len bytes
  where
    recvBytes bytes readLen ptr = do
        len' <- recvBufNoWait socket ptr readLen
        if len' < readLen
            then case len' of
                -2 -> return Nothing
                -1 -> do
                    yield
                    recvBytes bytes readLen ptr
                _ -> do
                    let newLen = readLen - len'
                        ptr' = ptr `plusPtr` len'
                    recvBytes bytes newLen ptr'
            else do
                Just . B.pack <$> peekArray len bytes

recvPacketData :: (MonadIO m) => Socket -> m (Maybe ByteString)
recvPacketData socket =
    myRecv socket 4
        >>= maybe
            (return Nothing)
            ( \packetHdr ->
                if packetHdr == packetHeaderBS
                    then
                        myRecv socket 4
                            >>= maybe
                                (return Nothing)
                                ( \lenBS -> do
                                    len <- byteStringToWord32 lenBS
                                    myRecv socket $ fromIntegral len
                                )
                    else return Nothing
            )

recvPacket :: (MonadIO m) => Socket -> m (Maybe Packet)
recvPacket s = do
    recvPacketData s
        >>= maybe
            (return Nothing)
            ( \bs ->
                if B.length bs >= 4
                    then do
                        let (hdr, bdy) = B.splitAt 4 bs
                        case C.unpack hdr of
                            BYE_HEADER -> recvByePacket_
                            PING_HEADER -> recvPingPacket_ bdy
                            PONG_HEADER -> recvPongPacket_ bdy
                            SET_VALUE_HEADER -> recvSetValuePacket_ bdy
                            _ -> return Nothing
                    else return Nothing
            )

--

sendPacketData :: (MonadIO m) => Socket -> m ByteString -> m ()
sendPacketData socket ioBS = do
    bs <- ioBS
    let len = fromIntegral $ B.length bs
    lenBS <- word32ToByteString len
    let packBS = packetHeaderBS <> lenBS <> bs
    send socket packBS

sendPacket :: (MonadIO m) => Socket -> Packet -> m ()
sendPacket s p =
    sendPacketData s $ case p of
        ByePacket -> sendByePacket_
        PingPacket n -> sendPingPacket_ n
        PongPacket n -> sendPongPacket_ n
        SetValuePacket n -> sendSetValuePacket_ n

--

byteStringToWord32 :: (MonadIO m) => ByteString -> m Word32
byteStringToWord32 =
    return . G.runGet G.getWord32be . B.fromStrict

word32ToByteString :: (MonadIO m) => Word32 -> m ByteString
word32ToByteString =
    return . B.toStrict . P.runPut . P.putWord32be

--

recvByePacket_ :: (MonadIO m) => m (Maybe Packet)
recvByePacket_ = return $ Just ByePacket

sendByePacket_ :: (MonadIO m) => m ByteString
sendByePacket_ = return $ C.pack BYE_HEADER

recvPingPacket_ :: (MonadIO m) => ByteString -> m (Maybe Packet)
recvPingPacket_ body =
    Just . PingPacket <$> byteStringToWord32 body

sendPingPacket_ :: (MonadIO m) => Word32 -> m ByteString
sendPingPacket_ n =
    (C.pack PING_HEADER <>) <$> word32ToByteString n

recvPongPacket_ :: (MonadIO m) => ByteString -> m (Maybe Packet)
recvPongPacket_ body =
    Just . PongPacket <$> byteStringToWord32 body

sendPongPacket_ :: (MonadIO m) => Word32 -> m ByteString
sendPongPacket_ n =
    (C.pack PONG_HEADER <>) <$> word32ToByteString n

recvSetValuePacket_ :: (MonadIO m) => ByteString -> m (Maybe Packet)
recvSetValuePacket_ body =
    Just . SetValuePacket <$> byteStringToWord32 body

sendSetValuePacket_ :: (MonadIO m) => Word32 -> m ByteString
sendSetValuePacket_ n =
    (C.pack SET_VALUE_HEADER <>) <$> word32ToByteString n
