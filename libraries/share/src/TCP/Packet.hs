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
                                    let len = byteStringToWord32 lenBS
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
                        return $ case C.unpack hdr of
                            BYE_HEADER -> recvByePacket_
                            PING_HEADER -> recvPingPacket_ bdy
                            PONG_HEADER -> recvPongPacket_ bdy
                            SET_VALUE_HEADER -> recvSetValuePacket_ bdy
                            _ -> Nothing
                    else return Nothing
            )

--

sendPacketData :: (MonadIO m) => Socket -> ByteString -> m ()
sendPacketData socket bs = do
    let len = fromIntegral $ B.length bs
    let lenBS = word32ToByteString len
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

byteStringToWord32 :: ByteString -> Word32
byteStringToWord32 = G.runGet G.getWord32be . B.fromStrict

word32ToByteString :: Word32 -> ByteString
word32ToByteString = B.toStrict . P.runPut . P.putWord32be

--

recvByePacket_ :: Maybe Packet
recvByePacket_ = Just ByePacket

sendByePacket_ :: ByteString
sendByePacket_ = C.pack BYE_HEADER

recvPingPacket_ :: ByteString -> Maybe Packet
recvPingPacket_ = Just . PingPacket . byteStringToWord32

sendPingPacket_ :: Word32 -> ByteString
sendPingPacket_ = (C.pack PING_HEADER <>) . word32ToByteString

recvPongPacket_ :: ByteString -> Maybe Packet
recvPongPacket_ = Just . PongPacket . byteStringToWord32

sendPongPacket_ :: Word32 -> ByteString
sendPongPacket_ = (C.pack PONG_HEADER <>) . word32ToByteString

recvSetValuePacket_ :: ByteString -> Maybe Packet
recvSetValuePacket_ = Just . SetValuePacket . byteStringToWord32

sendSetValuePacket_ :: Word32 -> ByteString
sendSetValuePacket_ = (C.pack SET_VALUE_HEADER <>) . word32ToByteString
