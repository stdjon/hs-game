{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Audio (
    AudioE,
    AudioDeviceID (..),
    AudioSpec (..),
    AudioStream (..),
    AudioBuffer (..),
    runAudioE,
    makeAudioSpec,
    openDefaultAudioDevice,
    closeAudioDevice,
    pauseAudioDevice,
    resumeAudioDevice,
    createAudioStream,
    destroyAudioStream,
    bindAudioStream,
    unbindAudioStream,
    clearAudioStream,
    flushAudioStream,
    putAudioStreamBuffer,
    getAudioStreamAvailable,
    getAudioStreamQueued,
    setAudioStreamGain,
    getAudioStreamGain,
    setAudioStreamRate,
    getAudioStreamRate,
    loadWAV,
    freeBuffer,
) where

import SDL.Utils

import Data.Word (Word32, Word8)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (withCString)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek, poke)
import qualified SDL3.Sys.Audio as A
import SDL3.Sys.Stdinc

newtype AudioDeviceID = AudioDeviceID A.SDL_AudioDeviceID
newtype AudioSpec = AudioSpec A.SDL_AudioSpec
newtype AudioStream = AudioStream (Ptr A.SDL_AudioStream)

data AudioBuffer = AudioBuffer {
    abSpec :: AudioSpec,
    abData :: Ptr Word8,
    abLength :: Word32
}

pattern AUDIO_DEVICE_DEFAULT_PLAYBACK :: A.SDL_AudioDeviceID
pattern AUDIO_DEVICE_DEFAULT_PLAYBACK = 0xFFFFFFFF

--

data AudioE :: Effect where
    OpenDefaultAudioDevice :: AudioE m AudioDeviceID
    CloseAudioDevice :: AudioDeviceID -> AudioE m ()
    PauseAudioDevice :: AudioDeviceID -> AudioE m Bool
    ResumeAudioDevice :: AudioDeviceID -> AudioE m Bool
    CreateAudioStream ::
        Maybe AudioSpec -> Maybe AudioSpec -> AudioE m AudioStream
    DestroyAudioStream :: AudioStream -> AudioE m ()
    BindAudioStream :: AudioDeviceID -> AudioStream -> AudioE m Bool
    UnbindAudioStream :: AudioStream -> AudioE m ()
    ClearAudioStream :: AudioStream -> AudioE m Bool
    FlushAudioStream :: AudioStream -> AudioE m Bool
    PutAudioStreamBuffer :: AudioStream -> AudioBuffer -> AudioE m Bool
    GetAudioStreamAvailable :: AudioStream -> AudioE m Int
    GetAudioStreamQueued :: AudioStream -> AudioE m Int
    SetAudioStreamGain :: AudioStream -> Float -> AudioE m Bool
    GetAudioStreamGain :: AudioStream -> AudioE m Float
    SetAudioStreamRate :: AudioStream -> Float -> AudioE m Bool
    GetAudioStreamRate :: AudioStream -> AudioE m Float
    LoadWAV :: FilePath -> AudioE m (Maybe AudioBuffer)
    FreeBuffer :: AudioBuffer -> AudioE m ()

makeEffect ''AudioE

runAudioE :: (IOE :> es) => Eff (AudioE : es) a -> Eff es a
runAudioE = interpret $ \env -> \case
    OpenDefaultAudioDevice -> localSeqUnlift env $ const openDefaultAudioDevice'
    CloseAudioDevice i -> localSeqUnlift env $ const (closeAudioDevice' i)
    PauseAudioDevice i -> localSeqUnlift env $ const (pauseAudioDevice' i)
    ResumeAudioDevice i -> localSeqUnlift env $ const (resumeAudioDevice' i)
    CreateAudioStream s d -> localSeqUnlift env $ const (createAudioStream' s d)
    DestroyAudioStream s -> localSeqUnlift env $ const (destroyAudioStream' s)
    BindAudioStream i s -> localSeqUnlift env $ const (bindAudioStream' i s)
    UnbindAudioStream s -> localSeqUnlift env $ const (unbindAudioStream' s)
    ClearAudioStream s -> localSeqUnlift env $ const (clearAudioStream' s)
    FlushAudioStream s -> localSeqUnlift env $ const (flushAudioStream' s)
    PutAudioStreamBuffer s b -> localSeqUnlift env $ const (putAudioStreamBuffer' s b)
    GetAudioStreamAvailable s -> localSeqUnlift env $ const (getAudioStreamAvailable' s)
    GetAudioStreamQueued s -> localSeqUnlift env $ const (getAudioStreamQueued' s)
    SetAudioStreamGain s g -> localSeqUnlift env $ const (setAudioStreamGain' s g)
    GetAudioStreamGain s -> localSeqUnlift env $ const (getAudioStreamGain' s)
    SetAudioStreamRate s r -> localSeqUnlift env $ const (setAudioStreamRate' s r)
    GetAudioStreamRate s -> localSeqUnlift env $ const (getAudioStreamRate' s)
    LoadWAV p -> localSeqUnlift env $ const (loadWAV' p)
    FreeBuffer b -> localSeqUnlift env $ const (freeBuffer' b)

--

makeAudioSpec :: Int -> Int -> AudioSpec
makeAudioSpec channels freq =
    AudioSpec $
        A.SDL_AudioSpec A.SDL_AUDIO_S16LE (fromIntegral channels) (fromIntegral freq)

openDefaultAudioDevice' :: (IOE :> es) => Eff es AudioDeviceID
openDefaultAudioDevice' = liftIO $ do
    AudioDeviceID
        <$> A.openAudioDeviceSafe AUDIO_DEVICE_DEFAULT_PLAYBACK (ConstPtr nullPtr)

closeAudioDevice' :: (IOE :> es) => AudioDeviceID -> Eff es ()
closeAudioDevice' (AudioDeviceID dvid) = liftIO $ A.closeAudioDeviceSafe dvid

pauseAudioDevice' :: (IOE :> es) => AudioDeviceID -> Eff es Bool
pauseAudioDevice' (AudioDeviceID dvid) = liftIO $ A.pauseAudioDeviceSafe dvid

resumeAudioDevice' :: (IOE :> es) => AudioDeviceID -> Eff es Bool
resumeAudioDevice' (AudioDeviceID dvid) = liftIO $ A.resumeAudioDeviceSafe dvid

createAudioStream' ::
    (IOE :> es) => Maybe AudioSpec -> Maybe AudioSpec -> Eff es AudioStream
createAudioStream' s d = liftIO $ do
    allocaArray 2 $ \store -> do
        sptr <- maybeAudioSpecToNewPtr' s store
        dptr <- maybeAudioSpecToNewPtr' d $ offsetPtr store 1
        aptr <- A.createAudioStreamSafe (ConstPtr sptr) (ConstPtr dptr)
        return $ AudioStream aptr

destroyAudioStream' :: (IOE :> es) => AudioStream -> Eff es ()
destroyAudioStream' (AudioStream ptr) = liftIO $ A.destroyAudioStreamSafe ptr

bindAudioStream' :: (IOE :> es) => AudioDeviceID -> AudioStream -> Eff es Bool
bindAudioStream' (AudioDeviceID dvid) (AudioStream ptr) =
    liftIO $ A.bindAudioStreamSafe dvid ptr

unbindAudioStream' :: (IOE :> es) => AudioStream -> Eff es ()
unbindAudioStream' (AudioStream ptr) = liftIO $ A.unbindAudioStreamSafe ptr

clearAudioStream' :: (IOE :> es) => AudioStream -> Eff es Bool
clearAudioStream' (AudioStream ptr) = liftIO $ A.clearAudioStreamSafe ptr

flushAudioStream' :: (IOE :> es) => AudioStream -> Eff es Bool
flushAudioStream' (AudioStream ptr) = liftIO $ A.flushAudioStreamSafe ptr

putAudioStreamBuffer' ::
    (IOE :> es) => AudioStream -> AudioBuffer -> Eff es Bool
putAudioStreamBuffer' (AudioStream ptr) ab = liftIO $ do
    let voidPtr = ConstPtr $ castPtr $ abData ab
        len = abLength ab
    A.putAudioStreamDataSafe ptr voidPtr (fromIntegral len)

getAudioStreamAvailable' :: (IOE :> es) => AudioStream -> Eff es Int
getAudioStreamAvailable' (AudioStream ptr) = liftIO $ do
    fromIntegral <$> A.getAudioStreamAvailableSafe ptr

getAudioStreamQueued' :: (IOE :> es) => AudioStream -> Eff es Int
getAudioStreamQueued' (AudioStream ptr) = liftIO $ do
    fromIntegral <$> A.getAudioStreamQueuedSafe ptr

setAudioStreamGain' :: (IOE :> es) => AudioStream -> Float -> Eff es Bool
setAudioStreamGain' (AudioStream ptr) rate = liftIO $ A.setAudioStreamGainSafe ptr rate

getAudioStreamGain' :: (IOE :> es) => AudioStream -> Eff es Float
getAudioStreamGain' (AudioStream ptr) = liftIO $ A.getAudioStreamGainSafe ptr

setAudioStreamRate' :: (IOE :> es) => AudioStream -> Float -> Eff es Bool
setAudioStreamRate' (AudioStream ptr) rate =
    liftIO $ A.setAudioStreamFrequencyRatioSafe ptr rate

getAudioStreamRate' :: (IOE :> es) => AudioStream -> Eff es Float
getAudioStreamRate' (AudioStream ptr) = liftIO $ A.getAudioStreamFrequencyRatioSafe ptr

loadWAV' :: (IOE :> es) => FilePath -> Eff es (Maybe AudioBuffer)
loadWAV' path =
    liftIO $ withCString path $ \cstr -> do
        alloca $ \pspec -> do
            alloca $ \pbuf -> do
                alloca $ \plen -> do
                    ifM
                        (A.loadWAVSafe (ConstPtr cstr) pspec pbuf plen)
                        ( do
                            spec <- peek pspec
                            buf <- peek pbuf
                            len <- peek plen
                            return
                                $ Just
                                $ AudioBuffer {
                                    abSpec = AudioSpec spec,
                                    abData = buf.unwrap,
                                    abLength = len.unwrap
                                }
                        )
                        (return Nothing)

freeBuffer' :: (IOE :> es) => AudioBuffer -> Eff es ()
freeBuffer' ab = liftIO $ do
    let voidPtr = castPtr $ abData ab
    free voidPtr

--

maybeAudioSpecToNewPtr' ::
    Maybe AudioSpec -> Ptr A.SDL_AudioSpec -> IO (Ptr A.SDL_AudioSpec)
maybeAudioSpecToNewPtr' input store = case input of
    Just (AudioSpec spec) -> do
        poke store spec
        return store
    _ -> return nullPtr
