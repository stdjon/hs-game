{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Font where

import qualified SDL.Raw.Font as Raw
import SDL.Utils
import SDL.Video

import Data.Word (Word8)
import Effectful
import Effectful.Dispatch.Dynamic
import Foreign.C.String (CString, withCString, withCStringLen)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Linear (V4 (..))
import UnliftIO.Exception (bracket_)

newtype Font = Font (Ptr Raw.SDL_Font)

--

data FontE :: Effect where
    OpenFont :: FilePath -> Int -> FontE m Font
    CloseFont :: Font -> FontE m ()
    GetStringSize :: Font -> String -> FontE m (Maybe (Int, Int))
    GetCStringSize :: Font -> CString -> Int -> FontE m (Maybe (Int, Int))
    RenderTextBlended :: Font -> String -> V4 Word8 -> FontE m Surface

type instance DispatchOf FontE = Dynamic

openFont :: (FontE :> es) => FilePath -> Int -> Eff es Font
openFont f i = send $ OpenFont f i

closeFont :: (FontE :> es) => Font -> Eff es ()
closeFont f = send $ CloseFont f

getStringSize :: (FontE :> es) => Font -> String -> Eff es (Maybe (Int, Int))
getStringSize f s = send $ GetStringSize f s

getCStringSize ::
    (FontE :> es) => Font -> CString -> Int -> Eff es (Maybe (Int, Int))
getCStringSize f s i = send $ GetCStringSize f s i

renderTextBlended ::
    (FontE :> es) => Font -> String -> V4 Word8 -> Eff es Surface
renderTextBlended f s c = send $ RenderTextBlended f s c

runFontE :: (IOE :> es) => Eff (FontE : es) a -> Eff es a
runFontE = interpret $ \env -> \case
    OpenFont f i -> localSeqUnlift env $ const (openFont' f i)
    CloseFont f -> localSeqUnlift env $ const (closeFont' f)
    GetStringSize f s -> localSeqUnlift env $ const (getStringSize' f s)
    GetCStringSize f s i -> localSeqUnlift env $ const (getCStringSize' f s i)
    RenderTextBlended f s c -> localSeqUnlift env $ const (renderTextBlended' f s c)

--

initFont :: (MonadIO m) => m Bool
initFont = liftIO Raw.initFont

quitFont :: (MonadIO m) => m ()
quitFont = liftIO Raw.quitFont

withFont_ :: (MonadUnliftIO m) => m a -> m a
withFont_ = bracket_ initFont quitFont

wasInitFont :: (MonadIO m) => m Int
wasInitFont = liftIO $ do fromIntegral <$> Raw.wasInitFont

openFont' :: (IOE :> es) => FilePath -> Int -> Eff es Font
openFont' path size =
    liftIO $ withCString path $ \cstr -> do
        Font <$> Raw.openFont cstr (fromIntegral size)

closeFont' :: (IOE :> es) => Font -> Eff es ()
closeFont' (Font ptr) = liftIO $ Raw.closeFont ptr

getStringSize' :: (IOE :> es) => Font -> String -> Eff es (Maybe (Int, Int))
getStringSize' (Font ptr) text = liftIO $ do
    withCStringLen text $ \(cstr, len) -> do
        allocaArray 2 $ \px -> do
            let py = offsetPtr px 1
            ifM
                (Raw.getStringSize ptr cstr (fromIntegral len) px py)
                ( do
                    x <- peek px
                    y <- peek py
                    return $ Just (fromIntegral x, fromIntegral y)
                )
                (return Nothing)

getCStringSize' ::
    (IOE :> es) => Font -> CString -> Int -> Eff es (Maybe (Int, Int))
getCStringSize' (Font ptr) cstr len = liftIO $ do
    allocaArray 2 $ \px -> do
        let py = offsetPtr px 1
        ifM
            (Raw.getStringSize ptr cstr (fromIntegral len) px py)
            ( do
                x <- peek px
                y <- peek py
                return $ Just (fromIntegral x, fromIntegral y)
            )
            (return Nothing)

renderTextBlended' ::
    (IOE :> es) => Font -> String -> V4 Word8 -> Eff es Surface
renderTextBlended' (Font ptr) text v4u8 = liftIO $ do
    let color = v4word8ToColor v4u8
    withCStringLen text $ \(cstr, len) -> do
        with color $ \pcol -> do
            Surface <$> Raw.renderTextBlended ptr cstr (fromIntegral len) pcol
