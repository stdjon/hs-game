{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Font (
    FontE,
    Font,
    runFontE,
    initFont,
    quitFont,
    withFont,
    withFont_,
    wasInitFont,
    openFont,
    closeFont,
    getStringSize,
    getCStringSize,
    renderTextSolid,
    renderTextShaded,
    renderTextBlended,
) where

import qualified SDL.Raw.Font as Raw
import SDL.Render
import SDL.Utils

import Control.Monad (when)
import Data.Word (Word8)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.Exception
import Foreign.C.String (CString, withCString, withCStringLen)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Linear (V4 (..))

newtype Font = Font (Ptr Raw.SDL_Font)

--

data FontE :: Effect where
    InitFont :: FontE m Bool
    QuitFont :: FontE m ()
    WithFont :: (Bool -> m a) -> FontE m a
    WithFont_ :: m a -> FontE m a
    WasInitFont :: FontE m Int
    OpenFont :: FilePath -> Int -> FontE m Font
    CloseFont :: Font -> FontE m ()
    GetStringSize :: Font -> String -> FontE m (Maybe (Int, Int))
    GetCStringSize :: Font -> CString -> Int -> FontE m (Maybe (Int, Int))
    RenderTextSolid :: Font -> String -> V4 Word8 -> FontE m Surface
    RenderTextShaded :: Font -> String -> V4 Word8 -> V4 Word8 -> FontE m Surface
    RenderTextBlended :: Font -> String -> V4 Word8 -> FontE m Surface

type instance DispatchOf FontE = Dynamic

initFont :: (FontE :> es) => Eff es Bool
initFont = send InitFont

quitFont :: (FontE :> es) => Eff es ()
quitFont = send QuitFont

withFont :: (FontE :> es) => (Bool -> Eff es a) -> Eff es a
withFont x = send $ WithFont x

withFont_ :: (FontE :> es) => Eff es a -> Eff es a
withFont_ x = send $ WithFont_ x

wasInitFont :: (FontE :> es) => Eff es Int
wasInitFont = send WasInitFont

openFont :: (FontE :> es) => FilePath -> Int -> Eff es Font
openFont f i = send $ OpenFont f i

closeFont :: (FontE :> es) => Font -> Eff es ()
closeFont f = send $ CloseFont f

getStringSize :: (FontE :> es) => Font -> String -> Eff es (Maybe (Int, Int))
getStringSize f s = send $ GetStringSize f s

getCStringSize ::
    (FontE :> es) => Font -> CString -> Int -> Eff es (Maybe (Int, Int))
getCStringSize f s i = send $ GetCStringSize f s i

renderTextSolid ::
    (FontE :> es) => Font -> String -> V4 Word8 -> Eff es Surface
renderTextSolid f s c = send $ RenderTextSolid f s c

renderTextShaded ::
    (FontE :> es) => Font -> String -> V4 Word8 -> V4 Word8 -> Eff es Surface
renderTextShaded f s c d = send $ RenderTextShaded f s c d

renderTextBlended ::
    (FontE :> es) => Font -> String -> V4 Word8 -> Eff es Surface
renderTextBlended f s c = send $ RenderTextBlended f s c

runFontE :: (IOE :> es) => Eff (FontE : es) a -> Eff es a
runFontE = interpret $ \env -> \case
    InitFont -> localSeqUnlift env $ const initFont'
    QuitFont -> localSeqUnlift env $ const quitFont'
    WithFont x -> localSeqUnlift env $ \u -> withFont' (u . x)
    WithFont_ x -> localSeqUnlift env $ \u -> withFont_' (u x)
    WasInitFont -> localSeqUnlift env $ const wasInitFont'
    OpenFont f i -> localSeqUnlift env $ const (openFont' f i)
    CloseFont f -> localSeqUnlift env $ const (closeFont' f)
    GetStringSize f s -> localSeqUnlift env $ const (getStringSize' f s)
    GetCStringSize f s i -> localSeqUnlift env $ const (getCStringSize' f s i)
    RenderTextSolid f s c -> localSeqUnlift env $ const (renderTextSolid' f s c)
    RenderTextShaded f s c d -> localSeqUnlift env $ const (renderTextShaded' f s c d)
    RenderTextBlended f s c -> localSeqUnlift env $ const (renderTextBlended' f s c)

--

initFont' :: (IOE :> es) => Eff es Bool
initFont' = liftIO Raw.initFont

quitFont' :: (IOE :> es) => Eff es ()
quitFont' = liftIO Raw.quitFont

withFont' :: (IOE :> es) => (Bool -> Eff es a) -> Eff es a
withFont' = bracket initFont' (`when` quitFont')

withFont_' :: (IOE :> es) => Eff es a -> Eff es a
withFont_' = bracket_ initFont' quitFont'

wasInitFont' :: (IOE :> es) => Eff es Int
wasInitFont' = liftIO $ do fromIntegral <$> Raw.wasInitFont

openFont' :: (IOE :> es) => FilePath -> Int -> Eff es Font
openFont' path size =
    liftIO $ withCString path $ \cstr -> do
        Font <$> Raw.openFont cstr (fromIntegral size)

closeFont' :: (IOE :> es) => Font -> Eff es ()
closeFont' (Font ptr) = liftIO $ Raw.closeFont ptr

getStringSize' :: (IOE :> es) => Font -> String -> Eff es (Maybe (Int, Int))
getStringSize' (Font ptr) text = liftIO $ do
    withCStringLen text $ \(cstr, len) -> do
        getCStringSize_ ptr cstr len

getCStringSize' ::
    (IOE :> es) => Font -> CString -> Int -> Eff es (Maybe (Int, Int))
getCStringSize' (Font ptr) cstr len = liftIO $ getCStringSize_ ptr cstr len

renderTextSolid' ::
    (IOE :> es) => Font -> String -> V4 Word8 -> Eff es Surface
renderTextSolid' (Font ptr) text v4u8 = liftIO $ do
    let color = v4word8ToColor v4u8
    withCStringLen text $ \(cstr, len) ->
        with color $ fmap Surface . Raw.renderTextSolid ptr cstr (fromIntegral len)

renderTextShaded' ::
    (IOE :> es) => Font -> String -> V4 Word8 -> V4 Word8 -> Eff es Surface
renderTextShaded' (Font ptr) text v4u81 v4u82 = liftIO $ do
    let color1 = v4word8ToColor v4u81
        color2 = v4word8ToColor v4u82
    withCStringLen text $ \(cstr, len) ->
        with color1 $ \pcol ->
            with color2 $
                fmap Surface . Raw.renderTextShaded ptr cstr (fromIntegral len) pcol

renderTextBlended' ::
    (IOE :> es) => Font -> String -> V4 Word8 -> Eff es Surface
renderTextBlended' (Font ptr) text v4u8 = liftIO $ do
    let color = v4word8ToColor v4u8
    withCStringLen text $ \(cstr, len) ->
        with color $ fmap Surface . Raw.renderTextSolid ptr cstr (fromIntegral len)

--

getCStringSize_ ::
    Ptr Raw.SDL_Font -> CString -> Int -> IO (Maybe (Int, Int))
getCStringSize_ ptr cstr len = do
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
