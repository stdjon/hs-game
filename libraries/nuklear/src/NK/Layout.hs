{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeOperators #-}

module NK.Layout where

import NK.Init
import qualified NK.NkLib ()
import qualified NK.Raw as Raw

import Data.Bits (Bits)
import Effectful
import Foreign.C.String (withCString, withCStringLen)
import Foreign.C.Types (CDouble (..), CFloat (..), CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (poke)
import Linear (V4 (..))

newtype NkLayoutFormat = NkLayoutFormat Int
    deriving (Eq)

pattern NK_STATIC :: NkLayoutFormat
pattern NK_STATIC = NkLayoutFormat 0
pattern NK_DYNAMIC :: NkLayoutFormat
pattern NK_DYNAMIC = NkLayoutFormat 1

newtype NkPanelFlags = NkPanelFlags Int
    deriving (Bits, Eq)

pattern NK_TEXT_ALIGN_LEFT :: NkTextAlign
pattern NK_TEXT_ALIGN_LEFT = NkTextAlign 0x01
pattern NK_TEXT_ALIGN_CENTERED :: NkTextAlign
pattern NK_TEXT_ALIGN_CENTERED = NkTextAlign 0x02
pattern NK_TEXT_ALIGN_RIGHT :: NkTextAlign
pattern NK_TEXT_ALIGN_RIGHT = NkTextAlign 0x04
pattern NK_TEXT_ALIGN_TOP :: NkTextAlign
pattern NK_TEXT_ALIGN_TOP = NkTextAlign 0x08
pattern NK_TEXT_ALIGN_MIDDLE :: NkTextAlign
pattern NK_TEXT_ALIGN_MIDDLE = NkTextAlign 0x10
pattern NK_TEXT_ALIGN_BOTTOM :: NkTextAlign
pattern NK_TEXT_ALIGN_BOTTOM = NkTextAlign 0x20
pattern NK_TEXT_LEFT :: NkTextAlign
pattern NK_TEXT_LEFT = NkTextAlign 0x11 -- NK_TEXT_ALIGN_MIDDLE|NK_TEXT_ALIGN_LEFT,
pattern NK_TEXT_CENTERED :: NkTextAlign
pattern NK_TEXT_CENTERED = NkTextAlign 0x12 -- NK_TEXT_ALIGN_MIDDLE|NK_TEXT_ALIGN_CENTERED,
pattern NK_TEXT_RIGHT :: NkTextAlign
pattern NK_TEXT_RIGHT = NkTextAlign 0x14 -- NK_TEXT_ALIGN_MIDDLE|NK_TEXT_ALIGN_RIGHT

newtype NkTextAlign = NkTextAlign Int
    deriving (Bits, Eq)

pattern NK_WINDOW_BORDER :: NkPanelFlags
pattern NK_WINDOW_BORDER = NkPanelFlags 1
pattern NK_WINDOW_MOVABLE :: NkPanelFlags
pattern NK_WINDOW_MOVABLE = NkPanelFlags 2
pattern NK_WINDOW_SCALABLE :: NkPanelFlags
pattern NK_WINDOW_SCALABLE = NkPanelFlags 4
pattern NK_WINDOW_CLOSABLE :: NkPanelFlags
pattern NK_WINDOW_CLOSABLE = NkPanelFlags 8
pattern NK_WINDOW_MINIMIZABLE :: NkPanelFlags
pattern NK_WINDOW_MINIMIZABLE = NkPanelFlags 16
pattern NK_WINDOW_NO_SCROLLBAR :: NkPanelFlags
pattern NK_WINDOW_NO_SCROLLBAR = NkPanelFlags 32
pattern NK_WINDOW_TITLE :: NkPanelFlags
pattern NK_WINDOW_TITLE = NkPanelFlags 64
pattern NK_WINDOW_SCROLL_AUTO_HIDE :: NkPanelFlags
pattern NK_WINDOW_SCROLL_AUTO_HIDE = NkPanelFlags 128
pattern NK_WINDOW_BACKGROUND :: NkPanelFlags
pattern NK_WINDOW_BACKGROUND = NkPanelFlags 256
pattern NK_WINDOW_SCALE_LEFT :: NkPanelFlags
pattern NK_WINDOW_SCALE_LEFT = NkPanelFlags 512
pattern NK_WINDOW_NO_INPUT :: NkPanelFlags
pattern NK_WINDOW_NO_INPUT = NkPanelFlags 1024

nkBegin' ::
    (IOE :> es) => NkContext -> String -> V4 Float -> NkPanelFlags -> Eff es Bool
nkBegin' (NkContext ptr _) title (V4 x y w h) (NkPanelFlags flags) =
    liftIO $ withCString title $ \cstr ->
        let nkRect = Raw.NkRect x y w h
        in alloca $ \prect -> do
            poke prect nkRect
            Raw.nkBegin ptr cstr prect (fromIntegral flags)

nkEnd' :: (IOE :> es) => NkContext -> Eff es ()
nkEnd' (NkContext ptr _) = liftIO $ Raw.nkEnd ptr

nkGroupBegin' ::
    (IOE :> es) => NkContext -> String -> NkPanelFlags -> Eff es Bool
nkGroupBegin' (NkContext ptr _) title (NkPanelFlags flags) =
    liftIO $ withCString title $ \cstr ->
        Raw.nkGroupBegin ptr cstr (fromIntegral flags)

nkGroupEnd' :: (IOE :> es) => NkContext -> Eff es ()
nkGroupEnd' (NkContext ptr _) = liftIO $ Raw.nkGroupEnd ptr

nkText' :: (IOE :> es) => NkContext -> String -> NkTextAlign -> Eff es ()
nkText' (NkContext ptr _) str (NkTextAlign align) =
    liftIO $ withCStringLen str $ \(cstr, len) ->
        Raw.nkText ptr cstr (fromIntegral len) (fromIntegral align)

nkTextWrap' :: (IOE :> es) => NkContext -> String -> Eff es ()
nkTextWrap' (NkContext ptr _) str =
    liftIO $ withCStringLen str $ \(cstr, len) ->
        Raw.nkTextWrap ptr cstr (fromIntegral len)

nkButtonText' :: (IOE :> es) => NkContext -> String -> Eff es Bool
nkButtonText' (NkContext ptr _) title =
    liftIO $ withCStringLen title $ \(cstr, len) ->
        Raw.nkButtonText ptr cstr (fromIntegral len)

nkPropertyI' ::
    (IOE :> es) =>
    NkContext -> String -> Int -> Int -> Int -> Int -> Float -> Eff es Int
nkPropertyI' (NkContext ptr _) name mn val mx step incPerPxl =
    liftIO $ withCString name $ \cstr -> do
        CInt i <-
            Raw.nkPropertyI
                ptr
                cstr
                (fromIntegral mn)
                (fromIntegral val)
                (fromIntegral mx)
                (fromIntegral step)
                (CFloat incPerPxl)
        return $ fromIntegral i

nkPropertyF' ::
    (IOE :> es) =>
    NkContext -> String -> Float -> Float -> Float -> Float -> Float -> Eff es Float
nkPropertyF' (NkContext ptr _) name mn val mx step incPerPxl =
    liftIO $ withCString name $ \cstr -> do
        CFloat f <-
            Raw.nkPropertyF
                ptr
                cstr
                (CFloat mn)
                (CFloat val)
                (CFloat mx)
                (CFloat step)
                (CFloat incPerPxl)
        return f

nkPropertyD' ::
    (IOE :> es) =>
    NkContext ->
    String ->
    Double ->
    Double ->
    Double ->
    Double ->
    Double ->
    Eff es Double
nkPropertyD' (NkContext ptr _) name mn val mx step incPerPxl =
    liftIO $ withCString name $ \cstr -> do
        CDouble d <-
            Raw.nkPropertyD
                ptr
                cstr
                (CDouble mn)
                (CDouble val)
                (CDouble mx)
                (CDouble step)
                (CDouble incPerPxl)
        return d

nkLayoutRowDynamic' :: (IOE :> es) => NkContext -> Float -> Int -> Eff es ()
nkLayoutRowDynamic' (NkContext ptr _) height cols =
    liftIO $
        Raw.nkLayoutRowDynamic
            ptr
            (CFloat height)
            (fromIntegral cols)

nkLayoutRowStatic' ::
    (IOE :> es) => NkContext -> Float -> Int -> Int -> Eff es ()
nkLayoutRowStatic' (NkContext ptr _) height itemWidth cols =
    liftIO $
        Raw.nkLayoutRowStatic
            ptr
            (CFloat height)
            (fromIntegral itemWidth)
            (fromIntegral cols)

nkLayoutRowBegin' ::
    (IOE :> es) => NkContext -> NkLayoutFormat -> Float -> Int -> Eff es ()
nkLayoutRowBegin' (NkContext ptr _) (NkLayoutFormat fmt) height cols =
    liftIO $
        Raw.nkLayoutRowBegin ptr (fromIntegral fmt) (CFloat height) (fromIntegral cols)

nkLayoutRowPush' :: (IOE :> es) => NkContext -> Float -> Eff es ()
nkLayoutRowPush' (NkContext ptr _) value =
    liftIO $ Raw.nkLayoutRowPush ptr (CFloat value)

nkLayoutRowEnd' :: (IOE :> es) => NkContext -> Eff es ()
nkLayoutRowEnd' (NkContext ptr _) = liftIO $ Raw.nkLayoutRowEnd ptr
