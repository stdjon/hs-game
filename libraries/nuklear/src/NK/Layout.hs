{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PatternSynonyms #-}

module NK.Layout where

import NK.Init
import qualified NK.NkLib ()
import qualified NK.Raw as Raw

import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Bits (Bits)
import Foreign.C.String (withCString, withCStringLen)
import Foreign.C.Types (CFloat (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Storable (poke)
import Linear (V4 (..))

newtype PanelFlags = PanelFlags Int
    deriving (Bits, Eq)

pattern NK_WINDOW_BORDER :: PanelFlags
pattern NK_WINDOW_BORDER = PanelFlags 1
pattern NK_WINDOW_MOVABLE :: PanelFlags
pattern NK_WINDOW_MOVABLE = PanelFlags 2
pattern NK_WINDOW_SCALABLE :: PanelFlags
pattern NK_WINDOW_SCALABLE = PanelFlags 4
pattern NK_WINDOW_CLOSABLE :: PanelFlags
pattern NK_WINDOW_CLOSABLE = PanelFlags 8
pattern NK_WINDOW_MINIMIZABLE :: PanelFlags
pattern NK_WINDOW_MINIMIZABLE = PanelFlags 16
pattern NK_WINDOW_NO_SCROLLBAR :: PanelFlags
pattern NK_WINDOW_NO_SCROLLBAR = PanelFlags 32
pattern NK_WINDOW_TITLE :: PanelFlags
pattern NK_WINDOW_TITLE = PanelFlags 64
pattern NK_WINDOW_SCROLL_AUTO_HIDE :: PanelFlags
pattern NK_WINDOW_SCROLL_AUTO_HIDE = PanelFlags 128
pattern NK_WINDOW_BACKGROUND :: PanelFlags
pattern NK_WINDOW_BACKGROUND = PanelFlags 256
pattern NK_WINDOW_SCALE_LEFT :: PanelFlags
pattern NK_WINDOW_SCALE_LEFT = PanelFlags 512
pattern NK_WINDOW_NO_INPUT :: PanelFlags
pattern NK_WINDOW_NO_INPUT = PanelFlags 1024

nkBegin ::
    (MonadIO m) => NkContext -> String -> V4 Float -> PanelFlags -> m Bool
nkBegin (NkContext ptr _) title (V4 x y w h) (PanelFlags flags) =
    liftIO $ withCString title $ \cstr ->
        let nkRect = Raw.NkRect x y w h
        in alloca $ \prect -> do
            poke prect nkRect
            Raw.nkBegin ptr cstr prect (fromIntegral flags)

nkEnd :: (MonadIO m) => NkContext -> m ()
nkEnd (NkContext ptr _) = liftIO $ Raw.nkEnd ptr

nkButtonText :: (MonadIO m) => NkContext -> String -> m Bool
nkButtonText (NkContext ptr _) title =
    liftIO $ withCStringLen title $ \(cstr, len) ->
        Raw.nkButtonText ptr cstr (fromIntegral len)

nkTextWrap :: (MonadIO m) => NkContext -> String -> m ()
nkTextWrap (NkContext ptr _) str =
    liftIO $ withCStringLen str $ \(cstr, len) ->
        Raw.nkTextWrap ptr cstr (fromIntegral len)

nkLayoutRowDynamic :: (MonadIO m) => NkContext -> Float -> Int -> m ()
nkLayoutRowDynamic (NkContext ptr _) height cols =
    liftIO $
        Raw.nkLayoutRowDynamic
            ptr
            (CFloat height)
            (fromIntegral cols)

nkLayoutRowStatic :: (MonadIO m) => NkContext -> Float -> Int -> Int -> m ()
nkLayoutRowStatic (NkContext ptr _) height itemWidth cols =
    liftIO $
        Raw.nkLayoutRowStatic
            ptr
            (CFloat height)
            (fromIntegral itemWidth)
            (fromIntegral cols)
