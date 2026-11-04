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

module SDL.Video (
    VideoE,
    Window (..),
    DisplayMode (..),
    runVideoE,
    getCurrentDisplayMode,
    createWindow_,
    createWindowAndRenderer,
    destroyWindow,
    getWindowDisplayScale,
    getWindowSize,
    getWindowSizeInPixels,
    getWindowFlags,
    pattern SDL_WINDOW_INPUT_FOCUS,
) where

import SDL.Render (Renderer (..))
import SDL.Utils

import Data.Bits ((.|.))
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (withCString)
import Foreign.C.Types (CFloat (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import SDL3.Sys.Bindgen.Video (SDL_WindowFlags (..))
import qualified SDL3.Sys.Render as R
import qualified SDL3.Sys.Video as V

newtype Window = Window (Ptr V.SDL_Window)

data DisplayMode = DisplayMode {
    dmWidth :: Int,
    dmHeight :: Int,
    dmPixelDensity :: Float,
    dmRefreshRate :: Float
}
    deriving (Eq, Show)

--

data VideoE :: Effect where
    GetCurrentDisplayMode :: VideoE m (Maybe DisplayMode)
    CreateWindow_ :: String -> VideoE m Window
    CreateWindowAndRenderer ::
        String -> Int -> Int -> Bool -> VideoE m (Maybe (Window, Renderer))
    DestroyWindow :: Window -> VideoE m ()
    GetWindowDisplayScale :: Window -> VideoE m Float
    GetWindowSize :: Window -> VideoE m (Maybe (Int, Int))
    GetWindowSizeInPixels :: Window -> VideoE m (Maybe (Int, Int))
    GetWindowFlags :: Window -> VideoE m SDL_WindowFlags

makeEffect ''VideoE

runVideoE :: (IOE :> es) => Eff (VideoE : es) a -> Eff es a
runVideoE = interpret $ \env -> \case
    GetCurrentDisplayMode -> localSeqUnlift env $ const getCurrentDisplayMode'
    CreateWindow_ s -> localSeqUnlift env $ const (createWindow_' s)
    CreateWindowAndRenderer s w h f -> localSeqUnlift env $ const (createWindowAndRenderer' s w h f)
    DestroyWindow w -> localSeqUnlift env $ const (destroyWindow' w)
    GetWindowDisplayScale w -> localSeqUnlift env $ const (getWindowDisplayScale' w)
    GetWindowSize w -> localSeqUnlift env $ const (getWindowSize' w)
    GetWindowSizeInPixels w -> localSeqUnlift env $ const (getWindowSizeInPixels' w)
    GetWindowFlags w -> localSeqUnlift env $ const (getWindowFlags' w)

--

pattern SDL_WINDOW_INPUT_FOCUS :: SDL_WindowFlags
pattern SDL_WINDOW_INPUT_FOCUS = V.SDL_WINDOW_INPUT_FOCUS

getCurrentDisplayMode' :: (IOE :> es) => Eff es (Maybe DisplayMode)
getCurrentDisplayMode' = liftIO $ do
    dId <- V.getPrimaryDisplaySafe
    ConstPtr ptr <- V.getCurrentDisplayModeSafe dId
    if ptr /= nullPtr
        then do
            cw <- peek ptr.w
            ch <- peek ptr.h
            cpd <- peek ptr.pixel_density
            crr <- peek ptr.refresh_rate
            let w = fromIntegral cw
                h = fromIntegral ch
                (CFloat pd) = cpd
                (CFloat rr) = crr
            return
                $ Just
                $ DisplayMode {
                    dmWidth = w,
                    dmHeight = h,
                    dmPixelDensity = pd,
                    dmRefreshRate = rr
                }
        else return Nothing

createWindow_' :: (IOE :> es) => String -> Eff es Window
createWindow_' title = liftIO $ withCString title $ \cstr -> do
    Window <$> V.createWindowSafe (ConstPtr cstr) 640 480 V.SDL_WINDOW_RESIZABLE

createWindowAndRenderer' ::
    (IOE :> es) => String -> Int -> Int -> Bool -> Eff es (Maybe (Window, Renderer))
createWindowAndRenderer' title w h full = liftIO $ do
    alloca $ \wpptr ->
        alloca $ \rpptr ->
            withCString title $ \cstr -> do
                let flags =
                        if full
                            then V.SDL_WINDOW_FULLSCREEN
                            else SDL_WindowFlags 0
                ifM
                    ( R.createWindowAndRendererSafe
                        (ConstPtr cstr)
                        (fromIntegral w)
                        (fromIntegral h)
                        (flags .|. V.SDL_WINDOW_RESIZABLE)
                        wpptr
                        rpptr
                    )
                    ( do
                        wptr <- peek wpptr
                        rptr <- peek rpptr
                        return $ Just (Window wptr, Renderer rptr)
                    )
                    (return Nothing)

destroyWindow' :: (IOE :> es) => Window -> Eff es ()
destroyWindow' (Window ptr) = liftIO $ V.destroyWindowSafe ptr

getWindowDisplayScale' :: (IOE :> es) => Window -> Eff es Float
getWindowDisplayScale' (Window ptr) = liftIO $ V.getWindowDisplayScaleSafe ptr

getWindowSize' :: (IOE :> es) => Window -> Eff es (Maybe (Int, Int))
getWindowSize' (Window ptr) = liftIO $ do
    allocaArray 2 $ \px -> do
        let py = offsetPtr px 1
        ifM
            (V.getWindowSizeSafe ptr px py)
            ( do
                x <- peek px
                y <- peek py
                return $ Just (fromIntegral x, fromIntegral y)
            )
            (return Nothing)

getWindowSizeInPixels' :: (IOE :> es) => Window -> Eff es (Maybe (Int, Int))
getWindowSizeInPixels' (Window ptr) = liftIO $ do
    allocaArray 2 $ \px -> do
        let py = offsetPtr px 1
        ifM
            (V.getWindowSizeInPixelsSafe ptr px py)
            ( do
                x <- peek px
                y <- peek py
                return $ Just (fromIntegral x, fromIntegral y)
            )
            (return Nothing)

getWindowFlags' :: (IOE :> es) => Window -> Eff es SDL_WindowFlags
getWindowFlags' (Window ptr) = liftIO $ V.getWindowFlagsSafe ptr
