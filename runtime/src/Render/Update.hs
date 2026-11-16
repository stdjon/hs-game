{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Render.Update where

import NK
import Runtime.AppState
import SDL.Font
import SDL.Render
import SDL.Video

import Control.Monad (void)
import Data.Bits ((.&.), (.>>.))
import Effectful
import Effectful.State.Static.Shared (State, gets, modify)
import Linear (V2 (..), V4 (..))

windowWH :: (State AppState :> es, VideoE :> es) => Eff es (Float, Float)
windowWH = do
    wnd <- gets asWindow
    mWH <- getWindowSizeInPixels wnd
    case mWH of
        Just (w, h) -> return (fromIntegral w, fromIntegral h)
        Nothing -> do
            dm <- gets asDisplayMode
            return (fromIntegral $ dmWidth dm, fromIntegral $ dmHeight dm)

renderUpdate ::
    (NKE :> es, RenderE :> es, State AppState :> es, VideoE :> es) => Eff es ()
renderUpdate = do
    rnd <- gets asRenderer
    ctx <- gets asNkContext
    void $ setRenderDrawColour rnd (V4 63 95 127 255)
    void $ renderClear rnd
    void $ setRenderDrawColour rnd (V4 63 127 63 255)
    (w', h') <- windowWH
    let x = 0
        y = h' / 2
        w = w'
        h = h' - y
    void $ renderFillRect rnd (V4 x y w h)
    nkForeach ctx
    void $ renderPresent rnd
    k <- gets asRenderUpdateCount
    modify $ \as -> as {asRenderUpdateCount = k + 1}

runRenderCBEffects :: Eff [RenderE, NKE, FontE, IOE] a -> IO a
runRenderCBEffects = runEff . runFontE . runNKE . runRenderE

nkRenderCB :: Renderer -> Font -> NkCommand -> IO ()
nkRenderCB rnd font cmd = runRenderCBEffects $ do
    let toColour c =
            V4
                (fromIntegral $ c .&. 255)
                (fromIntegral $ c .>>. 8 .&. 255)
                (fromIntegral $ c .>>. 16 .&. 255)
                (fromIntegral $ c .>>. 24 .&. 255)
        toVec (NkVec2i x y) = V2 (fromIntegral x) (fromIntegral y)
    case cmd of
        (NkCommandRect _rnd _thk x y w h colour) -> do
            let rect = V4 (fromIntegral x) (fromIntegral y) (fromIntegral w) (fromIntegral h)
            void $ setRenderDrawColour rnd (toColour colour)
            void $ renderRect rnd rect
        (NkCommandRectFilled _round' x y w h colour) -> do
            let rect = V4 (fromIntegral x) (fromIntegral y) (fromIntegral w) (fromIntegral h)
            void $ setRenderDrawColour rnd (toColour colour)
            void $ renderFillRect rnd rect
        (NkCommandTriangleFilled a b c colour) -> do
            void $ renderTriangle rnd (toVec a) (toVec b) (toVec c) (toColour colour)
        (NkCommandText _uf bg fg x y _w _h _hgt _len str) -> do
            let point = V2 (fromIntegral x) (fromIntegral y)
            renderText rnd font point TextHL TextVT str (toColour fg) (toColour bg)
        _ -> return ()

data TextH = TextHL | TextHC | TextHR
data TextV = TextVT | TextVC | TextVB
renderText ::
    (FontE :> es, RenderE :> es) =>
    Renderer ->
    Font ->
    V2 Float ->
    TextH ->
    TextV ->
    String ->
    Colour ->
    Colour ->
    Eff es ()
renderText rnd font point th tv text fg bg = do
    mSize <- getStringSize font text
    let (w, h) = case mSize of
            Just (wi, hi) -> (fromIntegral wi, fromIntegral hi)
            Nothing -> (0, 0)
        (V2 x y) = point
        x' = case th of
            TextHL -> x
            TextHC -> x - w / 2
            TextHR -> x - w
        y' = case tv of
            TextVT -> y
            TextVC -> y - h / 2
            TextVB -> y - h
    surface <- renderTextShaded font text fg bg
    texture <- createTextureFromSurface rnd surface
    destroySurface surface
    void $ renderTexture rnd texture Nothing $ Just $ V4 x' y' w h
    destroyTexture texture
