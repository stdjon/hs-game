{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

module Render.Update where

import ECS.Components
import ECS.World
import NK
import Physics.Effect
import Runtime.AppState
import SDL.Font
import SDL.Gfx.Primitives
import SDL.Render
import SDL.Video

import Apecs.Effectful (ECS, cmapM_)
import B2.Collision as B2
import B2.MathTypes as B2
import B2.Types as B2
import Control.Monad (void)
import Data.Bits ((.&.), (.>>.))
import qualified Data.Vector as V
import Effectful
import Effectful.State.Static.Shared (State, gets, modify)
import Linear (V2 (..), V4 (..), (!*))
import Optics.Core ((^.))

convertVertex :: B2.Pos -> B2.Rot -> B2.Vec2 -> Point
convertVertex pos rot v = rotation rot !* vector v + vector pos
  where
    vector p = V2 (p ^. #x) (p ^. #y)
    rotation r =
        let c = (r ^. #c)
            s = (r ^. #s)
            r1 = V2 c (negate s)
            r2 = V2 s c
        in V2 r1 r2

convertVertices :: B2.Pos -> B2.Rot -> B2.Polygon -> V.Vector Point
convertVertices pos rot poly =
    V.generate
        (poly ^. #count)
        (\i -> convertVertex pos rot $ (poly ^. #vertices) V.! i)

renderShapes ::
    ( ECS ECSWorld :> es,
      PhysicsE :> es,
      PrimitivesE :> es,
      RenderE :> es,
      State AppState :> es
    ) =>
    Eff es ()
renderShapes = do
    cmapM_ @ECSWorld $ \(ShapeCmpt (shape, body)) -> do
        btype <- bodyGetType body
        let colour = if btype == B2.DynamicBody then V4 0 0 255 255 else V4 191 0 0 255
        stype <- shapeGetType shape
        rnd <- gets asRenderer
        pos <- bodyGetPosition body
        rot <- bodyGetRotation body
        case stype of
            B2.CircleShape -> do
                circle <- shapeGetCircle shape
                let centre = circle ^. #center
                    radius = circle ^. #radius
                    pos' = convertVertex pos rot centre
                void $ filledCircleColour rnd pos' radius colour
            B2.PolygonShape -> do
                poly <- shapeGetPolygon shape
                let verts = convertVertices pos rot poly
                void $ renderConvexGeometry rnd verts colour
            _ -> return ()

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
    ( ECS ECSWorld :> es,
      NKE :> es,
      PhysicsE :> es,
      PrimitivesE :> es,
      RenderE :> es,
      State AppState :> es,
      VideoE :> es
    ) =>
    Eff es ()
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
    renderShapes
    void $ renderPresent rnd
    k <- gets asFrameCount
    modify $ \as -> as {asFrameCount = k + 1}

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
