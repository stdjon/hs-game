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

module SDL.Render (
    RenderE,
    Colour,
    Point,
    Rect,
    Renderer (..),
    Surface (..),
    Texture (..),
    runRenderE,
    destroyRenderer,
    getRendererName,
    createTextureFromSurface,
    destroyTexture,
    destroySurface,
    renderLine,
    renderTriangle,
    renderRect,
    renderFillRect,
    renderQuad,
    renderConvexGeometry,
    renderTexture,
    setRenderDrawColour,
    setRenderVSync,
    renderClear,
    renderPresent,
) where

import SDL.Utils

import Control.Loop (forLoop)
import qualified Data.Vector as DV
import qualified Data.Vector.Mutable as DVM
import Data.Word (Word8)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (peekCString)
import Foreign.C.Types (CFloat (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (poke, pokeElemOff)
import Linear (V2 (..), V4 (..))
import SDL3.Sys.Bindgen.Runtime (CInt)
import SDL3.Sys.Rect (SDL_FPoint (..), SDL_FRect (..))
import qualified SDL3.Sys.Render as R
import qualified SDL3.Sys.Surface as S

type Colour = V4 Word8
type Point = V2 Float
type Rect = V4 Float
newtype Renderer = Renderer (Ptr R.SDL_Renderer)
newtype Surface = Surface (Ptr S.SDL_Surface)
newtype Texture = Texture (Ptr R.SDL_Texture)

--

data RenderE :: Effect where
    DestroyRenderer :: Renderer -> RenderE m ()
    GetRendererName :: Renderer -> RenderE m String
    CreateTextureFromSurface :: Renderer -> Surface -> RenderE m Texture
    DestroyTexture :: Texture -> RenderE m ()
    DestroySurface :: Surface -> RenderE m ()
    RenderLine :: Renderer -> Point -> Point -> RenderE m Bool
    RenderTriangle ::
        Renderer -> Point -> Point -> Point -> Colour -> RenderE m Bool
    RenderRect :: Renderer -> Rect -> RenderE m Bool
    RenderFillRect :: Renderer -> Rect -> RenderE m Bool
    RenderQuad ::
        Renderer -> Point -> Point -> Point -> Point -> Colour -> RenderE m Bool
    RenderConvexGeometry :: Renderer -> DV.Vector Point -> Colour -> RenderE m Bool
    RenderTexture ::
        Renderer -> Texture -> Maybe Rect -> Maybe Rect -> RenderE m Bool
    SetRenderDrawColour :: Renderer -> Colour -> RenderE m Bool
    SetRenderVSync :: Renderer -> Int -> RenderE m Bool
    RenderClear :: Renderer -> RenderE m Bool
    RenderPresent :: Renderer -> RenderE m Bool

makeEffect ''RenderE

runRenderE :: (IOE :> es) => Eff (RenderE : es) a -> Eff es a
runRenderE = interpret $ \env -> \case
    DestroyRenderer r -> localSeqUnlift env $ const (destroyRenderer' r)
    GetRendererName r -> localSeqUnlift env $ const (getRendererName' r)
    CreateTextureFromSurface r s -> localSeqUnlift env $ const (createTextureFromSurface' r s)
    DestroyTexture t -> localSeqUnlift env $ const (destroyTexture' t)
    DestroySurface s -> localSeqUnlift env $ const (destroySurface' s)
    RenderLine r p1 p2 -> localSeqUnlift env $ const (renderLine' r p1 p2)
    RenderTriangle r p1 p2 p3 c -> localSeqUnlift env $ const (renderTriangle' r p1 p2 p3 c)
    RenderRect r re -> localSeqUnlift env $ const (renderRect' r re)
    RenderFillRect r re -> localSeqUnlift env $ const (renderFillRect' r re)
    RenderQuad r p1 p2 p3 p4 c -> localSeqUnlift env $ const (renderQuad' r p1 p2 p3 p4 c)
    RenderConvexGeometry r v c -> localSeqUnlift env $ const (renderConvexGeometry' r v c)
    RenderTexture r t s d -> localSeqUnlift env $ const (renderTexture' r t s d)
    SetRenderDrawColour r c -> localSeqUnlift env $ const (setRenderDrawColour' r c)
    SetRenderVSync r v -> localSeqUnlift env $ const (setRenderVSync' r v)
    RenderClear r -> localSeqUnlift env $ const (renderClear' r)
    RenderPresent r -> localSeqUnlift env $ const (renderPresent' r)

--

destroyRenderer' :: (IOE :> es) => Renderer -> Eff es ()
destroyRenderer' (Renderer ptr) = liftIO $ R.destroyRendererSafe ptr

getRendererName' :: (IOE :> es) => Renderer -> Eff es String
getRendererName' (Renderer ptr) = liftIO $ do
    ConstPtr result <- R.getRendererNameSafe ptr
    peekCString result

createTextureFromSurface' ::
    (IOE :> es) => Renderer -> Surface -> Eff es Texture
createTextureFromSurface' (Renderer rptr) (Surface sptr) = liftIO $ do
    Texture <$> R.createTextureFromSurfaceSafe rptr sptr

destroyTexture' :: (IOE :> es) => Texture -> Eff es ()
destroyTexture' (Texture ptr) = liftIO $ R.destroyTextureSafe ptr

destroySurface' :: (IOE :> es) => Surface -> Eff es ()
destroySurface' (Surface ptr) = liftIO $ S.destroySurfaceSafe ptr

renderLine' :: (IOE :> es) => Renderer -> Point -> Point -> Eff es Bool
renderLine' (Renderer ptr) (V2 x1 y1) (V2 x2 y2) =
    liftIO $ R.renderLineSafe ptr x1 y1 x2 y2

renderTriangle' ::
    (IOE :> es) =>
    Renderer -> Point -> Point -> Point -> Colour -> Eff es Bool
renderTriangle' rnd p1 p2 p3 colour = do
    let vec = DV.create $ do
            mvec <- DVM.new 3
            DVM.write mvec 0 p1
            DVM.write mvec 1 p2
            DVM.write mvec 2 p3
            return mvec
    renderConvexGeometry' rnd vec colour

renderRect' :: (IOE :> es) => Renderer -> Rect -> Eff es Bool
renderRect' (Renderer ptr) r =
    liftIO $ alloca $ \store -> do
        rect <- maybeV4FloatToFRectPtr_' (Just r) store
        R.renderRectSafe ptr $ ConstPtr rect

renderFillRect' :: (IOE :> es) => Renderer -> Rect -> Eff es Bool
renderFillRect' (Renderer ptr) r =
    liftIO $ alloca $ \store -> do
        rect <- maybeV4FloatToFRectPtr_' (Just r) store
        R.renderFillRectSafe ptr $ ConstPtr rect

renderQuad' ::
    (IOE :> es) =>
    Renderer -> Point -> Point -> Point -> Point -> Colour -> Eff es Bool
renderQuad' rnd p1 p2 p3 p4 colour = do
    let vec = DV.create $ do
            mvec <- DVM.new 4
            DVM.write mvec 0 p1
            DVM.write mvec 1 p2
            DVM.write mvec 2 p3
            DVM.write mvec 3 p4
            return mvec
    renderConvexGeometry' rnd vec colour

renderConvexGeometry' ::
    (IOE :> es) => Renderer -> DV.Vector Point -> Colour -> Eff es Bool
renderConvexGeometry' (Renderer ptr) points colour = liftIO $ do
    let n = DV.length points
    allocaArray n $ \vertices -> do
        let vertex (V2 px py) =
                R.SDL_Vertex
                    (SDL_FPoint (CFloat px) (CFloat py))
                    (v4word8ToFColor colour)
                    (SDL_FPoint 0 0)
        forLoop 0 (< n) (+ 1) $ \i -> do
            pokeElemOff vertices i (vertex $ points DV.! i)
        let fanIndices = getGeometryFanIndices_' n
            n' = length fanIndices
        allocaArray n' $ \indices -> do
            forLoop 0 (< n') (+ 1) $ \i -> do
                pokeElemOff indices i (fanIndices DV.! i)
            R.renderGeometrySafe
                ptr
                nullPtr
                (ConstPtr vertices)
                (fromIntegral n)
                (ConstPtr indices)
                (fromIntegral n')

renderTexture' ::
    (IOE :> es) =>
    Renderer ->
    Texture ->
    Maybe Rect ->
    Maybe Rect ->
    Eff es Bool
renderTexture' (Renderer rptr) (Texture tptr) s d = liftIO $ do
    allocaArray 2 $ \store -> do
        src <- maybeV4FloatToFRectPtr_' s store
        dst <- maybeV4FloatToFRectPtr_' d $ offsetPtr store 1
        R.renderTextureSafe rptr tptr (ConstPtr src) (ConstPtr dst)

setRenderDrawColour' :: (IOE :> es) => Renderer -> Colour -> Eff es Bool
setRenderDrawColour' (Renderer ptr) (V4 r g b a) =
    liftIO $ R.setRenderDrawColorSafe ptr r g b a

setRenderVSync' :: (IOE :> es) => Renderer -> Int -> Eff es Bool
setRenderVSync' (Renderer rnd) int = liftIO $ R.setRenderVSyncSafe rnd (fromIntegral int)

renderClear' :: (IOE :> es) => Renderer -> Eff es Bool
renderClear' (Renderer ptr) = liftIO $ R.renderClearSafe ptr

renderPresent' :: (IOE :> es) => Renderer -> Eff es Bool
renderPresent' (Renderer ptr) = liftIO $ R.renderPresentSafe ptr

--

maybeV4FloatToFRectPtr_' ::
    Maybe Rect -> Ptr SDL_FRect -> IO (Ptr SDL_FRect)
maybeV4FloatToFRectPtr_' input store = case input of
    Just (V4 a b c d) -> do
        poke store $ SDL_FRect (CFloat a) (CFloat b) (CFloat c) (CFloat d)
        return store
    _ -> return nullPtr

getGeometryFanIndices_' :: Int -> DV.Vector CInt
getGeometryFanIndices_' size =
    let count = (size - 1) * 3
    in DV.create $ do
        mvec <- DVM.new count
        forLoop 0 (< count) (+ 3) $ \i -> do
            let i' = fromIntegral i `div` 3
            DVM.write mvec i 0
            DVM.write mvec (i + 1) i'
            DVM.write mvec (i + 2) $ i' + 1
        return mvec
