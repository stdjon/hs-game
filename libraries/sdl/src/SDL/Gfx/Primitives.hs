{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Gfx.Primitives (
    PrimitivesE,
    filledCircleColour,
    filledPolygonColour,
    thickLineColour,
    runPrimitivesE,
) where

import qualified SDL.Raw.Gfx.Primitives as Raw
import SDL.Render
import SDL.Utils

import Control.Loop (forLoop)
import Data.Bits ((.<<.))
import qualified Data.Vector as DV
import Effectful
import Effectful.Dispatch.Dynamic
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.Types (CUInt)
import Foreign.Marshal.Array (allocaArray)
import Foreign.Storable (pokeElemOff)
import Linear (V2 (..), V4 (..))

--

data PrimitivesE :: Effect where
    FilledCircleColour :: Renderer -> Point -> Float -> Colour -> PrimitivesE m Bool
    FilledPolygonColour ::
        Renderer -> DV.Vector Point -> Colour -> PrimitivesE m Bool
    ThickLineColour ::
        Renderer -> Point -> Point -> Float -> Colour -> PrimitivesE es Bool

type instance DispatchOf PrimitivesE = Dynamic

filledCircleColour ::
    (PrimitivesE :> es) => Renderer -> Point -> Float -> Colour -> Eff es Bool
filledCircleColour r p r' c = send $ FilledCircleColour r p r' c

filledPolygonColour ::
    (PrimitivesE :> es) => Renderer -> DV.Vector Point -> Colour -> Eff es Bool
filledPolygonColour r v c = send $ FilledPolygonColour r v c

thickLineColour ::
    (PrimitivesE :> es) =>
    Renderer -> Point -> Point -> Float -> Colour -> Eff es Bool
thickLineColour r p1 p2 w c = send $ ThickLineColour r p1 p2 w c

runPrimitivesE :: (IOE :> es) => Eff (PrimitivesE : es) a -> Eff es a
runPrimitivesE = interpret $ \env -> \case
    FilledCircleColour r p r' c ->
        localSeqUnlift env $
            const (filledCircleColour' r p r' c)
    FilledPolygonColour r v c ->
        localSeqUnlift env $
            const (filledPolygonColour' r v c)
    ThickLineColour r p1 p2 w c ->
        localSeqUnlift env $
            const (thickLineColour' r p1 p2 w c)

--

filledCircleColour' ::
    (IOE :> es) => Renderer -> Point -> Float -> Colour -> Eff es Bool
filledCircleColour' (Renderer ptr) (V2 x y) r c =
    liftIO $ Raw.filledCircleColor ptr x y r $ colourToUInt' c

filledPolygonColour' ::
    (IOE :> es) => Renderer -> DV.Vector Point -> Colour -> Eff es Bool
filledPolygonColour' (Renderer ptr) points c = liftIO $ do
    let len = DV.length points
    allocaArray (len * 2) $ \px -> do
        let py = offsetPtr px len
        forLoop 0 (< len) (+ 1) $ \i -> do
            let (V2 x y) = points DV.! i
            pokeElemOff px i $ floor x
            pokeElemOff py i $ floor y
        Raw.filledPolygonColor
            ptr
            (ConstPtr px)
            (ConstPtr py)
            (fromIntegral len)
            (colourToUInt' c)

thickLineColour' ::
    (IOE :> es) => Renderer -> Point -> Point -> Float -> Colour -> Eff es Bool
thickLineColour' (Renderer ptr) (V2 x1 y1) (V2 x2 y2) w c =
    liftIO $ Raw.thickLineColor ptr x1 y1 x2 y2 w $ colourToUInt' c

--

colourToUInt' :: Colour -> CUInt
colourToUInt' (V4 r g b a) =
    fromIntegral r
        + (fromIntegral g .<<. 8)
        + (fromIntegral b .<<. 16)
        + (fromIntegral a .<<. 24)
