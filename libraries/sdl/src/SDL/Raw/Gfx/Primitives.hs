{-# LANGUAGE CApiFFI #-}

module SDL.Raw.Gfx.Primitives where

import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.Types (CInt (..), CShort, CUInt (..))
import Foreign.Ptr (Ptr)
import SDL3.Sys.Bindgen.Render (SDL_Renderer)

foreign import capi "SDL3_gfxPrimitives.h filledCircleColor"
    filledCircleColor ::
        Ptr SDL_Renderer -> Float -> Float -> Float -> CUInt -> IO Bool

foreign import capi "SDL3_gfxPrimitives.h filledPolygonColor"
    filledPolygonColor ::
        Ptr SDL_Renderer ->
        ConstPtr CShort ->
        ConstPtr CShort ->
        CInt ->
        CUInt ->
        IO Bool

foreign import capi "SDL3_gfxPrimitives.h thickLineColor"
    thickLineColor ::
        Ptr SDL_Renderer ->
        Float ->
        Float ->
        Float ->
        Float ->
        Float ->
        CUInt ->
        IO Bool
