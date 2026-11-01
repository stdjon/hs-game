{-# LANGUAGE CApiFFI #-}

module SDL.Raw.Image where

import Foreign.C.String (CString)
import Foreign.Ptr (Ptr)
import SDL3.Sys.Bindgen.Render (SDL_Renderer, SDL_Texture)
import SDL3.Sys.Bindgen.Surface (SDL_Surface)

foreign import capi "SDL3_image/SDL_image.h IMG_Load"
    loadImage :: CString -> IO (Ptr SDL_Surface)

foreign import capi "SDL3_image/SDL_image.h IMG_LoadTexture"
    loadImageTexture :: Ptr SDL_Renderer -> CString -> IO (Ptr SDL_Texture)
