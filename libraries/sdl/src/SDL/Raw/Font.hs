{-# LANGUAGE CApiFFI #-}

module SDL.Raw.Font where

import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr)
import SDL3.Sys.Bindgen.Surface (SDL_Surface)
import SDL3.Sys.Pixels (SDL_Color)

{- HLINT ignore "Use camelCase" -}
data SDL_Font = SDL_Font

foreign import capi "SDL3_ttf/SDL_ttf.h TTF_Init"
    initFont :: IO Bool

foreign import capi "SDL3_ttf/SDL_ttf.h TTF_Quit"
    quitFont :: IO ()

foreign import capi "SDL3_ttf/SDL_ttf.h TTF_WasInit"
    wasInitFont :: IO CInt

foreign import capi "SDL3_ttf/SDL_ttf.h TTF_OpenFont"
    openFont :: CString -> CInt -> IO (Ptr SDL_Font)

foreign import capi "SDL3_ttf/SDL_ttf.h TTF_CloseFont"
    closeFont :: Ptr SDL_Font -> IO ()

foreign import capi "SDL3_ttf/SDL_ttf.h TTF_GetStringSize"
    getStringSize ::
        Ptr SDL_Font -> CString -> CInt -> Ptr CInt -> Ptr CInt -> IO Bool

foreign import capi "ttfhelper.h Help_TTF_RenderText_Solid"
    renderTextSolid ::
        Ptr SDL_Font -> CString -> CInt -> Ptr SDL_Color -> IO (Ptr SDL_Surface)

foreign import capi "ttfhelper.h Help_TTF_RenderText_Shaded"
    renderTextShaded ::
        Ptr SDL_Font ->
        CString ->
        CInt ->
        Ptr SDL_Color ->
        Ptr SDL_Color ->
        IO (Ptr SDL_Surface)

foreign import capi "ttfhelper.h Help_TTF_RenderText_Blended"
    renderTextBlended ::
        Ptr SDL_Font -> CString -> CInt -> Ptr SDL_Color -> IO (Ptr SDL_Surface)
