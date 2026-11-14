module Runtime.AppState where

import NK
import Runtime.Configuration
import SDL.Events
import SDL.Font
import SDL.Render
import SDL.Video

data AppState = AppState {
    asConfiguration :: Configuration,
    asWindow :: Window,
    asRenderer :: Renderer,
    asDisplayMode :: DisplayMode,
    asEvents :: EventHolder,
    asNkFont :: Font,
    asNkUserFont :: NkUserFont,
    asNkContext :: NkContext,
    asRenderUpdateCount :: Int,
    asPacketCount :: Word,
    asLogicValue :: Int,
    asShouldQuit :: Bool
}
