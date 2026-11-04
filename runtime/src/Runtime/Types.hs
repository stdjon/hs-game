module Runtime.Types where

import NK
import Runtime.Configuration
import SDL.Events
import SDL.Font
import SDL.Render
import SDL.Video

data Runtime = Runtime {
    rtConfiguration :: Configuration,
    rtWindow :: Window,
    rtRenderer :: Renderer,
    rtDisplayMode :: DisplayMode,
    rtEvents :: EventHolder,
    rtNkFont :: Font,
    rtNkUserFont :: NkUserFont,
    rtNkContext :: NkContext,
    rtRenderUpdateCount :: Int,
    rtLogicValue :: Int,
    rtShouldQuit :: Bool
}
