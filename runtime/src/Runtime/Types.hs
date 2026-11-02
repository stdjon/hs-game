module Runtime.Types where

import SDL.Events
import SDL.Render
import SDL.Video

data Runtime = Runtime {
    rtWindow :: Window,
    rtRenderer :: Renderer,
    rtDisplayMode :: DisplayMode,
    rtEvents :: EventHolder,
    rtShouldQuit :: Bool
}
