module Runtime.Types where

import SDL.Events
import SDL.Render
import SDL.Video

data Runtime = Runtime {
    rtWindow :: Window,
    rtRenderer :: RtRenderer,
    rtDisplayMode :: DisplayMode,
    rtEvents :: EventHolder,
    rtShouldQuit :: Bool
}

data RtRenderer = RtRenderer {
    rtrRenderer :: Renderer,
    rtrUpdateCount :: Int
}
