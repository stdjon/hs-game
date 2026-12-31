module Runtime.AppState where

import DB.Database
import NK
import Physics.Types
import Runtime.Configuration
import SDL.Events
import SDL.Font
import SDL.Render
import SDL.Video

data AppState = AppState {
    asConfiguration :: Configuration,
    asGameDef :: GameDef,
    asWindow :: Window,
    asRenderer :: Renderer,
    asDisplayMode :: DisplayMode,
    asEvents :: EventHolder,
    asNkFont :: Font,
    asNkUserFont :: NkUserFont,
    asNkContext :: NkContext,
    asDB :: DB,
    asWorld :: World,
    asFrameCount :: Int,
    asPacketCount :: Word,
    asLogicValue :: Int,
    asShouldQuit :: Bool
}
