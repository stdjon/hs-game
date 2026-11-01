module SDL.Init where

import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Data.Bits ((.|.))
import qualified SDL3.Sys as SDL3
import UnliftIO.Exception (bracket, bracket_)

initFlags :: SDL3.SDL_InitFlags
initFlags =
    SDL3.SDL_INIT_AUDIO
        .|. SDL3.SDL_INIT_EVENTS
        .|. SDL3.SDL_INIT_GAMEPAD
        .|. SDL3.SDL_INIT_VIDEO

initSDL3 :: (MonadIO m) => m Bool
initSDL3 = liftIO $ do
    SDL3.setMainReady
    SDL3.init initFlags

quitSDL3 :: (MonadIO m) => m ()
quitSDL3 = liftIO SDL3.quit

withSDL3 :: (MonadUnliftIO m) => (Bool -> m a) -> m a
withSDL3 = bracket initSDL3 (`when` quitSDL3)

withSDL3_ :: (MonadUnliftIO m) => m a -> m a
withSDL3_ = bracket_ initSDL3 quitSDL3
