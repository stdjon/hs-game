{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Init where

import Control.Monad (when)
import Data.Bits ((.|.))
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.Exception
import qualified SDL3.Sys as SDL3

--

data InitE :: Effect where
    InitSDL3 :: InitE m Bool
    QuitSDL3 :: InitE m ()
    WithSDL3 :: (Bool -> m a) -> InitE m a
    WithSDL3_ :: m a -> InitE m a

type instance DispatchOf InitE = Dynamic

runInitE :: (IOE :> es) => Eff (InitE : es) a -> Eff es a
runInitE = interpret $ \env -> \case
    InitSDL3 -> localSeqUnlift env $ const initSDL3'
    QuitSDL3 -> localSeqUnlift env $ const quitSDL3'
    WithSDL3 x -> localSeqUnlift env $ \u -> withSDL3' (u . x)
    WithSDL3_ x -> localSeqUnlift env $ \u -> withSDL3_' (u x)

initSDL3 :: (InitE :> es) => Eff es Bool
initSDL3 = send InitSDL3

quitSDL3 :: (InitE :> es) => Eff es ()
quitSDL3 = send QuitSDL3

withSDL3 :: (InitE :> es) => (Bool -> Eff es a) -> Eff es a
withSDL3 x = send $ WithSDL3 x

withSDL3_ :: (InitE :> es) => Eff es a -> Eff es a
withSDL3_ x = send $ WithSDL3_ x

--

initFlags :: SDL3.SDL_InitFlags
initFlags =
    SDL3.SDL_INIT_AUDIO
        .|. SDL3.SDL_INIT_EVENTS
        .|. SDL3.SDL_INIT_GAMEPAD
        .|. SDL3.SDL_INIT_VIDEO

initSDL3' :: (IOE :> es) => Eff es Bool
initSDL3' = liftIO $ do
    SDL3.setMainReady
    SDL3.init initFlags

quitSDL3' :: (IOE :> es) => Eff es ()
quitSDL3' = liftIO SDL3.quit

withSDL3' :: (IOE :> es) => (Bool -> Eff es a) -> Eff es a
withSDL3' = bracket initSDL3' (`when` quitSDL3')

withSDL3_' :: (IOE :> es) => Eff es a -> Eff es a
withSDL3_' = bracket_ initSDL3' quitSDL3'
