{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Events where

import Runtime.Types
import SDL.Events

import Effectful
import Effectful.State.Static.Local

handleEvents :: (EventsE :> es, State Runtime :> es) => Eff es ()
handleEvents = do
    rt <- get
    pollEvents (rtEvents rt) $ \event ->
        case event of
            KeyboardEvent _ SDL_SCANCODE_ESCAPE _ _ ->
                put $ rt {rtShouldQuit = True}
            _ -> return ()
