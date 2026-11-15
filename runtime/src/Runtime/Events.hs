{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Events where

import NK
import Runtime.AppState
import SDL.Events

import Data.Word (Word8)
import Effectful
import Effectful.State.Static.Shared (State, get, put)

inputButton' ::
    (NKE :> es) =>
    NkContext -> Word8 -> Word8 -> Float -> Float -> Bool -> Eff es ()
inputButton' ctx button clicks x y down = do
    case (button, clicks) of
        (1, 1) -> nkInputButton ctx NK_BUTTON_LEFT (floor x) (floor y) down
        (1, 2) -> nkInputButton ctx NK_BUTTON_DOUBLE (floor x) (floor y) down
        (3, 1) -> nkInputButton ctx NK_BUTTON_RIGHT (floor x) (floor y) down
        _ -> return ()

handleEvents :: (NKE :> es, EventsE :> es, State AppState :> es) => Eff es ()
handleEvents = do
    as <- get
    let ctx = asNkContext as
    nkInputBegin ctx
    pollEvents (asEvents as) $ \case
        KeyboardEvent _ SDL_SCANCODE_ESCAPE _ _ ->
            put $ as {asShouldQuit = True}
        MouseButtonEvent _ b MousePressed c x y ->
            inputButton' ctx b c x y True
        MouseButtonEvent _ b MouseReleased c x y ->
            inputButton' ctx b c x y False
        MouseMotionEvent _ _ x y ->
            nkInputMotion ctx (floor x) (floor y)
        QuitEvent -> put $ as {asShouldQuit = True}
        _ -> return ()
    nkInputEnd ctx
