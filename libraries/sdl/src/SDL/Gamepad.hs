{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Gamepad where

import Effectful
import Effectful.Dispatch.Dynamic
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import qualified SDL3.Sys.Gamepad as G

newtype Gamepad = Gamepad (Ptr G.SDL_Gamepad)

--

data GamepadE :: Effect where
    OpenFirstGamepad :: GamepadE m (Maybe Gamepad)
    CloseGamepad :: Gamepad -> GamepadE m ()

type instance DispatchOf GamepadE = Dynamic

openFirstGamepad :: (GamepadE :> es) => Eff es (Maybe Gamepad)
openFirstGamepad = send OpenFirstGamepad

closeGamepad :: (GamepadE :> es) => Gamepad -> Eff es ()
closeGamepad gp = send $ CloseGamepad gp

runGamepadE :: (IOE :> es) => Eff (GamepadE : es) a -> Eff es a
runGamepadE = interpret $ \env -> \case
    OpenFirstGamepad -> localSeqUnlift env $ const openFirstGamepad'
    CloseGamepad gp -> localSeqUnlift env $ const (closeGamepad' gp)

--

openFirstGamepad' :: (IOE :> es) => Eff es (Maybe Gamepad)
openFirstGamepad' = liftIO $ do
    alloca $ \pint -> do
        -- documentation says ids should be freed after use, but that just seems
        -- to cause a crash, so leak it for now...
        ids <- G.getGamepadsSafe pint
        int <- peek pint
        if int > 0
            then do
                id' <- peek ids
                ptr <- G.openGamepadSafe id'
                -- free ids
                return $ Just $ Gamepad ptr
            else do
                -- free ids
                return Nothing

closeGamepad' :: (IOE :> es) => Gamepad -> Eff es ()
closeGamepad' (Gamepad ptr) = liftIO $ G.closeGamepadSafe ptr
