{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Logic.Update where

import NK
import Runtime.Types

import Control.Monad (forM_, when)
import Data.Bits ((.|.))
import Effectful
import Effectful.State.Static.Local
import Linear (V4 (..))

whenM :: (Monad m) => m Bool -> m () -> m ()
whenM p m = p >>= flip when m

updateGameLogic :: (IOE :> es, NKE :> es, State Runtime :> es) => Eff es ()
updateGameLogic = do
    ctx <- gets rtNkContext
    updateNK ctx

updateNK :: (NKE :> es, IOE :> es) => NkContext -> Eff es ()
updateNK ctx = do
    let texts = ["a", "b", "c", "d", "e"]
    let flags = NK_WINDOW_TITLE .|. NK_WINDOW_MOVABLE
    whenM (nkBegin ctx "Debug Console" (V4 50 600 1200 400) flags) $ do
        nkLayoutRowStatic ctx 0 150 2
        whenM (nkButtonText ctx "Test1")
            $ liftIO
            $ putStrLn "Button Click! 1"
        whenM (nkButtonText ctx "Test2")
            $ liftIO
            $ putStrLn "Button Click! 2"
        forM_ (reverse texts) $ \t -> do
            nkLayoutRowDynamic ctx 26 1
            nkTextWrap ctx t
    nkEnd ctx
