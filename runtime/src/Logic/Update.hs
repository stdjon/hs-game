{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Logic.Update where

import NK
import Runtime.Types

import Control.Monad (forM_)
import Control.Monad.Extra (whenM)
import Data.Bits ((.|.))
import Effectful
import Effectful.State.Static.Local
import Linear (V4 (..))

logicUpdate ::
    (NKE :> es, State Runtime :> es) => Eff es () -> Eff es () -> Eff es ()
logicUpdate cb1 cb2 = do
    ctx <- gets rtNkContext
    updateNK ctx cb1 cb2

updateNK :: (NKE :> es) => NkContext -> Eff es () -> Eff es () -> Eff es ()
updateNK ctx cb1 cb2 = do
    let texts = ["a", "b", "c", "d", "e"]
    let flags = NK_WINDOW_TITLE .|. NK_WINDOW_MOVABLE
    whenM (nkBegin ctx "Debug Console" (V4 50 50 1200 400) flags) $ do
        nkLayoutRowStatic ctx 0 150 2
        whenM (nkButtonText ctx "Test1") cb1
        whenM (nkButtonText ctx "Test2") cb2
        forM_ (reverse texts) $ \t -> do
            nkLayoutRowDynamic ctx 26 1
            nkTextWrap ctx t
    nkEnd ctx
