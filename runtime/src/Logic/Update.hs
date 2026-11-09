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

data LogicCallbacks es = LogicCallbacks {
    lcCallback1 :: Eff es (),
    lcCallback2 :: Eff es ()
}

logicUpdate ::
    (NKE :> es, State Runtime :> es) => LogicCallbacks es -> Eff es ()
logicUpdate cbs = do
    ctx <- gets rtNkContext
    updateNK ctx cbs

updateNK ::
    (NKE :> es, State Runtime :> es) => NkContext -> LogicCallbacks es -> Eff es ()
updateNK ctx cbs = do
    let texts = ["a", "b", "c", "d", "e"]
    let flags = NK_WINDOW_TITLE .|. NK_WINDOW_MOVABLE
    whenM (nkBegin ctx "Debug Console" (V4 50 50 1200 400) flags) $ do
        nkLayoutRowStatic ctx 0 150 5
        whenM (nkButtonText ctx "Test1") $ lcCallback1 cbs
        whenM (nkButtonText ctx "Test2") $ lcCallback2 cbs
        v <- gets rtLogicValue
        value <- nkPropertyI ctx "Int" 0 v 10 1 1
        nkTextWrap ctx ""
        ruc <- gets rtRenderUpdateCount
        nkTextWrap ctx (show ruc)
        modify $ \rt -> rt {rtLogicValue = value}
        forM_ texts $ \t -> do
            nkLayoutRowDynamic ctx 26 1
            nkTextWrap ctx t
    nkEnd ctx
