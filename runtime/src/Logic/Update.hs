{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}

module Logic.Update where

import NK
import Physics.Effect
import Runtime.AppState

import Control.Monad (forM_, when)
import Control.Monad.Extra (whenM)
import Data.Bits ((.|.))
import Effectful
import Effectful.State.Static.Shared (State, gets, modify)
import Linear (V4 (..))

data LogicCallbacks es = LogicCallbacks {
    lcCallback1 :: Eff es (),
    lcCallback2 :: Eff es ()
}

logicUpdate ::
    (NKE :> es, PhysicsE :> es, State AppState :> es) =>
    LogicCallbacks es ->
    Float ->
    Int ->
    Eff es ()
logicUpdate cbs timeStep subStepCount = do
    world <- gets asWorld
    worldStep world timeStep subStepCount
    updateNK cbs

updateNK ::
    (NKE :> es, State AppState :> es) => LogicCallbacks es -> Eff es ()
updateNK cbs = do
    ctx <- gets asNkContext
    let texts = ["a", "b", "c", "d", "e"]
    let flags = NK_WINDOW_TITLE .|. NK_WINDOW_MOVABLE .|. NK_WINDOW_MINIMIZABLE
    whenM (nkBegin ctx "Debug Console" (V4 250 50 900 300) flags) $ do
        nkLayoutRowBegin ctx NK_STATIC 0 5
        nkLayoutRowPush ctx 0.1
        whenM (nkButtonText ctx "Boxes") $ lcCallback1 cbs
        nkLayoutRowPush ctx 0.1
        whenM (nkButtonText ctx "Test") $ lcCallback2 cbs
        nkLayoutRowPush ctx 0.2
        v <- gets asLogicValue
        value <- nkPropertyI ctx "Int " 0 v 100 1 1
        when (value /= v) $ modify $ \as -> as {asLogicValue = value}
        nkLayoutRowPush ctx 0.395
        nkTextWrap ctx ""
        nkLayoutRowPush ctx 0.1
        gets asPacketCount >>= (`textShow` ctx)
        nkLayoutRowPush ctx 0.1
        gets asFrameCount >>= (`textShow` ctx)
        nkLayoutRowEnd ctx
        forM_ texts $ \t -> do
            nkLayoutRowDynamic ctx 26 1
            nkTextWrap ctx t
    nkEnd ctx
  where
    textShow value ctx' = nkText ctx' (show value) NK_TEXT_CENTERED
