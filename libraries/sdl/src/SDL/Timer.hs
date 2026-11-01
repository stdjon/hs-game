{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Timer (
    TimerE,
    getTicksNS,
    runTimerE,
) where

import Data.Word (Word64)
import qualified SDL3.Sys.Timer as T

import Effectful
import Effectful.Dispatch.Dynamic

data TimerE :: Effect where
    GetTicksNS :: TimerE m Word64

type instance DispatchOf TimerE = Dynamic

getTicksNS :: (TimerE :> es) => Eff es Word64
getTicksNS = send GetTicksNS

getTicksNS' :: (IOE :> es) => Eff es Word64
getTicksNS' = liftIO T.getTicksNS

runTimerE ::
    (IOE :> es) => Eff (TimerE : es) a -> Eff es a
runTimerE = interpret $ \env -> \case
    GetTicksNS -> localSeqUnlift env $ const getTicksNS'
