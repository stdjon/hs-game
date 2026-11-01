{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Effect where

import Runtime.Types

import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.Reader.Static

--

data CreateRuntimeE :: Effect where
    CreateRuntime :: CreateRuntimeE m Runtime

type instance DispatchOf CreateRuntimeE = Dynamic

createRuntime :: (CreateRuntimeE :> es) => Eff es Runtime
createRuntime = send CreateRuntime

runCreateRuntimeE :: Eff (CreateRuntimeE : es) a -> Eff es a
runCreateRuntimeE = interpret $ \env -> \case
    CreateRuntime -> localSeqUnlift env $ const createRuntime'

--

data RuntimeE :: Effect where
    DestroyRuntime :: RuntimeE m ()
    ActRuntime :: RuntimeE m ()

type instance DispatchOf RuntimeE = Dynamic

destroyRuntime :: (RuntimeE :> es) => Eff es ()
destroyRuntime = send DestroyRuntime

actRuntime :: (RuntimeE :> es) => Eff es ()
actRuntime = send ActRuntime

runRuntimeE ::
    (IOE :> es, Reader Runtime :> es) => Eff (RuntimeE : es) a -> Eff es a
runRuntimeE = interpret $ \env -> \case
    DestroyRuntime -> localSeqUnlift env $ const destroyRuntime'
    ActRuntime -> localSeqUnlift env $ const actRuntime'

--

createRuntime' :: Eff es Runtime
createRuntime' =
    return $ Runtime "1" "2"

destroyRuntime' :: (IOE :> es, Reader Runtime :> es) => Eff es ()
destroyRuntime' = do
    rt <- ask
    liftIO $ putStrLn $ "destroying runtime…" <> show (rtString1 rt) <> show (rtString2 rt)
    return ()

actRuntime' :: (IOE :> es, Reader Runtime :> es) => Eff es ()
actRuntime' = do
    rt <- ask
    liftIO $ putStrLn $ show (rtString1 rt) <> show (rtString2 rt)
