{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Effect where

import Runtime.Types
import SDL.Events
import SDL.Render
import SDL.Video

import Control.Concurrent (threadDelay)
import Control.Monad (forM)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.Reader.Static

--

data CreateRuntimeE :: Effect where
    CreateRuntime :: CreateRuntimeE m (Maybe Runtime)

type instance DispatchOf CreateRuntimeE = Dynamic

createRuntime :: (CreateRuntimeE :> es) => Eff es (Maybe Runtime)
createRuntime = send CreateRuntime

runCreateRuntimeE ::
    (IOE :> es, EventsE :> es, VideoE :> es) =>
    Eff (CreateRuntimeE : es) a -> Eff es a
runCreateRuntimeE = interpret $ \env -> \case
    CreateRuntime -> localSeqUnlift env $ const createRuntime'

--

data RuntimeE :: Effect where
    DestroyRuntime :: RuntimeE m ()
    UpdateRuntime :: RuntimeE m Bool

type instance DispatchOf RuntimeE = Dynamic

destroyRuntime :: (RuntimeE :> es) => Eff es ()
destroyRuntime = send DestroyRuntime

updateRuntime :: (RuntimeE :> es) => Eff es Bool
updateRuntime = send UpdateRuntime

runRuntimeE ::
    (IOE :> es, EventsE :> es, Reader Runtime :> es, RenderE :> es, VideoE :> es) =>
    Eff (RuntimeE : es) a -> Eff es a
runRuntimeE = interpret $ \env -> \case
    DestroyRuntime -> localSeqUnlift env $ const destroyRuntime'
    UpdateRuntime -> localSeqUnlift env $ const updateRuntime'

--

createRuntime' ::
    (IOE :> es, EventsE :> es, VideoE :> es) => Eff es (Maybe Runtime)
createRuntime' = do
    mWinRnd <- createWindowAndRenderer "Game"
    forM mWinRnd $ \(win, rnd) -> do
        evt <- createEventHolder
        return $
            Runtime {
                rtWindow = win,
                rtRenderer = rnd,
                rtEvents = evt,
                rtCount = 0
            }

destroyRuntime' ::
    (IOE :> es, EventsE :> es, Reader Runtime :> es, RenderE :> es, VideoE :> es) =>
    Eff es ()
destroyRuntime' = do
    rt <- ask
    liftIO $ putStrLn $ "destroying runtime…"
    destroyEventHolder $ rtEvents rt
    destroyRenderer $ rtRenderer rt
    destroyWindow $ rtWindow rt

updateRuntime' ::
    (IOE :> es, EventsE :> es, Reader Runtime :> es, VideoE :> es) =>
    Eff es Bool
updateRuntime' = do
    k <- asks rtCount
    liftIO $ do
        putStrLn $ "updateRuntime " <> show k
        threadDelay 1000000
    return False
