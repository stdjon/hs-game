{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Effect where

import Render.Update
import Runtime.Events
import Runtime.Types
import SDL.Events
import SDL.Render
import SDL.Video

import Control.Concurrent (threadDelay)
import Control.Monad (forM)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.State.Static.Local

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
    (IOE :> es, EventsE :> es, RenderE :> es, State Runtime :> es, VideoE :> es) =>
    Eff (RuntimeE : es) a -> Eff es a
runRuntimeE = interpret $ \env -> \case
    DestroyRuntime -> localSeqUnlift env $ const destroyRuntime'
    UpdateRuntime -> localSeqUnlift env $ const updateRuntime'

--

createRuntime' ::
    (IOE :> es, EventsE :> es, VideoE :> es) => Eff es (Maybe Runtime)
createRuntime' = do
    mWinRndDM <- createWindowRendererDisplayMode' "Game"
    forM mWinRndDM $ \(win, rnd, dm) -> do
        evt <- createEventHolder
        return $
            Runtime {
                rtWindow = win,
                rtRenderer =
                    RtRenderer {
                        rtrRenderer = rnd,
                        rtrUpdateCount = 0
                    },
                rtDisplayMode = dm,
                rtEvents = evt,
                rtShouldQuit = False
            }

destroyRuntime' ::
    (IOE :> es, EventsE :> es, RenderE :> es, State Runtime :> es, VideoE :> es) =>
    Eff es ()
destroyRuntime' = do
    rt <- get
    liftIO $ putStrLn $ "destroying runtime…"
    destroyEventHolder $ rtEvents rt
    destroyRenderer $ rtrRenderer $ rtRenderer rt
    destroyWindow $ rtWindow rt

updateRuntime' ::
    (IOE :> es, EventsE :> es, RenderE :> es, State Runtime :> es, VideoE :> es) =>
    Eff es Bool
updateRuntime' = do
    handleEvents
    rnd <- gets rtRenderer
    (_, rnd') <- runState rnd $ renderUpdate
    modify $ \rt -> rt {rtRenderer = rnd'}
    liftIO $ threadDelay 250000
    shouldQuit <- gets rtShouldQuit
    return $ not shouldQuit

--

createWindowRendererDisplayMode' ::
    (VideoE :> es) => String -> Eff es (Maybe (Window, Renderer, DisplayMode))
createWindowRendererDisplayMode' title = do
    mWinRnd <- createWindowAndRenderer title
    maybe
        (return Nothing)
        ( \(win, rnd) -> do
            getCurrentDisplayMode >>= mapM (\dm -> return (win, rnd, dm))
        )
        mWinRnd
