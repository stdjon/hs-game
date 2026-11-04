{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Effect where

import Logic.Update
import NK
import Render.Update
import Runtime.Configuration
import Runtime.Events
import Runtime.Options
import Runtime.Types
import SDL.Events
import SDL.Font
import SDL.Render
import SDL.Video

import Control.Monad.Extra
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.State.Static.Local

--

data CreateRuntimeE :: Effect where
    CreateRuntime :: Options -> CreateRuntimeE m (Maybe Runtime)

type instance DispatchOf CreateRuntimeE = Dynamic

createRuntime :: (CreateRuntimeE :> es) => Options -> Eff es (Maybe Runtime)
createRuntime o = send $ CreateRuntime o

runCreateRuntimeE ::
    (ConfigurationE :> es, EventsE :> es, FontE :> es, NKE :> es, VideoE :> es) =>
    Eff (CreateRuntimeE : es) a -> Eff es a
runCreateRuntimeE = interpret $ \env -> \case
    CreateRuntime o -> localSeqUnlift env $ const (createRuntime' o)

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
    ( IOE :> es,
      EventsE :> es,
      FontE :> es,
      NKE :> es,
      RenderE :> es,
      State Runtime :> es,
      VideoE :> es
    ) =>
    Eff (RuntimeE : es) a -> Eff es a
runRuntimeE = interpret $ \env -> \case
    DestroyRuntime -> localSeqUnlift env $ const destroyRuntime'
    UpdateRuntime -> localSeqUnlift env $ const updateRuntime'

--

createRuntime' ::
    (ConfigurationE :> es, EventsE :> es, FontE :> es, NKE :> es, VideoE :> es) =>
    Options -> Eff es (Maybe Runtime)
createRuntime' opts = do
    mConf <- readConfigFile (cfgpath opts)
    mWinRndDM <- createWindowRendererDisplayMode' "Game" opts mConf
    forM mWinRndDM $ \(win, rnd, dm, conf) -> do
        evt <- createEventHolder
        (f, uf, ctx) <- createNK rnd
        return $
            Runtime {
                rtConfiguration = conf,
                rtWindow = win,
                rtRenderer = rnd,
                rtDisplayMode = dm,
                rtEvents = evt,
                rtNkFont = f,
                rtNkUserFont = uf,
                rtNkContext = ctx,
                rtRenderUpdateCount = 0,
                rtLogicValue = 5,
                rtShouldQuit = False
            }

destroyRuntime' ::
    ( IOE :> es,
      EventsE :> es,
      FontE :> es,
      NKE :> es,
      RenderE :> es,
      State Runtime :> es,
      VideoE :> es
    ) =>
    Eff es ()
destroyRuntime' = do
    rt <- get
    liftIO $ putStrLn $ "destroying runtime…"
    nkDestroyContext $ rtNkContext rt
    nkDestroyUserFont $ rtNkUserFont rt
    closeFont $ rtNkFont rt
    destroyEventHolder $ rtEvents rt
    destroyRenderer $ rtRenderer rt
    destroyWindow $ rtWindow rt

updateRuntime' ::
    ( IOE :> es,
      EventsE :> es,
      NKE :> es,
      RenderE :> es,
      State Runtime :> es,
      VideoE :> es
    ) =>
    Eff es Bool
updateRuntime' = do
    handleEvents
    logicUpdate logicCallbacks'
    renderUpdate
    shouldQuit <- gets rtShouldQuit
    return $ not shouldQuit

--

createWindowRendererDisplayMode' ::
    (VideoE :> es) =>
    String ->
    Options ->
    Maybe Configuration ->
    Eff es (Maybe (Window, Renderer, DisplayMode, Configuration))
createWindowRendererDisplayMode' title opts mConf = do
    case mConf of
        Just conf -> do
            mWinRnd <- createWindowAndRenderer title 960 540 (not $ windowed opts)
            maybe
                (return Nothing)
                ( \(win, rnd) -> do
                    getCurrentDisplayMode >>= mapM (\dm -> return (win, rnd, dm, conf))
                )
                mWinRnd
        Nothing -> return Nothing

createNK ::
    (FontE :> es, NKE :> es) => Renderer -> Eff es (Font, NkUserFont, NkContext)
createNK rnd = do
    font <- openFont "assets/fonts/Roboto-Regular.ttf" 24
    userFont <-
        nkCreateUserFont 0 24 $ \_ _ cstr len -> do
            mSize <- runEff $ runFontE $ getCStringSize font cstr len
            return $ case mSize of
                Just (w, _) -> fromIntegral w
                _ -> 1000
    ctx <- nkCreateContextDefault (Just userFont) (nkRenderCB rnd font)
    return (font, userFont, ctx)

logicCallbacks' :: (IOE :> es) => LogicCallbacks es
logicCallbacks' =
    LogicCallbacks {
        lcCallback1 = liftIO $ putStrLn "Click1!",
        lcCallback2 = liftIO $ putStrLn "Click2!"
    }
