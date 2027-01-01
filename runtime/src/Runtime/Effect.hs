{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Effect where

import DB.Effect
import ECS.World
import Logic.Init
import Logic.Update
import NK
import Physics.Effect
import Render.Update
import Runtime.AppState
import Runtime.Configuration
import Runtime.Events
import Runtime.Options
import SDL.Events
import SDL.Font
import SDL.Gfx.Primitives
import SDL.Render
import SDL.Video

import Apecs.Effectful (ECS)
import qualified B2.MathTypes as B2
import qualified B2.Types as B2
import Control.Monad.Extra
import qualified Data.Text as T
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.State.Static.Shared (State, get, gets)
import GHC.Float (double2Float)
import Optics.Core ((%), (.~), (<&>), (^.))
import System.FilePath (takeExtension)

--

data CreateAppStateE :: Effect where
    CreateAppState :: Options -> CreateAppStateE m (Maybe AppState)

type instance DispatchOf CreateAppStateE = Dynamic

createAppState :: (CreateAppStateE :> es) => Options -> Eff es (Maybe AppState)
createAppState o = send $ CreateAppState o

runCreateAppStateE ::
    ( IOE :> es,
      ConfigurationE :> es,
      DBE :> es,
      EventsE :> es,
      FontE :> es,
      NKE :> es,
      PhysicsE :> es,
      VideoE :> es
    ) =>
    Eff (CreateAppStateE : es) a -> Eff es a
runCreateAppStateE = interpret $ \env -> \case
    CreateAppState o -> localSeqUnlift env $ const (createAppState' o)

--

data AppStateE :: Effect where
    DestroyAppState :: AppStateE m ()
    UpdateAppState :: AppStateE m Bool

type instance DispatchOf AppStateE = Dynamic

destroyAppState :: (AppStateE :> es) => Eff es ()
destroyAppState = send DestroyAppState

updateAppState :: (AppStateE :> es) => Eff es Bool
updateAppState = send UpdateAppState

runAppStateE ::
    ( IOE :> es,
      ECS ECSWorld :> es,
      DBE :> es,
      EventsE :> es,
      FontE :> es,
      NKE :> es,
      PhysicsE :> es,
      PrimitivesE :> es,
      RenderE :> es,
      State AppState :> es,
      VideoE :> es
    ) =>
    Eff (AppStateE : es) a -> Eff es a
runAppStateE = interpret $ \env -> \case
    DestroyAppState -> localSeqUnlift env $ const destroyAppState'
    UpdateAppState -> localSeqUnlift env $ const updateAppState'

--

createWorldDef :: (PhysicsE :> es) => GameDef -> Eff es B2.WorldDef
createWorldDef gameDef = do
    let g = gameDef ^. #worldDef % #gravity
        gravity = B2.Vec2 (double2Float $ g ^. #x) (double2Float $ g ^. #y)
    defaultWorldDef <&> #gravity .~ gravity

createAppState' ::
    ( ConfigurationE :> es,
      DBE :> es,
      EventsE :> es,
      FontE :> es,
      NKE :> es,
      PhysicsE :> es,
      VideoE :> es
    ) =>
    Options -> Eff es (Maybe AppState)
createAppState' opts = do
    mConf <- readConfigFile (cfgpath opts)
    mCmpts <- createAppStateComponents' "Game" opts mConf
    forM mCmpts $ \(win, rnd, dm, conf, gameDef) -> do
        evt <- createEventHolder
        (f, uf, ctx) <- createNK rnd
        worldDef <- createWorldDef gameDef
        w <- createWorld worldDef
        db <- createDB_ $ cfgDatabasePath conf
        return $
            AppState {
                asConfiguration = conf,
                asGameDef = gameDef,
                asWindow = win,
                asRenderer = rnd,
                asDisplayMode = dm,
                asEvents = evt,
                asNkFont = f,
                asNkUserFont = uf,
                asNkContext = ctx,
                asWorld = w,
                asDB = db,
                asFrameCount = 0,
                asPacketCount = 0,
                asLogicValue = 5,
                asShouldQuit = False
            }

destroyAppState' ::
    ( IOE :> es,
      DBE :> es,
      EventsE :> es,
      FontE :> es,
      NKE :> es,
      PhysicsE :> es,
      RenderE :> es,
      State AppState :> es,
      VideoE :> es
    ) =>
    Eff es ()
destroyAppState' = do
    as <- get
    liftIO $ putStrLn "destroying runtime…"
    destroyDB_ $ asDB as
    destroyWorld $ asWorld as
    nkDestroyContext $ asNkContext as
    nkDestroyUserFont $ asNkUserFont as
    closeFont $ asNkFont as
    destroyEventHolder $ asEvents as
    destroyRenderer $ asRenderer as
    destroyWindow $ asWindow as

updateAppState' ::
    ( IOE :> es,
      ECS ECSWorld :> es,
      EventsE :> es,
      NKE :> es,
      PhysicsE :> es,
      PrimitivesE :> es,
      RenderE :> es,
      State AppState :> es,
      VideoE :> es
    ) =>
    Eff es Bool
updateAppState' = do
    handleEvents
    logicUpdate logicCallbacks' (1 / 60) 4
    renderUpdate
    shouldQuit <- gets asShouldQuit
    return $ not shouldQuit

--

readGameDef' :: (ConfigurationE :> es) => FilePath -> Eff es (Maybe GameDef)
readGameDef' path = do
    case takeExtension path of
        ".bin" -> loadFile readGameDefBS
        ".yaml" -> loadFile readGameDefYAML
        _ -> return Nothing
  where
    loadFile f = do
        mGameDef <- f path
        case mGameDef of
            Just gameDef -> return $ Just gameDef
            Nothing -> return Nothing

createAppStateComponents' ::
    (ConfigurationE :> es, VideoE :> es) =>
    String ->
    Options ->
    Maybe Configuration ->
    Eff es (Maybe (Window, Renderer, DisplayMode, Configuration, GameDef))
createAppStateComponents' title opts mConf = do
    case mConf of
        Just conf -> do
            mGameDef <- readGameDef' $ T.unpack $ cfgGameDefPath conf
            case mGameDef of
                Just gameDef -> do
                    mWinRnd <- createWindowAndRenderer title 960 540 (not $ windowed opts)
                    maybe
                        (return Nothing)
                        ( \(win, rnd) -> do
                            getCurrentDisplayMode
                                >>= mapM (\dm -> return (win, rnd, dm, conf, gameDef))
                        )
                        mWinRnd
                Nothing -> return Nothing
        Nothing -> return Nothing

createNK ::
    (FontE :> es, NKE :> es) => Renderer -> Eff es (Font, NkUserFont, NkContext)
createNK rnd = do
    font <- openFont "assets/fonts/Roboto-Regular.ttf" 24
    userFont <-
        nkCreateUserFont 0 24 $ \_ _ cstr len -> do
            mSize <- runFontEffect $ getCStringSize font cstr len
            return $ case mSize of
                Just (w, _) -> fromIntegral w
                _ -> 1000
    ctx <- nkCreateContextDefault (Just userFont) (nkRenderCB rnd font)
    return (font, userFont, ctx)
  where
    runFontEffect = runEff . runFontE

logicCallbacks' ::
    (IOE :> es, ECS ECSWorld :> es, PhysicsE :> es, State AppState :> es) =>
    LogicCallbacks es
logicCallbacks' =
    LogicCallbacks {
        lcCallback1 = createPhysicsScene False,
        lcCallback2 = liftIO $ putStrLn "Click!"
    }
