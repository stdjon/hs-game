module Editor.AppState where

import DB.Database
import DB.Schema
import Editor.Configuration
import Editor.Options

import Control.Monad (forM)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Trans.State.Lazy (StateT)
import Data.IORef (IORef, newIORef)
import Data.Sequence (Seq)
import qualified Data.Sequence as S
import Database.Persist.Sql (runMigration)

data AppState = AppState {
    configuration :: Configuration,
    showDemo :: IORef Bool,
    maximized :: IORef Bool,
    logs :: IORef (Seq String),
    database :: DB,
    logFn :: String -> AppState'
}

type AppStateT' a = StateT AppState IO a
type AppState' = AppStateT' ()

newAppState :: Options -> (String -> AppState') -> IO (Maybe AppState)
newAppState opts guiLog = do
    mConfiguration <- readConfigFile (cfgpath opts)
    forM mConfiguration $ \config -> do
        showDemo' <- newIORef False
        maximized' <- newIORef (not $ windowed opts)
        logs' <- newIORef S.empty
        db' <- runNoLoggingT $ createDB (cfgDatabasePath config)
        runDB' db' $ runMigration migrateAll
        return $ AppState config showDemo' maximized' logs' db' guiLog

closeAppState :: AppState -> IO ()
closeAppState appState = destroyDB $ database appState
