module Editor.AppState where

import DB.Database
import DB.Schema
import Editor.Configuration
import Editor.Options
import TCP.Packet

import Control.Concurrent.STM (TChan, atomically, newTChan)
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
    logFn :: String -> AppState',
    pcIn :: TChan Packet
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
        pc <- atomically newTChan
        return $ AppState config showDemo' maximized' logs' db' guiLog pc

closeAppState :: AppState -> IO ()
closeAppState appState = destroyDB $ database appState
