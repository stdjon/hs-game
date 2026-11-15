{-# LANGUAGE OverloadedStrings #-}

module Editor.AppState where

import DB.Database
import DB.Schema
import Editor.Configuration
import Editor.Options
import TCP.Packet

import Control.Concurrent.STM (TChan, newTChanIO)
import Control.Monad (forM)
import Control.Monad.Logger (runNoLoggingT)
import Control.Monad.Trans.State.Lazy (StateT)
import Data.IORef (IORef, newIORef)
import Data.Int (Int32)
import Data.Sequence (Seq)
import qualified Data.Sequence as S
import Data.Text (Text)
import Data.Word (Word32)
import Database.Persist.Sql (runMigration)

data AppState = AppState {
    configuration :: Configuration,
    showDemo :: IORef Bool,
    maximized :: IORef Bool,
    executing :: IORef Bool,
    shouldQuit :: IORef Bool,
    gameValue :: IORef Int32,
    packetCount :: IORef Word32,
    userField :: IORef Text,
    logs :: IORef (Seq String),
    database :: DB,
    logFn :: String -> AppState',
    tcFromClient :: TChan Packet,
    tcToClient :: TChan Packet
}

type AppStateT' a = StateT AppState IO a
type AppState' = AppStateT' ()

createAppState :: Options -> (String -> AppState') -> IO (Maybe AppState)
createAppState opts guiLog = do
    mConfiguration <- readConfigFile (cfgpath opts)
    forM mConfiguration $ \config -> do
        showDemo' <- newIORef False
        maximized' <- newIORef (not $ windowed opts)
        executing' <- newIORef False
        shouldQuit' <- newIORef False
        gv <- newIORef 5
        pc <- newIORef 0
        uf <- newIORef ""
        logs' <- newIORef S.empty
        db' <- runNoLoggingT $ createDB (cfgDatabasePath config)
        runDB' db' $ runMigration migrateAll
        tcIn <- newTChanIO
        tcOut <- newTChanIO
        return $
            AppState {
                configuration = config,
                showDemo = showDemo',
                maximized = maximized',
                executing = executing',
                shouldQuit = shouldQuit',
                gameValue = gv,
                packetCount = pc,
                userField = uf,
                logs = logs',
                database = db',
                logFn = guiLog,
                tcFromClient = tcIn,
                tcToClient = tcOut
            }

destroyAppState :: AppState -> IO ()
destroyAppState appState = destroyDB $ database appState
