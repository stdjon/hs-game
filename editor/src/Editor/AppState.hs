module Editor.AppState where

import Editor.Configuration

import Control.Monad (forM)
import Control.Monad.Trans.State.Lazy (StateT)
import Data.IORef (IORef, newIORef)
import Data.Sequence (Seq)
import qualified Data.Sequence as DS

data AppState = AppState {
    configuration :: Configuration,
    showDemo :: IORef Bool,
    maximized :: IORef Bool,
    logs :: IORef (Seq String)
}

type AppState' = StateT AppState IO ()
type AppStateT' a = StateT AppState IO a

newAppState :: FilePath -> IO (Maybe AppState)
newAppState path = do
    mConfiguration <- readConfigFile path
    forM mConfiguration $ \config -> do
        showDemo' <- newIORef False
        maximized' <- newIORef True
        logs' <- newIORef DS.empty
        return $ AppState config showDemo' maximized' logs'
