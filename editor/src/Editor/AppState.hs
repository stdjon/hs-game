module Editor.AppState where

import Control.Monad.Trans.State.Lazy (StateT)
import Data.IORef (IORef, newIORef)

data AppState = AppState {
    showDemo :: IORef Bool,
    maximized :: IORef Bool,
    logs :: IORef [String]
}

type AppState' = StateT AppState IO ()
type AppStateT' a = StateT AppState IO a

newAppState :: IO AppState
newAppState = do
    showDemo' <- newIORef False
    maximized' <- newIORef True
    logs' <- newIORef []
    return $ AppState showDemo' maximized' logs'
