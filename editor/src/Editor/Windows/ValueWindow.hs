{-# LANGUAGE OverloadedStrings #-}

module Editor.Windows.ValueWindow where

import Editor.AppState
import TCP.Packet

import Control.Concurrent.STM (atomically, writeTChan)
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy (get, gets)
import Data.IORef (readIORef)
import DearImGui

setValue :: AppState -> IO ()
setValue appState = do
    gv <- readIORef $ gameValue appState
    let n = fromIntegral gv
    atomically $ writeTChan (tcToClient appState) (SetValuePacket n)

valueWindow :: AppState'
valueWindow = do
    appState <- get
    gv <- gets gameValue
    liftIO $ withWindowOpen "Value" $ do
        void $ inputInt "##" gv 0 100
        sameLine
        button "Set" >>= \clicked ->
            when clicked $ setValue appState
