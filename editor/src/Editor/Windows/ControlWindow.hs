{-# LANGUAGE OverloadedStrings #-}

module Editor.Windows.ControlWindow where

import Editor.AppState
import Editor.Process
import TCP.Packet

import Control.Concurrent.STM (atomically, writeTChan)
import Control.Monad (when)
import Control.Monad.Extra (unlessM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy (get, gets)
import Data.IORef (readIORef, writeIORef)
import DearImGui
import System.Process (proc)

buildGame :: AppState -> IO ()
buildGame appState = do
    unlessM (readIORef $ executing appState) $ do
        writeIORef (executing appState) True
        createNewProcess
            (proc "cabal" ["build", "runtime"])
            "Building game!"
            "Build succeeded."
            "Build failed."
            appState

launchGame :: AppState -> IO ()
launchGame appState = do
    unlessM (readIORef $ executing appState) $ do
        writeIORef (executing appState) True
        atomically $ writeTChan (tcToClient appState) $ PingPacket 0
        createNewProcess
            (proc "cabal" ["exec", "runtime", "--", "--tcpclient"])
            "Launching game!"
            "Launch succeeded."
            "Launch failed."
            appState

controlWindow :: AppState'
controlWindow = do
    disabled' <- gets executing
    appState <- get
    liftIO $ withWindowOpen "Controls" $ do
        withDisabled disabled' $ do
            button "Build" >>= \clicked ->
                when clicked $ buildGame appState
            sameLine
            button "Launch" >>= \clicked ->
                when clicked $ launchGame appState
