{-# LANGUAGE OverloadedStrings #-}

module Editor.Windows.LogWindow where

import Editor.AppState
import Editor.Clipboard (setClipboardData)

import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy (get, gets)
import Data.Foldable (toList)
import Data.IORef (readIORef, writeIORef)
import Data.List (intercalate)
import qualified Data.Sequence as S
import qualified Data.Text as T
import DearImGui
import Foreign.C.String (withCStringLen)

clearLog :: AppState -> IO ()
clearLog appState = do
    let logRef = logs appState
    liftIO $ writeIORef logRef S.empty

copyLogStrings :: AppState -> IO ()
copyLogStrings appState = do
    let logRef = logs appState
    ls <- readIORef logRef
    let string = intercalate "\n" (toList ls) <> "\n"
    withCStringLen string $ uncurry setClipboardData

logWindow :: AppState'
logWindow = do
    logRef <- gets logs
    appState <- get
    liftIO $ do
        ls <- readIORef logRef
        withWindowOpen "Log" $ do
            button "Clear" >>= \clicked ->
                when clicked $ clearLog appState
            sameLine
            button "Copy" >>= \clicked ->
                when clicked $ copyLogStrings appState
            forM_ ls $ \l -> text (T.pack l)
