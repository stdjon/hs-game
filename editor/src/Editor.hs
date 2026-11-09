{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Editor (runEditor) where

import Editor.AppState
import Editor.Process
import Editor.Win32Clipboard (win32SetClipboardData)
import TCP.Server

import DearImGui
import DearImGui.OpenGL3
import qualified DearImGui.Raw as Raw
import DearImGui.Raw.Font
import DearImGui.Raw.Font.Config
import DearImGui.SDL
import DearImGui.SDL.OpenGL

import Graphics.GL
import SDL hiding (get)

import Control.Concurrent (forkIO)
import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Extra (ifM, whenM)
import Control.Monad.Managed
import Control.Monad.Trans.State.Lazy (evalStateT, get, gets)
import Data.Foldable (toList)
import Data.IORef (readIORef, writeIORef)
import Data.List (intercalate)
import qualified Data.Sequence as DS
import Data.Text (pack)
import Foreign.C.String (withCString, withCStringLen)
import Foreign.Ptr (nullPtr)
import System.Process (proc)

pattern GUI_LOG_LEN :: Int
pattern GUI_LOG_LEN = 64

guiLog :: String -> AppState'
guiLog l = do
    logRef <- gets logs
    ls <- liftIO $ readIORef logRef
    -- 'DS.drop dropCount' could be 'DS.takeR GUI_LOG_LEN' with containers 0.8.1
    let dropCount = DS.length ls - GUI_LOG_LEN
        newData = DS.drop dropCount $ ls DS.|> l
    liftIO $ writeIORef logRef newData

buildGame :: AppState -> IO ()
buildGame appState = do
    liftIO
        $ void
        $ forkIO
        $ createNewProcess
            (proc "cabal" ["build", "runtime"])
            guiLog
            "Building game!"
            "Build succeeded."
            "Build failed."
            appState

launchGame :: AppState -> IO ()
launchGame appState = do
    liftIO
        $ void
        $ forkIO
        $ createNewProcess
            (proc "cabal" ["exec", "runtime", "--", "--tcpclient"])
            guiLog
            "Launching game!"
            "Launch succeeded."
            "Launch failed."
            appState

loadFont :: String -> IO Font
loadFont path =
    withCString path $ \cstr ->
        addFontFromFileTTF cstr 24 $ FontConfig nullPtr

runEditor :: IO ()
runEditor = do
    -- Initialize SDL
    initializeAll

    mAppState <- newAppState "config.yaml"
    forM_ mAppState $ \appState ->
        runManaged $ do
            -- Create a window using SDL; as we're using OpenGL, we enable OpenGL too
            window <- do
                let title = "Game Editor"
                let config =
                        defaultWindow {
                            windowGraphicsContext = OpenGLContext defaultOpenGL,
                            windowResizable = True
                        }
                managed $ bracket (createWindow title config) destroyWindow
            setWindowMode window Maximized

            -- Create an OpenGL context
            glContext <- managed $ bracket (glCreateContext window) glDeleteContext
            -- Create an ImGui context
            _ <- managed $ bracket createContext destroyContext
            enableKeyboardNav
            Raw.addConfigFlags ImGuiConfigFlags_NavEnableGamepad

            -- Initialize ImGui's SDL2 backend
            managed_ $ bracket_ (sdl2InitForOpenGL window glContext) sdl2Shutdown
            -- Initialize ImGui's OpenGL backend
            managed_ $ bracket_ openGL3Init openGL3Shutdown

            liftIO $ do
                void serveTCP
                font <- loadFont "assets/fonts/FantasqueSansMono-Bold.ttf"
                evalStateT (mainLoop window font) appState

mainMenu :: Window -> AppState'
mainMenu window = do
    maximize <- gets maximized
    appState <- get
    liftIO $ do
        withMainMenuBarOpen $ do
            withMenuOpen "Game" $ do
                menuItem "Build" >>= \m ->
                    when m $ do
                        putStrLn "Build"
                        buildGame appState
                menuItem "Launch" >>= \m ->
                    when m $ do
                        putStrLn "Launch"
                        launchGame appState
            -- separator
            text "    "
            -- separator
            checkbox "Maximized" maximize >>= \change -> do
                when change $ do
                    windowMode' <- ifM (readIORef maximize) (return Maximized) (return Windowed)
                    setWindowMode window windowMode'

copyLogStrings :: DS.Seq String -> IO ()
copyLogStrings ls =
    let string = intercalate "\n" (toList ls) <> "\n"
    in -- TODO: would be nice to support non-Win32 systems here too…
       withCStringLen string $ uncurry win32SetClipboardData

logWindow :: AppState'
logWindow = do
    logRef <- gets logs
    liftIO $ do
        ls <- readIORef logRef
        withWindowOpen "Log" $ do
            button "Clear" >>= \clicked ->
                when clicked $ writeIORef logRef DS.empty
            sameLine
            button "Copy" >>= \clicked ->
                when clicked $ copyLogStrings ls
            forM_ ls $ \l -> text (pack l)

buttonsWindow :: AppState'
buttonsWindow = do
    appState <- get
    liftIO $ withWindowOpen "Controls" $ do
        button "Build" >>= \clicked ->
            when clicked $ buildGame appState
        sameLine
        button "Launch" >>= \clicked ->
            when clicked $ launchGame appState

mainLoop :: Window -> Font -> AppState'
mainLoop window font = unlessQuit $ do
    -- Tell ImGui we're starting a new frame
    openGL3NewFrame
    sdl2NewFrame

    pushFont font
    newFrame

    -- Build the GUI
    ref <- gets showDemo
    mainMenu window
    liftIO $ withFullscreen $ do
        whenM (beginPopupModal "My Modal Example") $ do
            text "Just an example of a modal."
            button "OK" >>= \clicked ->
                when clicked $ do
                    closeCurrentPopup
            endPopup
        -- Add a text widget
        text "" -- empty text widget under the main menu
        void $ checkbox "Show Demo" ref
        -- Show the ImGui demo window
        whenM (readIORef ref) showDemoWindow
        button "Show Modal" >>= \clicked ->
            when clicked $ openPopup "My Modal Example"
    logWindow
    buttonsWindow

    popFont

    -- Render
    glClear GL_COLOR_BUFFER_BIT
    render
    openGL3RenderDrawData =<< getDrawData

    glSwapWindow window
    mainLoop window font
  where
    -- Process the event loop
    unlessQuit action = do
        shouldQuit <- gotQuitEvent
        unless shouldQuit action

    gotQuitEvent = do
        ev <- pollEventWithImGui
        case ev of
            Nothing ->
                return False
            Just event ->
                (isQuit event ||) <$> gotQuitEvent

    isQuit event =
        eventPayload event == QuitEvent
