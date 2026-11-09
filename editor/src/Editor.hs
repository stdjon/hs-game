{-# LANGUAGE OverloadedStrings #-}

module Editor (runEditor) where

import Editor.AppState
import Editor.Process

import DearImGui
import DearImGui.OpenGL3
import qualified DearImGui.Raw as Raw
import DearImGui.Raw.Font
import DearImGui.Raw.Font.Config
import DearImGui.SDL
import DearImGui.SDL.OpenGL

import Graphics.GL
import SDL hiding (get)

import Control.Concurrent (ThreadId, forkIO)
import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Extra (ifM, whenM)
import Control.Monad.IO.Class ()
import Control.Monad.Managed
import Control.Monad.Trans.State.Lazy (evalStateT, get, gets)
import Data.IORef (readIORef, writeIORef)
import Data.Text (pack)
import Foreign.C.String (withCString)
import Foreign.Ptr (nullPtr)
import System.Process (proc)

guiLog :: String -> AppState'
guiLog l = do
    logRef <- gets logs
    ls <- liftIO $ readIORef logRef
    let newData = take 64 $ l : ls
    liftIO $ writeIORef logRef newData

buildGame :: AppStateT' ThreadId
buildGame = do
    appState <- get
    liftIO
        $ forkIO
        $ createNewProcess
            (proc "cabal" ["build", "runtime"])
            guiLog
            "Building game!"
            "Build succeeded."
            "Build failed."
            appState

launchGame :: AppStateT' ThreadId
launchGame = do
    appState <- get
    liftIO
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
            appState <- newAppState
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
                        void $ evalStateT buildGame appState
                menuItem "Launch" >>= \m ->
                    when m $ do
                        putStrLn "Launch"
                        void $ evalStateT launchGame appState
            -- separator
            text "    "
            -- separator
            checkbox "Maximized" maximize >>= \change -> do
                when change $ do
                    windowMode' <- ifM (readIORef maximize) (return Maximized) (return Windowed)
                    setWindowMode window windowMode'

logWindow :: AppState'
logWindow = do
    logRef <- gets logs
    appState <- get
    liftIO $ do
        ls <- readIORef logRef
        withWindowOpen "Log" $ do
            button "Clear" >>= \clicked ->
                when clicked $ writeIORef logRef []
            sameLine
            button "Build" >>= \clicked ->
                when clicked $ void $ evalStateT buildGame appState
            sameLine
            button "Launch" >>= \clicked ->
                when clicked $ void $ evalStateT launchGame appState
            forM_ (reverse ls) $ \l -> text (pack l)

mainLoop :: Window -> Font -> AppState'
mainLoop window font = unlessQuit $ do
    -- Tell ImGui we're starting a new frame
    openGL3NewFrame
    sdl2NewFrame

    pushFont font
    newFrame

    -- Build the GUI
    ref <- gets showDemo
    appState <- get
    liftIO $ withFullscreen $ do
        evalStateT (mainMenu window) appState
        -- Add a text widget
        text "" -- empty text widget under the main menu
        text "Game Editor"

        -- Add a button widget, and call 'putStrLn ' when it's clicked
        -- button "Clickety Click" >>= \clicked ->
        -- when clicked $ putStrLn "Ow!"

        void $ checkbox "Show Demo" ref
        -- Show the ImGui demo window
        whenM (readIORef ref) showDemoWindow
    logWindow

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
