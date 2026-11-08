{-# LANGUAGE OverloadedStrings #-}

module Editor (runEditor) where

import DearImGui
import DearImGui.Internal.Text (pack)
import DearImGui.OpenGL3
import qualified DearImGui.Raw as Raw
import DearImGui.Raw.Font
import DearImGui.Raw.Font.Config
import DearImGui.SDL
import DearImGui.SDL.OpenGL

import Graphics.GL
import SDL hiding (get)

import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Extra (ifM, whenM)
import Control.Monad.IO.Class ()
import Control.Monad.Managed
import Control.Monad.Trans.State.Lazy (StateT, evalStateT, get, gets)
import Data.IORef (IORef, newIORef, readIORef)
import Foreign.C.String (withCString)
import Foreign.Ptr (nullPtr)

data AppState = AppState {
    showDemo :: IORef Bool,
    maximized :: IORef Bool,
    logs :: IORef [String]
}

newAppState :: IO AppState
newAppState = do
    showDemo' <- newIORef False
    maximized' <- newIORef True
    logs' <- newIORef ["a", "b", "c", "d", "e"]
    return $ AppState showDemo' maximized' logs'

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

mainMenu :: Window -> StateT AppState IO ()
mainMenu window = do
    maximize <- gets maximized
    liftIO $ do
        withMainMenuBarOpen $ do
            withMenuOpen "Game" $ do
                menuItem "Build" >>= \m ->
                    when m $ putStrLn "Build"
                menuItem "Launch" >>= \m ->
                    when m $ putStrLn "Launch"
            -- separator
            text "    "
            -- separator
            checkbox "Maximized" maximize >>= \change -> do
                when change $ do
                    windowMode' <- ifM (readIORef maximize) (return Maximized) (return Windowed)
                    setWindowMode window windowMode'

logWindow :: StateT AppState IO ()
logWindow = do
    logRef <- gets logs
    liftIO $ do
        ls <- readIORef logRef
        withWindowOpen "Log" $ do
            forM_ ls $ \l ->
                text (pack l)

mainLoop :: Window -> Font -> StateT AppState IO ()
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
