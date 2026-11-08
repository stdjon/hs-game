{-# LANGUAGE OverloadedStrings #-}

module Editor (runEditor) where

import DearImGui
import DearImGui.OpenGL3
import qualified DearImGui.Raw as Raw
import DearImGui.Raw.Font
import DearImGui.Raw.Font.Config
import DearImGui.SDL
import DearImGui.SDL.OpenGL

import Graphics.GL
import SDL

import Control.Exception (bracket, bracket_)
import Control.Monad (unless, void, when)
import Control.Monad.Extra (whenM)
import Control.Monad.IO.Class ()
import Control.Monad.Managed
import Control.Monad.Trans.State.Lazy (StateT, evalStateT, gets)
import Data.IORef (IORef, newIORef, readIORef)
import Foreign.C.String (withCString)
import Foreign.Ptr (nullPtr)

newtype AppState = AppState {
    showDemo :: IORef Bool
}

loadFont :: String -> IO Font
loadFont path =
    withCString path $ \cstr ->
        addFontFromFileTTF cstr 30 $ FontConfig nullPtr

runEditor :: IO ()
runEditor = do
    -- Initialize SDL
    initializeAll

    runManaged $ do
        -- Create a window using SDL; as we're using OpenGL, we enable OpenGL too
        window <- do
            let title = "Hello, Dear ImGui!"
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
            ioref <- newIORef False
            let appState = AppState ioref
            font <- loadFont "assets/fonts/FantasqueSansMono-Bold.ttf"
            evalStateT (mainLoop window font) appState

mainLoop :: Window -> Font -> StateT AppState IO ()
mainLoop window font = unlessQuit $ do
    -- Tell ImGui we're starting a new frame
    openGL3NewFrame
    sdl2NewFrame

    pushFont font
    newFrame

    -- Build the GUI
    ref <- gets showDemo
    liftIO $ withFullscreen $ do
        withMainMenuBarOpen $ do
            withMenuOpen "File" $ do
                menuItem "New…" >>= \m ->
                    when m $ putStrLn  "New…"
                menuItem "Open…" >>= \m ->
                    when m $ putStrLn  "Open…"
            withMenuOpen "Edit" $ do
                menuItem "Cut" >>= \m ->
                    when m $ putStrLn  "Cut"
                menuItem "Copy" >>= \m ->
                    when m $ putStrLn  "Copy"
                menuItem "Paste" >>= \m ->
                    when m $ putStrLn  "Paste"

        -- Add a text widget
        text "" -- empty text widget under the main menu
        text "Hello, ImGui!"

        -- Add a button widget, and call 'putStrLn ' when it's clicked
        button "Clickety Click" >>= \clicked ->
            when clicked $ liftIO $ putStrLn  "Ow!"

        void $ checkbox "Show Demo" ref
        -- Show the ImGui demo window
        whenM (readIORef ref) showDemoWindow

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

