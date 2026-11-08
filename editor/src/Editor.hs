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
import SDL hiding (get)

import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Exception (bracket, bracket_, catch)
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Extra (ifM, whenM)
import Control.Monad.IO.Class ()
import Control.Monad.Managed
import Control.Monad.Trans.State.Lazy (StateT, evalStateT, get, gets)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (pack, unpack)
import Data.Text.IO (hGetLine)
import Foreign.C.String (withCString)
import Foreign.Ptr (nullPtr)
import System.Exit (ExitCode (..))
import System.IO (Handle, hReady)
import System.IO.Error (isEOFError)
import System.Process (
    CreateProcess,
    ProcessHandle,
    StdStream (CreatePipe),
    createProcess,
    getProcessExitCode,
    proc,
    std_err,
    std_out,
 )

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

guiLog :: String -> AppState'
guiLog l = do
    logRef <- gets logs
    ls <- liftIO $ readIORef logRef
    let newData = take 64 $ l : ls
    liftIO $ writeIORef logRef newData

myHReady :: Handle -> AppStateT' Bool
myHReady h = liftIO $ catch (hReady h) $ do
    \e -> if isEOFError e then return False else ioError e

getLines :: Handle -> AppState'
getLines h = do
    ready <- myHReady h
    when ready $ do
        line <- liftIO $ hGetLine h
        guiLog $ unpack line
        getLines h

manageProc :: ProcessHandle -> Handle -> Handle -> AppStateT' ExitCode
manageProc h out err = do
    getLines out
    getLines err
    appState <- get
    liftIO $
        getProcessExitCode h
            >>= maybe
                ( do
                    threadDelay 250000
                    evalStateT (manageProc h out err) appState
                )
                return

createNewProcess :: CreateProcess -> String -> String -> String -> AppState'
createNewProcess prc startStr successStr failStr = do
    guiLog startStr
    (_i, o, e, h) <-
        liftIO $
            createProcess
                prc {
                    std_err = CreatePipe,
                    std_out = CreatePipe
                }
    case (o, e) of
        (Just out, Just err) -> do
            result <- manageProc h out err
            let success = result == ExitSuccess
            guiLog $ if success then successStr else failStr
        _ -> return ()

createNewProcess' ::
    CreateProcess -> String -> String -> String -> AppState -> IO ()
createNewProcess' prc startStr successStr failStr appState =
    liftIO $
        evalStateT (createNewProcess prc startStr successStr failStr) appState

buildGame :: AppStateT' ThreadId
buildGame = do
    appState <- get
    liftIO
        $ forkIO
        $ createNewProcess'
            (proc "cabal" ["build", "runtime"])
            "Building game!"
            "Build succeeded."
            "Build failed."
            appState

launchGame :: AppStateT' ThreadId
launchGame = do
    appState <- get
    liftIO
        $ forkIO
        $ createNewProcess'
            (proc "cabal" ["exec", "runtime", "--", "--tcpclient"])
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
    liftIO $ do
        ls <- readIORef logRef
        withWindowOpen "Log" $ do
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
