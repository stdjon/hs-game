{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeApplications #-}

module Editor (runEditor) where

import DB.Database
import DB.Schema
import Editor.AppState
import Editor.Configuration
import Editor.Options
import Editor.Process
import Editor.Win32Clipboard (win32SetClipboardData)
import TCP.Packet
import TCP.Server

import DearImGui
import DearImGui.OpenGL3 (
    openGL3Init,
    openGL3NewFrame,
    openGL3RenderDrawData,
    openGL3Shutdown,
 )
import DearImGui.Raw (addConfigFlags)
import DearImGui.Raw.Font (addFontFromFileTTF)
import DearImGui.Raw.Font.Config (FontConfig (..))
import DearImGui.SDL (pollEventWithImGui, sdl2NewFrame, sdl2Shutdown)
import DearImGui.SDL.OpenGL (sdl2InitForOpenGL)

import Graphics.GL (pattern GL_COLOR_BUFFER_BIT, glClear)
import SDL (
    EventPayload (..),
    Window,
    WindowGraphicsContext (..),
    WindowMode (..),
    createWindow,
    defaultOpenGL,
    defaultWindow,
    destroyWindow,
    eventPayload,
    glCreateContext,
    glDeleteContext,
    glSwapWindow,
    initializeAll,
    setWindowMode,
    windowGraphicsContext,
    windowResizable,
 )

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (atomically, tryReadTChan, writeTChan)
import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, void, when)
import Control.Monad.Extra (ifM, unlessM, whenM)
import Control.Monad.Managed
import Control.Monad.Trans.Reader (runReaderT)
import Control.Monad.Trans.State.Lazy (evalStateT, get, gets)
import Data.Bits ((.|.))
import Data.Foldable (toList)
import Data.IORef (readIORef, writeIORef)
import Data.List (intercalate)
import qualified Data.Sequence as S
import Data.Text (Text, pack)
import Database.Esqueleto.Experimental (
    Value,
    from,
    select,
    table,
    unValue,
    (^.),
 )
import Foreign.C.String (withCString, withCStringLen)
import Foreign.Ptr (nullPtr)
import Options.Applicative
import System.Process (proc)

pattern GUI_LOG_LEN :: Int
pattern GUI_LOG_LEN = 64

guiLog :: String -> AppState'
guiLog l = do
    logRef <- gets logs
    ls <- liftIO $ readIORef logRef
    -- 'DS.drop dropCount' could be 'DS.takeR GUI_LOG_LEN' with containers 0.8.1
    let dropCount = S.length ls - GUI_LOG_LEN
        newData = S.drop dropCount $ ls S.|> l
    liftIO $ writeIORef logRef newData

clearLog :: AppState -> IO ()
clearLog appState = do
    let logRef = logs appState
    liftIO $ writeIORef logRef S.empty

setShouldQuit :: AppState -> IO ()
setShouldQuit appState = do
    liftIO $ writeIORef (shouldQuit appState) True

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
        createNewProcess
            (proc "cabal" ["exec", "runtime", "--", "--tcpclient"])
            "Launching game!"
            "Launch succeeded."
            "Launch failed."
            appState

runPacketServer :: AppState -> IO ()
runPacketServer appState = do
    let fromClient = tcFromClient appState
        toClient = tcToClient appState
    _thId <- serveTCP fromClient toClient
    atomically $ writeTChan toClient $ PingPacket 0
    void $ forkIO $ loop fromClient toClient
  where
    loop fromClient' toClient' = do
        mPacketIn <- atomically $ tryReadTChan fromClient'
        case mPacketIn of
            Just packet@(PongPacket n) -> do
                putStrLn $ "Server got " <> show packet
                atomically $ writeTChan toClient' $ PingPacket n
            _ -> return ()
        threadDelay 250000
        loop fromClient' toClient'

loadFont :: String -> IO Font
loadFont path =
    withCString path $ \cstr ->
        addFontFromFileTTF cstr 24 $ FontConfig nullPtr

runEditor :: IO ()
runEditor = do
    runEditor' =<< execParser optsInfo
  where
    optsInfo =
        info
            (options <**> helper)
            ( fullDesc
                <> progDesc "Game Editor"
                <> header "A game editor."
            )

runEditor' :: Options -> IO ()
runEditor' opts = do
    initializeAll
    mAppState <- createAppState opts guiLog
    forM_ mAppState $ \appState ->
        runManaged $ do
            window <- createWindow' (windowed opts)
            glContext <- createContexts window
            initBackends window glContext
            liftIO $ do
                runPacketServer appState
                font <- loadFont "assets/fonts/FantasqueSansMono-Bold.ttf"
                flip evalStateT appState $ mainLoop window font
                destroyAppState appState
  where
    createWindow' windowed' = do
        window <- do
            let title = "Game Editor"
            let config =
                    defaultWindow {
                        windowGraphicsContext = OpenGLContext defaultOpenGL,
                        windowResizable = True
                    }
            managed $ bracket (createWindow title config) destroyWindow
        setWindowMode window (if windowed' then Windowed else Maximized)
        return window

    createContexts wnd = do
        glContext <- managed $ bracket (glCreateContext wnd) glDeleteContext
        void $ managed $ bracket createContext destroyContext
        enableKeyboardNav
        addConfigFlags ImGuiConfigFlags_NavEnableGamepad
        return glContext

    initBackends wnd glC = do
        managed_ $ bracket_ (sdl2InitForOpenGL wnd glC) sdl2Shutdown
        managed_ $ bracket_ openGL3Init openGL3Shutdown

mainMenu :: Window -> AppState'
mainMenu window = do
    maximize <- gets maximized
    appState <- get
    liftIO $ do
        withMainMenuBarOpen $ do
            withMenuOpen "File" $ do
                menuItem "Quit     *F4" >>= \m ->
                    when m $ setShouldQuit appState
            withMenuOpen "Game" $ do
                menuItem "Build     ^B" >>= \m ->
                    when m $ buildGame appState
                menuItem "Launch    ^L" >>= \m ->
                    when m $ launchGame appState
            withMenuOpen "Log" $ do
                menuItem "Clear     ^K" >>= \m ->
                    when m $ clearLog appState
                menuItem "Copy      ^C" >>= \m ->
                    when m $ copyLogStrings appState
            -- separator
            text "    "
            -- separator
            checkbox "Maximized" maximize >>= \change -> do
                when change $ do
                    windowMode' <- ifM (readIORef maximize) (return Maximized) (return Windowed)
                    setWindowMode window windowMode'

copyLogStrings :: AppState -> IO ()
copyLogStrings appState = do
    let logRef = logs appState
    ls <- readIORef logRef
    let string = intercalate "\n" (toList ls) <> "\n"
    -- TODO: would be nice to support non-Win32 systems here too…
    withCStringLen string $ uncurry win32SetClipboardData

keyboardShortcuts :: AppState'
keyboardShortcuts = do
    let (ImGuiKey ctrl) = ImGuiMod_Ctrl
        (ImGuiKey keyb) = ImGuiKey_B
        (ImGuiKey keyc) = ImGuiKey_C
        (ImGuiKey keyk) = ImGuiKey_K
        (ImGuiKey keyl) = ImGuiKey_L
        ctrl_b = (fromIntegral $ ctrl .|. fromIntegral keyb) :: Int
        ctrl_c = (fromIntegral $ ctrl .|. fromIntegral keyc) :: Int
        ctrl_k = (fromIntegral $ ctrl .|. fromIntegral keyk) :: Int
        ctrl_l = (fromIntegral $ ctrl .|. fromIntegral keyl) :: Int
    appState <- get
    liftIO $ do
        shortcut
            ctrl_b
            ImGuiInputFlags_RouteAlways
            >>= \pressed -> do when pressed (buildGame appState)
        shortcut
            ctrl_l
            ImGuiInputFlags_RouteAlways
            >>= \pressed -> do when pressed (launchGame appState)
        shortcut
            ctrl_k
            ImGuiInputFlags_RouteAlways
            >>= \pressed -> do when pressed (clearLog appState)
        shortcut
            ctrl_c
            ImGuiInputFlags_RouteAlways
            >>= \pressed -> do when pressed (copyLogStrings appState)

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
            forM_ ls $ \l -> text (pack l)

dbWindow :: AppState'
dbWindow = do
    dbpath <- cfgDatabasePath <$> gets configuration
    db <- gets database
    liftIO $
        flip runReaderT db $
            withWindowOpen "DB" $ do
                text $ "DB: " <> dbpath
                sql <- runDB query
                forM_ sql $ \v ->
                    bulletText (unValue v)
  where
    query :: DBAction [Value Text]
    query = select $ do
        users <- from $ table @Users
        return $ users ^. UsersName

buttonsWindow :: AppState'
buttonsWindow = do
    disabled' <- gets executing
    appState <- get
    liftIO $ withWindowOpen "Controls" $ do
        withDisabled disabled' $ do
            button "Build" >>= \clicked ->
                when clicked $ buildGame appState
            sameLine
            button "Launch" >>= \clicked ->
                when clicked $ launchGame appState

mainLoop :: Window -> Font -> AppState'
mainLoop window font = unlessM gotQuitEvent $ do
    startFrame
    ref <- gets showDemo
    mainMenu window
    keyboardShortcuts
    liftIO $ do
        withFullscreen $ do
            whenM (beginPopupModal "My Modal Example") $ do
                text "Just an example of a modal."
                button "OK" >>= \clicked ->
                    when clicked $ do
                        closeCurrentPopup
                endPopup
            text "" -- empty text widget under the main menu
            void $ checkbox "Show Demo" ref
            whenM (readIORef ref) showDemoWindow
            button "Show Modal" >>= \clicked ->
                when clicked $ openPopup "My Modal Example"
    logWindow
    dbWindow
    buttonsWindow
    finishFrame
  where
    startFrame = do
        openGL3NewFrame
        sdl2NewFrame
        pushFont font
        newFrame

    finishFrame = do
        popFont
        glClear GL_COLOR_BUFFER_BIT
        render
        openGL3RenderDrawData =<< getDrawData
        glSwapWindow window
        mainLoop window font

    gotQuitEvent = do
        ev <- pollEventWithImGui
        case ev of
            Nothing ->
                gets shouldQuit >>= liftIO . readIORef
            Just event ->
                (isQuit event ||) <$> gotQuitEvent

    isQuit event =
        eventPayload event == QuitEvent
