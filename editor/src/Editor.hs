{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Editor (runEditor) where

import Editor.AppState
import Editor.KeyboardShortcuts
import Editor.Options
import Editor.Platform
import Editor.Windows.ControlWindow
import Editor.Windows.DBWindow
import Editor.Windows.LogWindow
import Editor.Windows.ValueWindow
import Persist.Bin
import TCP.Packet
import TCP.Server

import DearImGui
import DearImGui.OpenGL2 (
    openGL2Init,
    openGL2NewFrame,
    openGL2RenderDrawData,
    openGL2Shutdown,
 )
import DearImGui.Raw (addConfigFlags)
import DearImGui.Raw.Font (addFontFromFileTTF)
import DearImGui.Raw.Font.Config (FontConfig (..))
import DearImGui.SDL (pollEventWithImGui, sdl2NewFrame, sdl2Shutdown)
import DearImGui.SDL.OpenGL (sdl2InitForOpenGL)

import Graphics.GL (glClear, pattern GL_COLOR_BUFFER_BIT)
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
import Control.Concurrent.STM (atomically, readTChan, writeTChan)
import Control.Exception (bracket, bracket_, finally)
import Control.Monad (forM_, void, when)
import Control.Monad.Extra (ifM, unlessM, whenM)
import Control.Monad.Managed
import Control.Monad.Trans.State.Lazy (evalStateT, get, gets)
import Data.IORef (readIORef, writeIORef)
import qualified Data.Sequence as S
import qualified Data.Text as T
import Foreign.C.String (withCString)
import Foreign.Ptr (nullPtr)
import Options.Applicative

pattern GUI_LOG_LEN :: Int
pattern GUI_LOG_LEN = 64

-- available in containers 0.8.1
takeR :: Int -> S.Seq a -> S.Seq a
takeR n s = S.drop (S.length s - n) s

guiLog :: String -> AppState'
guiLog l = do
    logRef <- gets logs
    ls <- liftIO $ readIORef logRef
    let newData = takeR GUI_LOG_LEN $ ls S.|> l
    liftIO $ writeIORef logRef newData

setShouldQuit :: AppState -> IO ()
setShouldQuit appState = do
    liftIO $ writeIORef (shouldQuit appState) True

runPacketServer :: AppState -> IO ()
runPacketServer appState = do
    let fromClient = tcFromClient appState
        toClient = tcToClient appState
    _thId <- serveTCP fromClient toClient
    void $ forkIO $ loop fromClient toClient
  where
    loop fromClient' toClient' = do
        packetIn <- atomically $ readTChan fromClient'
        case packetIn of
            PongPacket n -> do
                writeIORef (packetCount appState) n
                atomically $ writeTChan toClient' $ PingPacket n
            _ -> return ()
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
    persistTest
    initializeAll
    mAppState <- createAppState opts guiLog
    forM_ mAppState $ \appState ->
        finally
            ( do
                runManaged $ do
                    window <- createWindow' (windowed opts)
                    glContext <- createContexts window
                    initBackends window glContext
                    liftIO $ do
                        runPacketServer appState
                        font <- loadFont "assets/fonts/DejaVuSansMono-Bold.ttf"
                        flip evalStateT appState $ mainLoop window font
            )
            (destroyAppState appState)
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
        managed_ $ bracket_ openGL2Init openGL2Shutdown

mainMenu :: Window -> AppState'
mainMenu window = do
    maximize <- gets maximized
    pc <- gets packetCount >>= liftIO . readIORef
    appState <- get
    liftIO $ do
        withMainMenuBarOpen $ do
            withMenuOpen "File" $ do
                q <- quit
                menuItem q >>= \m ->
                    when m $ setShouldQuit appState
            withMenuOpen "Game" $ do
                bu <- menuText "Build     " "B"
                menuItem bu >>= \m ->
                    when m $ buildGame appState
                la <- menuText "Launch    " "L"
                menuItem la >>= \m ->
                    when m $ launchGame appState
            withMenuOpen "Log" $ do
                cl <- menuText "Clear     " "K"
                menuItem cl >>= \m ->
                    when m $ clearLog appState
                co <- menuText "Copy      " "C"
                menuItem co >>= \m ->
                    when m $ copyLogStrings appState
            -- separator
            text "    "
            text $ T.pack $ show pc
            text "    "
            text =<< (T.pack <$> getPlatform)
            text "    "
            -- separator
            checkbox "Maximized" maximize >>= \change -> do
                when change $ do
                    windowMode' <- ifM (readIORef maximize) (return Maximized) (return Windowed)
                    setWindowMode window windowMode'
  where
    isMacOS = do
        platform <- getPlatform
        return $ platform == "MacOS"
    quit = do
        mac <- isMacOS
        return $ if mac then "Quit      ⌘Q" else "Quit     *F4"
    menuText s k = do
        mac <- isMacOS
        let char = if mac then "⌘" else "^"
        return $ T.append s $ T.append char k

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
    controlWindow
    valueWindow
    liftIO $ threadDelay 100000
    finishFrame
  where
    startFrame = do
        openGL2NewFrame
        sdl2NewFrame
        pushFont font
        newFrame

    finishFrame = do
        popFont
        glClear GL_COLOR_BUFFER_BIT
        render
        openGL2RenderDrawData =<< getDrawData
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

persistTest :: IO ()
persistTest = do
    mGameDef <- readGameDefYAML "assets/GameDef.yaml"
    case mGameDef of
        Just gameDef -> do
            writeGameDefBS gameDef "assets/GameDef.bin"
            mGameDef' <- readGameDefBS "assets/GameDef.bin"
            case mGameDef' of
                Just gameDef' -> do
                    writeGameDefYAML gameDef' "assets/GameDef_.yaml"
                Nothing -> return ()
        Nothing -> return ()
