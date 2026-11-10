{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Editor (runEditor) where

import DB.Database
import DB.Schema
import Editor.AppState
import Editor.Configuration
import Editor.Options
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
import Control.Monad.Trans.Reader (runReaderT)
import Control.Monad.Trans.State.Lazy (evalStateT, get, gets)
import Data.Bits ((.|.))
import Data.Foldable (toList)
import Data.IORef (readIORef, writeIORef)
import Data.List (intercalate)
import qualified Data.Sequence as S
import Data.Text (pack)
import Database.Persist.Sql (Entity, entityVal, rawSql)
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

buildGame :: AppState -> IO ()
buildGame appState = do
    liftIO
        $ void
        $ forkIO
        $ createNewProcess
            (proc "cabal" ["build", "runtime"])
            "Building game!"
            "Build succeeded."
            "Build failed."
            guiLog
            appState

launchGame :: AppState -> IO ()
launchGame appState = do
    liftIO
        $ void
        $ forkIO
        $ createNewProcess
            (proc "cabal" ["exec", "runtime", "--", "--tcpclient"])
            "Launching game!"
            "Launch succeeded."
            "Launch failed."
            guiLog
            appState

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
    mAppState <- newAppState opts
    forM_ mAppState $ \appState ->
        runManaged $ do
            window <- createWindow' (windowed opts)
            glContext <- createContexts window
            initBackends window glContext
            liftIO $ do
                void serveTCP
                font <- loadFont "assets/fonts/FantasqueSansMono-Bold.ttf"
                flip evalStateT appState $ mainLoop window font
                closeAppState appState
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
        Raw.addConfigFlags ImGuiConfigFlags_NavEnableGamepad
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

copyLogStrings :: S.Seq String -> IO ()
copyLogStrings ls =
    let string = intercalate "\n" (toList ls) <> "\n"
    in -- TODO: would be nice to support non-Win32 systems here too…
       withCStringLen string $ uncurry win32SetClipboardData

keyboardShortcuts :: AppState'
keyboardShortcuts = do
    let (ImGuiKey ctrl) = ImGuiMod_Ctrl
        (ImGuiKey keyb) = ImGuiKey_B
        (ImGuiKey keyl) = ImGuiKey_L
        ctrl_b = fromIntegral $ ctrl .|. fromIntegral keyb
        ctrl_l = fromIntegral $ ctrl .|. fromIntegral keyl
    appState <- get
    liftIO $ do
        shortcut
            ctrl_b
            ImGuiInputFlags_RouteAlways
            >>= \go -> do when go (buildGame appState)
        shortcut
            ctrl_l
            ImGuiInputFlags_RouteAlways
            >>= \go -> do when go (launchGame appState)


logWindow :: AppState'
logWindow = do
    logRef <- gets logs
    liftIO $ do
        ls <- readIORef logRef
        withWindowOpen "Log" $ do
            button "Clear" >>= \clicked ->
                when clicked $ writeIORef logRef S.empty
            sameLine
            button "Copy" >>= \clicked ->
                when clicked $ copyLogStrings ls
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
                    bulletText $ pack (usersName $ entityVal v)
  where
    query :: DBAction [Entity Users]
    query = rawSql "select * from \"users\";" []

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

    unlessQuit cb = do
        shouldQuit <- gotQuitEvent
        unless shouldQuit cb

    gotQuitEvent = do
        ev <- pollEventWithImGui
        case ev of
            Nothing ->
                return False
            Just event ->
                (isQuit event ||) <$> gotQuitEvent

    isQuit event =
        eventPayload event == QuitEvent
