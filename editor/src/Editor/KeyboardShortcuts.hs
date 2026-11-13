module Editor.KeyboardShortcuts where

import Editor.AppState
import Editor.Windows.ControlWindow
import Editor.Windows.LogWindow

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy (get)
import Data.Bits ((.|.))
import DearImGui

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
