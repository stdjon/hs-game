module Editor.Process where

import Editor.AppState

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (catch)
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy (evalStateT, get)
import Data.Text (unpack)
import Data.Text.IO (hGetLine)
import System.Exit (ExitCode (..))
import System.IO (Handle, hReady)
import System.IO.Error (isEOFError)
import System.Process (
    CreateProcess,
    ProcessHandle,
    StdStream (CreatePipe),
    createProcess,
    getProcessExitCode,
    std_err,
    std_out,
 )

myHReady :: Handle -> AppStateT' Bool
myHReady h = liftIO $ catch (hReady h) $ do
    \e -> if isEOFError e then return False else ioError e

getLines :: Handle -> (String -> AppState') -> AppState'
getLines h guiLog = do
    ready <- myHReady h
    when ready $ do
        line <- liftIO $ hGetLine h
        guiLog $ unpack line
        getLines h guiLog

manageProc ::
    ProcessHandle ->
    Handle ->
    Handle ->
    (String -> AppState') ->
    AppStateT' ExitCode
manageProc h out err guiLog = do
    getLines out guiLog
    getLines err guiLog
    appState <- get
    liftIO $
        getProcessExitCode h
            >>= maybe
                ( do
                    threadDelay 250000
                    evalStateT (manageProc h out err guiLog) appState
                )
                return

createNewProcess' ::
    CreateProcess ->
    String ->
    String ->
    String ->
    (String -> AppState') ->
    AppState'
createNewProcess' prc startStr successStr failStr guiLog = do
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
            result <- manageProc h out err guiLog
            let success = result == ExitSuccess
            guiLog $ if success then successStr else failStr
        _ -> return ()

createNewProcess ::
    CreateProcess ->
    String ->
    String ->
    String ->
    (String -> AppState') ->
    AppState ->
    IO ()
createNewProcess prc startStr successStr failStr guiLog appState =
    liftIO
        $ void
        $ forkIO
        $ flip evalStateT appState
        $ createNewProcess' prc startStr successStr failStr guiLog
