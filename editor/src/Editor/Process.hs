module Editor.Process where

import Editor.AppState

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (catch)
import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy (evalStateT, get, gets)
import Data.IORef (writeIORef)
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

getLines :: Handle -> AppState'
getLines h = do
    ready <- myHReady h
    when ready $ do
        guiLog <- gets logFn
        line <- liftIO $ hGetLine h
        guiLog $ unpack line
        getLines h

manageProc ::
    ProcessHandle ->
    Handle ->
    Handle ->
    AppStateT' ExitCode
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

createNewProcess' ::
    CreateProcess ->
    String ->
    String ->
    String ->
    AppState'
createNewProcess' prc startStr successStr failStr = do
    guiLog <- gets logFn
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

createNewProcess ::
    CreateProcess ->
    String ->
    String ->
    String ->
    AppState ->
    IO ()
createNewProcess prc startStr successStr failStr appState =
    liftIO $
        void $
            forkIO $ do
                flip evalStateT appState $
                    createNewProcess' prc startStr successStr failStr
                writeIORef (executing appState) False
