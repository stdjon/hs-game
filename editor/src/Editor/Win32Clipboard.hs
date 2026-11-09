{-# LANGUAGE CApiFFI #-}

module Editor.Win32Clipboard where

import Foreign.C.String (CString)

foreign import capi "win32_clipboard_helper.h Help_SetClipboardData"
    win32SetClipboardData :: CString -> Int -> IO ()
