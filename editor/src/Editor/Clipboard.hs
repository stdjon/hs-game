{-# LANGUAGE CApiFFI #-}

module Editor.Clipboard where

import Foreign.C.String (CString)

foreign import capi "clipboard_helper.h Help_SetClipboardData"
    setClipboardData :: CString -> Int -> IO ()
