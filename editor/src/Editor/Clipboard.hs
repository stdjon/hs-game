{-# LANGUAGE CApiFFI #-}

module Editor.Clipboard where

import Foreign.C.String (CString, withCStringLen)
import Foreign.C.Types (CSize (..))

setClipboardData :: String -> IO ()
setClipboardData string =
    withCStringLen string $ \(cstr, len) -> do
        helpSetClipboardData cstr (CSize $ fromIntegral len)

foreign import capi "clipboard_helper.h Help_SetClipboardData"
    helpSetClipboardData :: CString -> CSize -> IO ()
