{-# LANGUAGE CApiFFI #-}

module Editor.Platform where

import Foreign.C.String (CString, peekCString)

getPlatform :: IO String
getPlatform = peekCString =<< helpGetPlatform

foreign import capi "platform_helper.h Help_GetPlatform"
    helpGetPlatform :: IO CString
