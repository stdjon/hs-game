{-# LANGUAGE CApiFFI #-}

module NK.Raw where

import Data.Int (Int16)
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (CString)
import Foreign.C.Types
import Foreign.Ptr (FunPtr, Ptr)

data NkCommandHdr = NkCommandHdr CUInt CUInt CUIntPtr
data NkContext = NkContext
data NkRect = NkRect Float Float Float Float
data NkUserFont = NkUserFont
data NkVec2i = NkVec2i Int16 Int16
type NkDrawCB = Ptr NkCommandHdr -> IO ()
type NkWidthCB = Int -> Float -> CString -> Int -> IO Float

foreign import ccall "wrapper"
    makeNkWidthCB :: NkWidthCB -> IO (FunPtr NkWidthCB)

foreign import capi "nuklearhelper.h Help_nk_alloc_user_font"
    nkAllocUserFont :: CInt -> CFloat -> FunPtr NkWidthCB -> IO (Ptr NkUserFont)

foreign import capi "nuklearhelper.h Help_nk_free_user_font"
    nkFreeUserFont :: Ptr NkUserFont -> IO ()

foreign import capi "nuklearhelper.h Help_nk_alloc_context"
    nkAllocContext :: ConstPtr NkUserFont -> IO (Ptr NkContext)

foreign import capi "nuklearhelper.h Help_nk_free_context"
    nkFreeContext :: Ptr NkContext -> IO ()

foreign import capi "nuklear.h nk_input_begin"
    nkInputBegin :: Ptr NkContext -> IO ()

foreign import capi "nuklear.h nk_input_end"
    nkInputEnd :: Ptr NkContext -> IO ()

foreign import capi "nuklear.h nk_input_key"
    nkInputKey :: Ptr NkContext -> CInt -> Bool -> IO ()

foreign import capi "nuklear.h nk_input_char"
    nkInputChar :: Ptr NkContext -> CChar -> IO ()

foreign import capi "nuklear.h nk_input_motion"
    nkInputMotion :: Ptr NkContext -> CInt -> CInt -> IO ()

foreign import capi "nuklear.h nk_input_button"
    nkInputButton :: Ptr NkContext -> CInt -> CInt -> CInt -> Bool -> IO ()

foreign import capi "nuklearhelper.h Help_nk_begin"
    nkBegin :: Ptr NkContext -> CString -> Ptr NkRect -> CInt -> IO Bool

foreign import capi "nuklear.h nk_end"
    nkEnd :: Ptr NkContext -> IO ()

foreign import capi "nuklear.h nk_group_begin"
    nkGroupBegin :: Ptr NkContext -> CString -> CInt -> IO Bool

foreign import capi "nuklear.h nk_group_end"
    nkGroupEnd :: Ptr NkContext -> IO ()

foreign import capi "nuklear.h nk_text"
    nkText :: Ptr NkContext -> CString -> CInt -> CInt -> IO ()

foreign import capi "nuklear.h nk_text_wrap"
    nkTextWrap :: Ptr NkContext -> CString -> CInt -> IO ()

foreign import capi "nuklear.h nk_button_text"
    nkButtonText :: Ptr NkContext -> CString -> CInt -> IO Bool

foreign import capi "nuklear.h nk_propertyi"
    nkPropertyI ::
        Ptr NkContext -> CString -> CInt -> CInt -> CInt -> CInt -> CFloat -> IO CInt

foreign import capi "nuklear.h nk_propertyf"
    nkPropertyF ::
        Ptr NkContext ->
        CString ->
        CFloat ->
        CFloat ->
        CFloat ->
        CFloat ->
        CFloat ->
        IO CFloat

foreign import capi "nuklear.h nk_propertyd"
    nkPropertyD ::
        Ptr NkContext ->
        CString ->
        CDouble ->
        CDouble ->
        CDouble ->
        CDouble ->
        CDouble ->
        IO CDouble

foreign import capi "nuklear.h nk_layout_row_dynamic"
    nkLayoutRowDynamic :: Ptr NkContext -> CFloat -> CInt -> IO ()

foreign import capi "nuklear.h nk_layout_row_static"
    nkLayoutRowStatic :: Ptr NkContext -> CFloat -> CInt -> CInt -> IO ()

foreign import capi "nuklear.h nk_layout_row_begin"
    nkLayoutRowBegin :: Ptr NkContext -> CInt -> CFloat -> CInt -> IO ()

foreign import capi "nuklear.h nk_layout_row_push"
    nkLayoutRowPush :: Ptr NkContext -> CFloat -> IO ()

foreign import capi "nuklear.h nk_layout_row_end"
    nkLayoutRowEnd :: Ptr NkContext -> IO ()

foreign import ccall "wrapper"
    makeNkDrawCB :: NkDrawCB -> IO (FunPtr NkDrawCB)

foreign import capi "nuklearhelper.h Help_nk_foreach"
    nkForeach :: Ptr NkContext -> FunPtr NkDrawCB -> IO ()

foreign import capi "nuklear.h nk_clear"
    nkClear :: Ptr NkContext -> IO ()
