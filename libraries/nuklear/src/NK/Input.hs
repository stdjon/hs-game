{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeOperators #-}

module NK.Input where

import NK.Init
import qualified NK.Raw as Raw

import Data.Int (Int8)
import Effectful
import Foreign.C.Types (CChar (..))

newtype NkButtons = NkButtons Int
newtype NkKeys = NkKeys Int

pattern NK_BUTTON_LEFT :: NkButtons
pattern NK_BUTTON_LEFT = NkButtons 0
pattern NK_BUTTON_MIDDLE :: NkButtons
pattern NK_BUTTON_MIDDLE = NkButtons 1
pattern NK_BUTTON_RIGHT :: NkButtons
pattern NK_BUTTON_RIGHT = NkButtons 2
pattern NK_BUTTON_DOUBLE :: NkButtons
pattern NK_BUTTON_DOUBLE = NkButtons 3
pattern NK_BUTTON_X1 :: NkButtons
pattern NK_BUTTON_X1 = NkButtons 4
pattern NK_BUTTON_X2 :: NkButtons
pattern NK_BUTTON_X2 = NkButtons 5
pattern NK_BUTTON_MAX :: NkButtons
pattern NK_BUTTON_MAX = NkButtons 6

pattern NK_KEY_NONE :: NkKeys
pattern NK_KEY_NONE = NkKeys 0
pattern NK_KEY_SHIFT :: NkKeys
pattern NK_KEY_SHIFT = NkKeys 1
pattern NK_KEY_CTRL :: NkKeys
pattern NK_KEY_CTRL = NkKeys 2
pattern NK_KEY_DEL :: NkKeys
pattern NK_KEY_DEL = NkKeys 3
pattern NK_KEY_ENTER :: NkKeys
pattern NK_KEY_ENTER = NkKeys 4
pattern NK_KEY_TAB :: NkKeys
pattern NK_KEY_TAB = NkKeys 5
pattern NK_KEY_BACKSPACE :: NkKeys
pattern NK_KEY_BACKSPACE = NkKeys 6
pattern NK_KEY_COPY :: NkKeys
pattern NK_KEY_COPY = NkKeys 7
pattern NK_KEY_CUT :: NkKeys
pattern NK_KEY_CUT = NkKeys 8
pattern NK_KEY_PASTE :: NkKeys
pattern NK_KEY_PASTE = NkKeys 9
pattern NK_KEY_UP :: NkKeys
pattern NK_KEY_UP = NkKeys 10
pattern NK_KEY_DOWN :: NkKeys
pattern NK_KEY_DOWN = NkKeys 11
pattern NK_KEY_LEFT :: NkKeys
pattern NK_KEY_LEFT = NkKeys 12
pattern NK_KEY_RIGHT :: NkKeys
pattern NK_KEY_RIGHT = NkKeys 13
pattern NK_KEY_TEXT_INSERT_MODE :: NkKeys
pattern NK_KEY_TEXT_INSERT_MODE = NkKeys 14
pattern NK_KEY_TEXT_REPLACE_MODE :: NkKeys
pattern NK_KEY_TEXT_REPLACE_MODE = NkKeys 15
pattern NK_KEY_TEXT_RESET_MODE :: NkKeys
pattern NK_KEY_TEXT_RESET_MODE = NkKeys 16
pattern NK_KEY_TEXT_LINE_START :: NkKeys
pattern NK_KEY_TEXT_LINE_START = NkKeys 17
pattern NK_KEY_TEXT_LINE_END :: NkKeys
pattern NK_KEY_TEXT_LINE_END = NkKeys 18
pattern NK_KEY_TEXT_START :: NkKeys
pattern NK_KEY_TEXT_START = NkKeys 19
pattern NK_KEY_TEXT_END :: NkKeys
pattern NK_KEY_TEXT_END = NkKeys 20
pattern NK_KEY_TEXT_UNDO :: NkKeys
pattern NK_KEY_TEXT_UNDO = NkKeys 21
pattern NK_KEY_TEXT_REDO :: NkKeys
pattern NK_KEY_TEXT_REDO = NkKeys 22
pattern NK_KEY_TEXT_SELECT_ALL :: NkKeys
pattern NK_KEY_TEXT_SELECT_ALL = NkKeys 23
pattern NK_KEY_TEXT_WORD_LEFT :: NkKeys
pattern NK_KEY_TEXT_WORD_LEFT = NkKeys 24
pattern NK_KEY_TEXT_WORD_RIGHT :: NkKeys
pattern NK_KEY_TEXT_WORD_RIGHT = NkKeys 25
pattern NK_KEY_SCROLL_START :: NkKeys
pattern NK_KEY_SCROLL_START = NkKeys 26
pattern NK_KEY_SCROLL_END :: NkKeys
pattern NK_KEY_SCROLL_END = NkKeys 27
pattern NK_KEY_SCROLL_DOWN :: NkKeys
pattern NK_KEY_SCROLL_DOWN = NkKeys 28
pattern NK_KEY_SCROLL_UP :: NkKeys
pattern NK_KEY_SCROLL_UP = NkKeys 29
pattern NK_KEY_MAX :: NkKeys
pattern NK_KEY_MAX = NkKeys 30

nkInputBegin' :: (IOE :> es) => NkContext -> Eff es ()
nkInputBegin' (NkContext ptr _) = liftIO $ Raw.nkInputBegin ptr

nkInputEnd' :: (IOE :> es) => NkContext -> Eff es ()
nkInputEnd' (NkContext ptr _) = liftIO $ Raw.nkInputEnd ptr

nkInputKey' :: (IOE :> es) => NkContext -> NkKeys -> Bool -> Eff es ()
nkInputKey' (NkContext ptr _) (NkKeys enum) down =
    liftIO $ Raw.nkInputKey ptr (fromIntegral enum) down

nkInputKeyMomentary' :: (IOE :> es) => NkContext -> NkKeys -> Eff es ()
nkInputKeyMomentary' ctx enum = do
    nkInputKey' ctx enum True
    nkInputKey' ctx enum False

nkInputChar' :: (IOE :> es) => NkContext -> Int8 -> Eff es ()
nkInputChar' (NkContext ptr _) char = liftIO $ Raw.nkInputChar ptr (CChar char)

nkInputMotion' :: (IOE :> es) => NkContext -> Int -> Int -> Eff es ()
nkInputMotion' (NkContext ptr _) x y =
    liftIO $ Raw.nkInputMotion ptr (fromIntegral x) (fromIntegral y)

nkInputButton' ::
    (IOE :> es) => NkContext -> NkButtons -> Int -> Int -> Bool -> Eff es ()
nkInputButton' (NkContext ptr _) (NkButtons b) x y down =
    liftIO $
        Raw.nkInputButton ptr (fromIntegral b) (fromIntegral x) (fromIntegral y) down
