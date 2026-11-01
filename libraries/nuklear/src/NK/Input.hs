{-# LANGUAGE PatternSynonyms #-}

module NK.Input where

import NK.Init
import qualified NK.Raw as Raw

import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Int (Int8)
import Foreign.C.Types (CChar (..))

newtype Buttons = Buttons Int
newtype Keys = Keys Int

pattern NK_BUTTON_LEFT :: Buttons
pattern NK_BUTTON_LEFT = Buttons 0
pattern NK_BUTTON_MIDDLE :: Buttons
pattern NK_BUTTON_MIDDLE = Buttons 1
pattern NK_BUTTON_RIGHT :: Buttons
pattern NK_BUTTON_RIGHT = Buttons 2
pattern NK_BUTTON_DOUBLE :: Buttons
pattern NK_BUTTON_DOUBLE = Buttons 3
pattern NK_BUTTON_X1 :: Buttons
pattern NK_BUTTON_X1 = Buttons 4
pattern NK_BUTTON_X2 :: Buttons
pattern NK_BUTTON_X2 = Buttons 5
pattern NK_BUTTON_MAX :: Buttons
pattern NK_BUTTON_MAX = Buttons 6

pattern NK_KEY_NONE :: Keys
pattern NK_KEY_NONE = Keys 0
pattern NK_KEY_SHIFT :: Keys
pattern NK_KEY_SHIFT = Keys 1
pattern NK_KEY_CTRL :: Keys
pattern NK_KEY_CTRL = Keys 2
pattern NK_KEY_DEL :: Keys
pattern NK_KEY_DEL = Keys 3
pattern NK_KEY_ENTER :: Keys
pattern NK_KEY_ENTER = Keys 4
pattern NK_KEY_TAB :: Keys
pattern NK_KEY_TAB = Keys 5
pattern NK_KEY_BACKSPACE :: Keys
pattern NK_KEY_BACKSPACE = Keys 6
pattern NK_KEY_COPY :: Keys
pattern NK_KEY_COPY = Keys 7
pattern NK_KEY_CUT :: Keys
pattern NK_KEY_CUT = Keys 8
pattern NK_KEY_PASTE :: Keys
pattern NK_KEY_PASTE = Keys 9
pattern NK_KEY_UP :: Keys
pattern NK_KEY_UP = Keys 10
pattern NK_KEY_DOWN :: Keys
pattern NK_KEY_DOWN = Keys 11
pattern NK_KEY_LEFT :: Keys
pattern NK_KEY_LEFT = Keys 12
pattern NK_KEY_RIGHT :: Keys
pattern NK_KEY_RIGHT = Keys 13
pattern NK_KEY_TEXT_INSERT_MODE :: Keys
pattern NK_KEY_TEXT_INSERT_MODE = Keys 14
pattern NK_KEY_TEXT_REPLACE_MODE :: Keys
pattern NK_KEY_TEXT_REPLACE_MODE = Keys 15
pattern NK_KEY_TEXT_RESET_MODE :: Keys
pattern NK_KEY_TEXT_RESET_MODE = Keys 16
pattern NK_KEY_TEXT_LINE_START :: Keys
pattern NK_KEY_TEXT_LINE_START = Keys 17
pattern NK_KEY_TEXT_LINE_END :: Keys
pattern NK_KEY_TEXT_LINE_END = Keys 18
pattern NK_KEY_TEXT_START :: Keys
pattern NK_KEY_TEXT_START = Keys 19
pattern NK_KEY_TEXT_END :: Keys
pattern NK_KEY_TEXT_END = Keys 20
pattern NK_KEY_TEXT_UNDO :: Keys
pattern NK_KEY_TEXT_UNDO = Keys 21
pattern NK_KEY_TEXT_REDO :: Keys
pattern NK_KEY_TEXT_REDO = Keys 22
pattern NK_KEY_TEXT_SELECT_ALL :: Keys
pattern NK_KEY_TEXT_SELECT_ALL = Keys 23
pattern NK_KEY_TEXT_WORD_LEFT :: Keys
pattern NK_KEY_TEXT_WORD_LEFT = Keys 24
pattern NK_KEY_TEXT_WORD_RIGHT :: Keys
pattern NK_KEY_TEXT_WORD_RIGHT = Keys 25
pattern NK_KEY_SCROLL_START :: Keys
pattern NK_KEY_SCROLL_START = Keys 26
pattern NK_KEY_SCROLL_END :: Keys
pattern NK_KEY_SCROLL_END = Keys 27
pattern NK_KEY_SCROLL_DOWN :: Keys
pattern NK_KEY_SCROLL_DOWN = Keys 28
pattern NK_KEY_SCROLL_UP :: Keys
pattern NK_KEY_SCROLL_UP = Keys 29
pattern NK_KEY_MAX :: Keys
pattern NK_KEY_MAX = Keys 30

inputBegin :: (MonadIO m) => Context -> m ()
inputBegin (Context ptr _) = liftIO $ Raw.nkInputBegin ptr

inputEnd :: (MonadIO m) => Context -> m ()
inputEnd (Context ptr _) = liftIO $ Raw.nkInputEnd ptr

inputKey :: (MonadIO m) => Context -> Keys -> Bool -> m ()
inputKey (Context ptr _) (Keys enum) down =
    liftIO $ Raw.nkInputKey ptr (fromIntegral enum) down

inputKeyMomentary :: (MonadIO m) => Context -> Keys -> m ()
inputKeyMomentary ctx enum = do
    inputKey ctx enum True
    inputKey ctx enum False

inputChar :: (MonadIO m) => Context -> Int8 -> m ()
inputChar (Context ptr _) char = liftIO $ Raw.nkInputChar ptr (CChar char)

inputMotion :: (MonadIO m) => Context -> Int -> Int -> m ()
inputMotion (Context ptr _) x y =
    liftIO $ Raw.nkInputMotion ptr (fromIntegral x) (fromIntegral y)

inputButton :: (MonadIO m) => Context -> Buttons -> Int -> Int -> Bool -> m ()
inputButton (Context ptr _) (Buttons b) x y down =
    liftIO $
        Raw.nkInputButton ptr (fromIntegral b) (fromIntegral x) (fromIntegral y) down
