{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Events (
    EventsE,
    Event (..),
    EventHolder,
    ButtonPressed (..),
    Keycode,
    KeyPressed (..),
    KeyRepeat (..),
    MousePressed (..),
    Scancode,
    WindowEventType (..),
    runEventsE,
    createEventHolder,
    destroyEventHolder,
    pollEvents,
    pollEvent,
    module SDL3.Sys.Bindgen.Gamepad,
    module SDL3.Sys.Bindgen.Scancode,
) where

import Control.Monad (when)
import Data.Int (Int16)
import Data.Word (Word32, Word8)
import Effectful
import Effectful.Dispatch.Dynamic
import Foreign.C.Types (CFloat (..))
import Foreign.Marshal.Alloc as F
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import qualified SDL3.Sys as SDL3
import SDL3.Sys.Bindgen.Gamepad
import SDL3.Sys.Bindgen.Keycode
import SDL3.Sys.Bindgen.Runtime (CBool)
import SDL3.Sys.Bindgen.Scancode
import qualified SDL3.Sys.Events as E

newtype EventHolder = EventHolder (Ptr E.SDL_Event)

type GamepadAxis = SDL_GamepadAxis
type GamepadButton = SDL_GamepadButton
type Keycode = SDL_Keycode
type Scancode = SDL_Scancode

data ButtonPressed = ButtonPressed | ButtonReleased deriving (Eq, Show)
data KeyPressed = KeyPressed | KeyReleased deriving (Eq, Show)
data KeyRepeat = KeyRepeat | KeyInitial deriving (Eq, Show)
data MousePressed = MousePressed | MouseReleased deriving (Eq, Show)
data WindowEventType = WndFocusGained | WndFocusLost | WndHidden | WndShown
    deriving (Eq, Show)

data Event
    = QuitEvent
    | GamepadAxisEvent {
        gaePad :: Word32,
        gaeAxis :: GamepadAxis,
        gaeValue :: Int16
    }
    | GamepadButtonEvent {
        gbePad :: Word32,
        gbeButton :: GamepadButton,
        gbePressed :: ButtonPressed
    }
    | KeyboardEvent {
        keKeycode :: Keycode,
        keScancode :: Scancode,
        kePressed :: KeyPressed,
        keRepeat :: KeyRepeat
    }
    | MouseButtonEvent {
        mbeMouse :: Word32,
        mbeButton :: Word8,
        mbePressed :: MousePressed,
        mbeClicks :: Word8,
        mbeX :: Float,
        mbeY :: Float
    }
    | MouseMotionEvent {
        mmeMouse :: Word32,
        mmeState :: Word32,
        mmeX :: Float,
        mmeY :: Float
    }
    | WindowEvent {
        weId :: Word32,
        weEvent :: WindowEventType
    }
    | UnknownEvent

--

data EventsE :: Effect where
    CreateEventHolder :: EventsE m EventHolder
    DestroyEventHolder :: EventHolder -> EventsE m ()
    PollEvents :: EventHolder -> (Event -> m ()) -> EventsE m ()
    PollEvent :: EventHolder -> (Event -> m ()) -> EventsE m Bool

type instance DispatchOf EventsE = Dynamic

runEventsE :: (IOE :> es) => Eff (EventsE : es) a -> Eff es a
runEventsE = interpret $ \env -> \case
    CreateEventHolder -> localSeqUnlift env $ const createEventHolder'
    DestroyEventHolder eh -> localSeqUnlift env $ const (destroyEventHolder' eh)
    PollEvents eh cb -> localSeqUnlift env $ \u -> pollEvents' eh (u . cb)
    PollEvent eh cb -> localSeqUnlift env $ \u -> pollEvent' eh (u . cb)

createEventHolder :: (EventsE :> es) => Eff es EventHolder
createEventHolder = send CreateEventHolder

destroyEventHolder :: (EventsE :> es) => EventHolder -> Eff es ()
destroyEventHolder eh = send $ DestroyEventHolder eh

pollEvents ::
    (EventsE :> es) => EventHolder -> (Event -> Eff es ()) -> Eff es ()
pollEvents eh cb = send $ PollEvents eh cb

pollEvent ::
    (EventsE :> es) => EventHolder -> (Event -> Eff es ()) -> Eff es Bool
pollEvent eh cb = send $ PollEvent eh cb

--

createEventHolder' :: (IOE :> es) => Eff es EventHolder
createEventHolder' = liftIO $ do EventHolder <$> F.malloc

destroyEventHolder' :: (IOE :> es) => EventHolder -> Eff es ()
destroyEventHolder' (EventHolder eptr) = liftIO $ do
    F.free eptr

pollEvents' :: (IOE :> es) => EventHolder -> (Event -> Eff es ()) -> Eff es ()
pollEvents' (EventHolder eptr) callback = do
    pollEvents_ callback eptr

pollEvent' :: (IOE :> es) => EventHolder -> (Event -> Eff es ()) -> Eff es Bool
pollEvent' (EventHolder eptr) callback = do
    pollEvent_ callback eptr

--

pollEvent_ ::
    (IOE :> es) => (Event -> Eff es ()) -> Ptr E.SDL_Event -> Eff es Bool
pollEvent_ callback eptr = do
    result <- liftIO $ E.pollEventSafe eptr
    when result $ do
        event <- liftIO $ eventFromType_ eptr
        callback event
    return result

pollEvents_ ::
    (IOE :> es) => (Event -> Eff es ()) -> Ptr E.SDL_Event -> Eff es ()
pollEvents_ callback eptr = do
    cont <- pollEvent_ callback eptr
    when cont $
        pollEvents_ callback eptr

eventFromType_ :: Ptr E.SDL_Event -> IO Event
eventFromType_ eptr = do
    evtType <- peek (castPtr eptr :: Ptr E.SDL_EventType)
    case evtType of
        E.SDL_EVENT_QUIT -> return QuitEvent
        E.SDL_EVENT_KEY_DOWN -> keyboardEvent_ eptr
        E.SDL_EVENT_KEY_UP -> keyboardEvent_ eptr
        E.SDL_EVENT_GAMEPAD_AXIS_MOTION -> gamepadAxisEvent_ eptr
        E.SDL_EVENT_GAMEPAD_BUTTON_DOWN -> gamepadButtonEvent_ eptr
        E.SDL_EVENT_GAMEPAD_BUTTON_UP -> gamepadButtonEvent_ eptr
        E.SDL_EVENT_MOUSE_BUTTON_DOWN -> mouseButtonEvent_ eptr
        E.SDL_EVENT_MOUSE_BUTTON_UP -> mouseButtonEvent_ eptr
        E.SDL_EVENT_MOUSE_MOTION -> mouseMotionEvent_ eptr
        E.SDL_EVENT_WINDOW_FOCUS_GAINED -> windowEvent_ eptr WndFocusGained
        E.SDL_EVENT_WINDOW_FOCUS_LOST -> windowEvent_ eptr WndFocusLost
        E.SDL_EVENT_WINDOW_HIDDEN -> windowEvent_ eptr WndHidden
        E.SDL_EVENT_WINDOW_SHOWN -> windowEvent_ eptr WndShown
        _ -> return UnknownEvent

keyboardEvent_ :: Ptr E.SDL_Event -> IO Event
keyboardEvent_ eptr = do
    let kptr = castPtr eptr :: Ptr E.SDL_KeyboardEvent
    keycode <- peek kptr.key
    scancode <- peek kptr.scancode
    pressed <- peek kptr.down
    repeat' <- peek kptr.repeat
    return
        KeyboardEvent {
            keKeycode = keycode,
            keScancode = scancode,
            kePressed = boolToKeyPressed_ pressed,
            keRepeat = boolToKeyRepeat_ repeat'
        }

gamepadAxisEvent_ :: Ptr E.SDL_Event -> IO Event
gamepadAxisEvent_ eptr = do
    let gptr = castPtr eptr :: Ptr E.SDL_GamepadAxisEvent
    pad <- peek gptr.which.unwrap.unwrap
    axis <- peek gptr.axis
    value <- peek gptr.value.unwrap
    return
        GamepadAxisEvent {
            gaePad = pad,
            gaeAxis = SDL_GamepadAxis $ fromIntegral axis,
            gaeValue = value
        }

gamepadButtonEvent_ :: Ptr E.SDL_Event -> IO Event
gamepadButtonEvent_ eptr = do
    let gptr = castPtr eptr :: Ptr E.SDL_GamepadButtonEvent
    pad <- peek gptr.which.unwrap.unwrap
    button <- peek gptr.button
    pressed <- peek gptr.down
    return
        GamepadButtonEvent {
            gbePad = pad,
            gbeButton = SDL_GamepadButton $ fromIntegral button,
            gbePressed = boolToButtonPressed_ pressed
        }

mouseButtonEvent_ :: Ptr E.SDL_Event -> IO Event
mouseButtonEvent_ eptr = do
    let mptr = castPtr eptr :: Ptr E.SDL_MouseButtonEvent
    mouse <- peek mptr.which.unwrap.unwrap
    button <- peek mptr.button.unwrap
    pressed <- peek mptr.down
    clicks <- peek mptr.clicks.unwrap
    cx <- peek mptr.x
    cy <- peek mptr.y
    let (CFloat x, CFloat y) = (cx, cy)
    return
        MouseButtonEvent {
            mbeMouse = mouse,
            mbeButton = button,
            mbePressed = boolToMousePressed_ pressed,
            mbeClicks = clicks,
            mbeX = x,
            mbeY = y
        }

mouseMotionEvent_ :: Ptr E.SDL_Event -> IO Event
mouseMotionEvent_ eptr = do
    let mptr = castPtr eptr :: Ptr E.SDL_MouseMotionEvent
    mouse <- peek mptr.which.unwrap.unwrap
    state <- peek mptr.state.unwrap.unwrap
    cx <- peek mptr.x
    cy <- peek mptr.y
    let (CFloat x, CFloat y) = (cx, cy)
    return
        MouseMotionEvent {
            mmeMouse = mouse,
            mmeState = state,
            mmeX = x,
            mmeY = y
        }

windowEvent_ :: Ptr E.SDL_Event -> WindowEventType -> IO Event
windowEvent_ eptr evtype = do
    let wptr = castPtr eptr :: Ptr E.SDL_WindowEvent
    wndid <- peek wptr.windowID.unwrap.unwrap
    return
        WindowEvent {
            weId = wndid,
            weEvent = evtype
        }

boolToButtonPressed_ :: CBool -> ButtonPressed
boolToButtonPressed_ p = if SDL3.toBool p then ButtonPressed else ButtonReleased

boolToKeyPressed_ :: CBool -> KeyPressed
boolToKeyPressed_ p = if SDL3.toBool p then KeyPressed else KeyReleased

boolToKeyRepeat_ :: CBool -> KeyRepeat
boolToKeyRepeat_ r = if SDL3.toBool r then KeyRepeat else KeyInitial

boolToMousePressed_ :: CBool -> MousePressed
boolToMousePressed_ p = if SDL3.toBool p then MousePressed else MouseReleased
