{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeOperators #-}

module NK.Init where

import qualified NK.NkLib as Raw
import qualified NK.Raw as Raw

import Data.Int (Int16)
import Data.Word (Word16, Word32)
import Effectful
import Foreign.C.ConstPtr (ConstPtr (..))
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CFloat (..), CUInt)
import Foreign.Ptr (
    FunPtr,
    Ptr,
    castPtr,
    freeHaskellFunPtr,
    nullFunPtr,
    nullPtr,
 )
import Foreign.Storable (peek)

pattern NK_COMMAND_NOP :: CUInt
pattern NK_COMMAND_NOP = 0
pattern NK_COMMAND_SCISSOR :: CUInt
pattern NK_COMMAND_SCISSOR = 1
pattern NK_COMMAND_LINE :: CUInt
pattern NK_COMMAND_LINE = 2
pattern NK_COMMAND_CURVE :: CUInt
pattern NK_COMMAND_CURVE = 3
pattern NK_COMMAND_RECT :: CUInt
pattern NK_COMMAND_RECT = 4
pattern NK_COMMAND_RECT_FILLED :: CUInt
pattern NK_COMMAND_RECT_FILLED = 5
pattern NK_COMMAND_RECT_MULTI_COLOR :: CUInt
pattern NK_COMMAND_RECT_MULTI_COLOR = 6
pattern NK_COMMAND_CIRCLE :: CUInt
pattern NK_COMMAND_CIRCLE = 7
pattern NK_COMMAND_CIRCLE_FILLED :: CUInt
pattern NK_COMMAND_CIRCLE_FILLED = 8
pattern NK_COMMAND_ARC :: CUInt
pattern NK_COMMAND_ARC = 9
pattern NK_COMMAND_ARC_FILLED :: CUInt
pattern NK_COMMAND_ARC_FILLED = 10
pattern NK_COMMAND_TRIANGLE :: CUInt
pattern NK_COMMAND_TRIANGLE = 11
pattern NK_COMMAND_TRIANGLE_FILLED :: CUInt
pattern NK_COMMAND_TRIANGLE_FILLED = 12
pattern NK_COMMAND_POLYGON :: CUInt
pattern NK_COMMAND_POLYGON = 13
pattern NK_COMMAND_POLYGON_FILLED :: CUInt
pattern NK_COMMAND_POLYGON_FILLED = 14
pattern NK_COMMAND_POLYLINE :: CUInt
pattern NK_COMMAND_POLYLINE = 15
pattern NK_COMMAND_TEXT :: CUInt
pattern NK_COMMAND_TEXT = 16
pattern NK_COMMAND_IMAGE :: CUInt
pattern NK_COMMAND_IMAGE = 17
pattern NK_COMMAND_CUSTOM :: CUInt
pattern NK_COMMAND_CUSTOM = 18

type NkDrawCB = NkCommand -> IO ()
type NkWidthCB = Int -> Float -> CString -> Int -> IO Float

data NkContext = NkContext (Ptr Raw.NkContext) (FunPtr Raw.NkDrawCB)
data NkUserFont = NkUserFont (Ptr Raw.NkUserFont) (FunPtr Raw.NkWidthCB)

data NkVec2i = NkVec2i Int16 Int16
cvtV2i_ :: Raw.NkVec2i -> NkVec2i
cvtV2i_ (Raw.NkVec2i x y) = NkVec2i x y

data NkCommand
    = NkCommandLine {
        clThickness :: Word16,
        clBegin :: NkVec2i,
        clEnd :: NkVec2i,
        clColour :: Word32
    }
    | NkCommandRect {
        crRounding :: Word16,
        crThickness :: Word16,
        crX :: Int16,
        crY :: Int16,
        crW :: Word16,
        crH :: Word16,
        crColour :: Word32
    }
    | NkCommandRectFilled {
        crfRounding :: Word16,
        crfX :: Int16,
        crfY :: Int16,
        crfW :: Word16,
        crfH :: Word16,
        crfColour :: Word32
    }
    | NkCommandTriangleFilled {
        ctfA :: NkVec2i,
        ctfB :: NkVec2i,
        ctfC :: NkVec2i,
        ctfColour :: Word32
    }
    | NkCommandText {
        ctUserFont :: NkUserFont,
        ctBackground :: Word32,
        ctForeground :: Word32,
        ctX :: Int16,
        ctY :: Int16,
        ctW :: Word16,
        ctH :: Word16,
        ctHeight :: Float,
        ctLength :: Int,
        ctString :: String
    }

nkCreateUserFont' ::
    (IOE :> es) => Int -> Float -> NkWidthCB -> Eff es NkUserFont
nkCreateUserFont' id' height widthCB = liftIO $ do
    rawCB <- Raw.makeNkWidthCB widthCB
    ptr <- Raw.nkAllocUserFont (fromIntegral id') (CFloat height) rawCB
    return $ NkUserFont ptr rawCB

nkDestroyUserFont' :: (IOE :> es) => NkUserFont -> Eff es ()
nkDestroyUserFont' (NkUserFont ptr funPtr) = liftIO $ do
    Raw.nkFreeUserFont ptr
    freeHaskellFunPtr funPtr

nkCreateContextDefault' ::
    (IOE :> es) => Maybe NkUserFont -> NkDrawCB -> Eff es NkContext
nkCreateContextDefault' mFont drawCB = liftIO $ do
    let fptr = case mFont of
            Just (NkUserFont f _) -> f
            Nothing -> nullPtr
    ptr <- Raw.nkAllocContext (ConstPtr fptr)
    funPtr <- Raw.makeNkDrawCB $ drawDispatch_ drawCB
    return $ NkContext ptr funPtr

nkDestroyContext' :: (IOE :> es) => NkContext -> Eff es ()
nkDestroyContext' (NkContext ptr funPtr) = liftIO $ do
    Raw.nkFreeContext ptr
    freeHaskellFunPtr funPtr

nkForeach' :: (IOE :> es) => NkContext -> Eff es ()
nkForeach' (NkContext ptr funPtr) = liftIO $ Raw.nkForeach ptr funPtr

nkClear' :: (IOE :> es) => NkContext -> Eff es ()
nkClear' (NkContext ptr _) = liftIO $ Raw.nkClear ptr

--

drawDispatch_ :: (NkCommand -> IO ()) -> Ptr Raw.NkCommandHdr -> IO ()
drawDispatch_ drawCB cmdHdr = do
    q <- peek cmdHdr
    let (Raw.NkCommandHdr v _ _) = q
    case v of
        NK_COMMAND_SCISSOR -> return () -- ignore for now
        NK_COMMAND_RECT -> do
            cmd <- peek $ castPtr cmdHdr
            drawCB $ makeCommandRect_ cmd
        NK_COMMAND_RECT_FILLED -> do
            cmd <- peek $ castPtr cmdHdr
            drawCB $ makeCommandRectFilled_ cmd
        NK_COMMAND_TRIANGLE_FILLED -> do
            cmd <- peek $ castPtr cmdHdr
            drawCB $ makeCommandTriangleFilled_ cmd
        NK_COMMAND_TEXT -> do
            cmd <- peek $ castPtr cmdHdr
            cmdText <- makeCommandText_ cmd
            drawCB cmdText
        _ -> putStrLn $ "Unimplemented draw command = " <> show v

makeCommandRect_ :: Raw.NkCommandRect -> NkCommand
makeCommandRect_ cmd =
    NkCommandRect {
        crRounding = Raw.nkcrRounding cmd,
        crThickness = Raw.nkcrThickness cmd,
        crX = Raw.nkcrX cmd,
        crY = Raw.nkcrY cmd,
        crW = Raw.nkcrW cmd,
        crH = Raw.nkcrH cmd,
        crColour = Raw.nkcrColour cmd
    }

makeCommandRectFilled_ :: Raw.NkCommandRectFilled -> NkCommand
makeCommandRectFilled_ cmd =
    NkCommandRectFilled {
        crfRounding = Raw.nkcrfRounding cmd,
        crfX = Raw.nkcrfX cmd,
        crfY = Raw.nkcrfY cmd,
        crfW = Raw.nkcrfW cmd,
        crfH = Raw.nkcrfH cmd,
        crfColour = Raw.nkcrfColour cmd
    }

makeCommandTriangleFilled_ :: Raw.NkCommandTriangleFilled -> NkCommand
makeCommandTriangleFilled_ cmd =
    NkCommandTriangleFilled {
        ctfA = cvtV2i_ $ Raw.nkctfA cmd,
        ctfB = cvtV2i_ $ Raw.nkctfB cmd,
        ctfC = cvtV2i_ $ Raw.nkctfC cmd,
        ctfColour = Raw.nkctfColour cmd
    }

makeCommandText_ :: Raw.NkCommandText -> IO NkCommand
makeCommandText_ cmd = do
    let (CFloat hgt) = Raw.nkctHeight cmd
    cstr <- peekCString $ castPtr $ Raw.nkctString cmd
    return
        NkCommandText {
            ctUserFont = NkUserFont (Raw.nkctUserFont cmd) nullFunPtr,
            ctBackground = Raw.nkctBackground cmd,
            ctForeground = Raw.nkctForeground cmd,
            ctX = Raw.nkctX cmd,
            ctY = Raw.nkctY cmd,
            ctW = Raw.nkctW cmd,
            ctH = Raw.nkctH cmd,
            ctHeight = hgt,
            ctLength = fromIntegral $ Raw.nkctLength cmd,
            ctString = cstr
        }
