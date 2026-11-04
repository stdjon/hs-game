{-# OPTIONS_GHC -fno-warn-orphans #-}

#include <nuklear.h>

module NK.NkLib where

import NK.Raw

import Data.Int (Int16, Int32)
import Data.Word (Word16, Word32)
import Foreign.C.String (CString)
import Foreign.C.Types
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (Storable (..))

instance Storable NkCommandHdr where
    sizeOf _ = #const sizeof(struct nk_command)
    alignment _ = alignment (undefined :: CUIntPtr)
    peek p = do
        a <- (#peek struct nk_command, type) p
        b <- (#peek struct nk_command, next) p
        return $ NkCommandHdr a 0 b
    poke p v = do
        let (NkCommandHdr a _ b) = v
        (#poke struct nk_command, type) p a
        (#poke struct nk_command, next) p b

instance Storable NkRect where
    sizeOf _ = #const sizeof(struct nk_rect)
    alignment _ = alignment (undefined :: Float)
    peek p = do
        x <- (#peek struct nk_rect, x) p
        y <- (#peek struct nk_rect, y) p
        w <- (#peek struct nk_rect, w) p
        h <- (#peek struct nk_rect, h) p
        return $ NkRect x y w h
    poke p v = do
        let (NkRect x y w h) = v
        (#poke struct nk_rect, x) p x
        (#poke struct nk_rect, y) p y
        (#poke struct nk_rect, w) p w
        (#poke struct nk_rect, h) p h

instance Storable NkVec2i where
    sizeOf _ = #const sizeof(struct nk_vec2i)
    alignment _ = alignment (undefined :: Int16)
    peek p = do
        x <- (#peek struct nk_vec2i, x) p
        y <- (#peek struct nk_vec2i, y) p
        return $ NkVec2i x y
    poke p v = do
        let (NkVec2i x y) = v
        (#poke struct nk_vec2i, x) p x
        (#poke struct nk_vec2i, y) p y

data NkCommandRect = NkCommandRect {
    nkcrHdr :: NkCommandHdr,
    nkcrRounding :: Word16,
    nkcrThickness :: Word16,
    nkcrX :: Int16,
    nkcrY :: Int16,
    nkcrW :: Word16,
    nkcrH :: Word16,
    nkcrColour :: Word32
}

instance Storable NkCommandRect where
    sizeOf _ = #const sizeof(struct nk_command_rect)
    alignment _ = alignment (undefined :: CUIntPtr)
    peek p = do
        hdr <- (#peek struct nk_command_rect, header) p
        rnd <- (#peek struct nk_command_rect, rounding) p
        thk <- (#peek struct nk_command_rect, line_thickness) p
        x <- (#peek struct nk_command_rect, x) p
        y <- (#peek struct nk_command_rect, y) p
        w <- (#peek struct nk_command_rect, w) p
        h <- (#peek struct nk_command_rect, h) p
        col <- (#peek struct nk_command_rect, color) p
        return (NkCommandRect hdr rnd thk x y w h col)
    poke _ _ = return () -- don't want to write these back to C

data NkCommandRectFilled = NkCommandRectFilled {
    nkcrfHdr :: NkCommandHdr,
    nkcrfRounding :: Word16,
    nkcrfX :: Int16,
    nkcrfY :: Int16,
    nkcrfW :: Word16,
    nkcrfH :: Word16,
    nkcrfColour :: Word32
}

instance Storable NkCommandRectFilled where
    sizeOf _ = #const sizeof(struct nk_command_rect_filled)
    alignment _ = alignment (undefined :: CUIntPtr)
    peek p = do
        hdr <- (#peek struct nk_command_rect_filled, header) p
        rnd <- (#peek struct nk_command_rect_filled, rounding) p
        x <- (#peek struct nk_command_rect_filled, x) p
        y <- (#peek struct nk_command_rect_filled, y) p
        w <- (#peek struct nk_command_rect_filled, w) p
        h <- (#peek struct nk_command_rect_filled, h) p
        col <- (#peek struct nk_command_rect_filled, color) p
        return (NkCommandRectFilled hdr rnd x y w h col)
    poke _ _ = return () -- don't want to write these back to C

data NkCommandTriangleFilled = NkCommandTriangleFilled {
    nkctfHdr :: NkCommandHdr,
    nkctfA :: NkVec2i,
    nkctfB :: NkVec2i,
    nkctfC :: NkVec2i,
    nkctfColour :: Word32
}

instance Storable NkCommandTriangleFilled where
    sizeOf _ = #const sizeof(struct nk_command_triangle_filled)
    alignment _ = alignment (undefined :: CUIntPtr)
    peek p = do
        hdr <- (#peek struct nk_command_triangle_filled, header) p
        a <- (#peek struct nk_command_triangle_filled, a) p
        b <- (#peek struct nk_command_triangle_filled, b) p
        c <- (#peek struct nk_command_triangle_filled, c) p
        col <- (#peek struct nk_command_triangle_filled, color) p
        return (NkCommandTriangleFilled hdr a b c col)
    poke _ _ = return () -- don't want to write these back to C

data NkCommandText = NkCommandText {
    nkctHdr :: NkCommandHdr,
    nkctUserFont :: Ptr NkUserFont,
    nkctBackground :: Word32,
    nkctForeground :: Word32,
    nkctX :: Int16,
    nkctY :: Int16,
    nkctW :: Word16,
    nkctH :: Word16,
    nkctHeight :: CFloat,
    nkctLength :: Int32,
    nkctString :: Ptr CString
}

instance Storable NkCommandText where
    sizeOf _ = #const sizeof(struct nk_command_text)
    alignment _ = alignment (undefined :: CUIntPtr)
    peek p = do
        hdr <- (#peek struct nk_command_text, header) p
        font <- (#peek struct nk_command_text, font) p
        bg <- (#peek struct nk_command_text, background) p
        fg <- (#peek struct nk_command_text, foreground) p
        x <- (#peek struct nk_command_text, x) p
        y <- (#peek struct nk_command_text, y) p
        w <- (#peek struct nk_command_text, w) p
        h <- (#peek struct nk_command_text, h) p
        height <- (#peek struct nk_command_text, height) p
        len <- (#peek struct nk_command_text, length) p
        let string = (#ptr struct nk_command_text, string) p
        return $ NkCommandText hdr font bg fg x y w h height len string
    poke _ _ = return () -- don't want to write these back to C
