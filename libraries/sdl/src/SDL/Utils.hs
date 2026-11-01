module SDL.Utils where

import Data.Word (Word8)
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (Storable, sizeOf)
import Linear (V4 (..))
import SDL3.Sys.Pixels (SDL_Color (..), SDL_FColor (..))

ifM :: (Monad m) => m Bool -> m a -> m a -> m a
ifM p t f = p >>= \b -> if b then t else f

-- e.g. If q is a Ptr CShort, then:
--      q = offsetPtr p 2 -> q = p `plusPtr` 4
offsetPtr :: (Storable a) => Ptr a -> Int -> Ptr a
offsetPtr p n = offsetPtr' p n undefined
  where
    offsetPtr' :: (Storable a) => Ptr a -> Int -> a -> Ptr a
    offsetPtr' p' n' a' = p' `plusPtr` (n' * sizeOf a') :: Ptr a

v4word8ToColor :: V4 Word8 -> SDL_Color
v4word8ToColor (V4 a b c d) =
    SDL_Color
        (fromIntegral a)
        (fromIntegral b)
        (fromIntegral c)
        (fromIntegral d)

v4word8ToFColor :: V4 Word8 -> SDL_FColor
v4word8ToFColor (V4 a b c d) =
    SDL_FColor
        (fromIntegral a / 255)
        (fromIntegral b / 255)
        (fromIntegral c / 255)
        (fromIntegral d / 255)
