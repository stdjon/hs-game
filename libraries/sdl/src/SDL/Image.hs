{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module SDL.Image where

import qualified SDL.Raw.Image as Raw
import SDL.Render (Renderer (..), Surface (..), Texture (..))

import Effectful
import Effectful.Dispatch.Dynamic
import Foreign.C.String (withCString)

--

data ImageE :: Effect where
    LoadImageSurface :: FilePath -> ImageE m Surface
    LoadImageTexture :: Renderer -> FilePath -> ImageE m Texture

type instance DispatchOf ImageE = Dynamic

loadImageSurface :: (ImageE :> es) => FilePath -> Eff es Surface
loadImageSurface p = send $ LoadImageSurface p

loadImageTexture :: (ImageE :> es) => Renderer -> FilePath -> Eff es Texture
loadImageTexture r p = send $ LoadImageTexture r p

runImageE :: (IOE :> es) => Eff (ImageE : es) a -> Eff es a
runImageE = interpret $ \env -> \case
    LoadImageSurface p -> localSeqUnlift env $ const (loadImageSurface' p)
    LoadImageTexture r p -> localSeqUnlift env $ const (loadImageTexture' r p)

--

loadImageSurface' :: (MonadIO m) => FilePath -> m Surface
loadImageSurface' path =
    liftIO $ withCString path $ \cstr -> do
        Surface <$> Raw.loadImage cstr

loadImageTexture' :: (MonadIO m) => Renderer -> FilePath -> m Texture
loadImageTexture' (Renderer rptr) path =
    liftIO $ withCString path $ \cstr -> do
        Texture <$> Raw.loadImageTexture rptr cstr
