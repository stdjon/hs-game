{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module NK (
    NKE,
    runNKE,
    nkCreateUserFont,
    nkDestroyUserFont,
    nkCreateContextDefault,
    nkDestroyContext,
    nkForeach,
    nkClear,
    nkInputBegin,
    nkInputEnd,
    nkInputKey,
    nkInputKeyMomentary,
    nkInputChar,
    nkInputMotion,
    nkInputButton,
    nkBegin,
    nkEnd,
    nkGroupBegin,
    nkGroupEnd,
    nkText,
    nkTextWrap,
    nkButtonText,
    nkPropertyI,
    nkPropertyF,
    nkPropertyD,
    nkLayoutRowDynamic,
    nkLayoutRowStatic,
    nkLayoutRowBegin,
    nkLayoutRowPush,
    nkLayoutRowEnd,
    module NK.Init,
    module NK.Input,
    module NK.Layout,
) where

import NK.Init
import NK.Input
import NK.Layout

import Data.Int (Int8)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.TH
import Linear (V4 (..))

--

data NKE :: Effect where
    NkCreateUserFont :: Int -> Float -> NkWidthCB -> NKE m NkUserFont
    NkDestroyUserFont :: NkUserFont -> NKE m ()
    NkCreateContextDefault :: Maybe NkUserFont -> NkDrawCB -> NKE m NkContext
    NkDestroyContext :: NkContext -> NKE m ()
    NkForeach :: NkContext -> NKE m ()
    NkClear :: NkContext -> NKE m ()
    NkInputBegin :: NkContext -> NKE m ()
    NkInputEnd :: NkContext -> NKE m ()
    NkInputKey :: NkContext -> NkKeys -> Bool -> NKE m ()
    NkInputKeyMomentary :: NkContext -> NkKeys -> NKE m ()
    NkInputChar :: NkContext -> Int8 -> NKE m ()
    NkInputMotion :: NkContext -> Int -> Int -> NKE m ()
    NkInputButton :: NkContext -> NkButtons -> Int -> Int -> Bool -> NKE m ()
    NkBegin :: NkContext -> String -> V4 Float -> NkPanelFlags -> NKE m Bool
    NkEnd :: NkContext -> NKE m ()
    NkGroupBegin :: NkContext -> String -> NkPanelFlags -> NKE m Bool
    NkGroupEnd :: NkContext -> NKE m ()
    NkText :: NkContext -> String -> NkTextAlign -> NKE m ()
    NkTextWrap :: NkContext -> String -> NKE m ()
    NkButtonText :: NkContext -> String -> NKE m Bool
    NkPropertyI ::
        NkContext -> String -> Int -> Int -> Int -> Int -> Float -> NKE m Int
    NkPropertyF ::
        NkContext -> String -> Float -> Float -> Float -> Float -> Float -> NKE m Float
    NkPropertyD ::
        NkContext ->
        String ->
        Double ->
        Double ->
        Double ->
        Double ->
        Double ->
        NKE m Double
    NkLayoutRowDynamic :: NkContext -> Float -> Int -> NKE m ()
    NkLayoutRowStatic :: NkContext -> Float -> Int -> Int -> NKE m ()
    NkLayoutRowBegin :: NkContext -> NkLayoutFormat -> Float -> Int -> NKE m ()
    NkLayoutRowPush :: NkContext -> Float -> NKE m ()
    NkLayoutRowEnd :: NkContext -> NKE m ()

makeEffect ''NKE

runNKE :: (IOE :> es) => Eff (NKE : es) a -> Eff es a
runNKE = interpret $ \env -> \case
    NkCreateUserFont i h w -> localSeqUnlift env $ const (nkCreateUserFont' i h w)
    NkDestroyUserFont u -> localSeqUnlift env $ const (nkDestroyUserFont' u)
    NkCreateContextDefault u c -> localSeqUnlift env $ const (nkCreateContextDefault' u c)
    NkDestroyContext c -> localSeqUnlift env $ const (nkDestroyContext' c)
    NkForeach c -> localSeqUnlift env $ const (nkForeach' c)
    NkClear c -> localSeqUnlift env $ const (nkClear' c)
    NkInputBegin c -> localSeqUnlift env $ const (nkInputBegin' c)
    NkInputEnd c -> localSeqUnlift env $ const (nkInputEnd' c)
    NkInputKey c k d -> localSeqUnlift env $ const (nkInputKey' c k d)
    NkInputKeyMomentary c k -> localSeqUnlift env $ const (nkInputKeyMomentary' c k)
    NkInputChar c ch -> localSeqUnlift env $ const (nkInputChar' c ch)
    NkInputMotion c x y -> localSeqUnlift env $ const (nkInputMotion' c x y)
    NkInputButton c b x y d -> localSeqUnlift env $ const (nkInputButton' c b x y d)
    NkBegin c t v f -> localSeqUnlift env $ const (nkBegin' c t v f)
    NkEnd c -> localSeqUnlift env $ const (nkEnd' c)
    NkGroupBegin c t f -> localSeqUnlift env $ const (nkGroupBegin' c t f)
    NkGroupEnd c -> localSeqUnlift env $ const (nkGroupEnd' c)
    NkText c t a -> localSeqUnlift env $ const (nkText' c t a)
    NkTextWrap c t -> localSeqUnlift env $ const (nkTextWrap' c t)
    NkButtonText c t -> localSeqUnlift env $ const (nkButtonText' c t)
    NkPropertyI c n m v x s i -> localSeqUnlift env $ const (nkPropertyI' c n m v x s i)
    NkPropertyF c n m v x s i -> localSeqUnlift env $ const (nkPropertyF' c n m v x s i)
    NkPropertyD c n m v x s i -> localSeqUnlift env $ const (nkPropertyD' c n m v x s i)
    NkLayoutRowDynamic c h co -> localSeqUnlift env $ const (nkLayoutRowDynamic' c h co)
    NkLayoutRowStatic c h i co -> localSeqUnlift env $ const (nkLayoutRowStatic' c h i co)
    NkLayoutRowBegin c f h co -> localSeqUnlift env $ const (nkLayoutRowBegin' c f h co)
    NkLayoutRowPush c v -> localSeqUnlift env $ const (nkLayoutRowPush' c v)
    NkLayoutRowEnd c -> localSeqUnlift env $ const (nkLayoutRowEnd' c)

--
