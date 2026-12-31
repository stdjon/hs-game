{-# LANGUAGE TemplateHaskell #-}

module Persist.Internal where

import Language.Haskell.TH.Lib (DecsQ)
import Language.Haskell.TH.Syntax (Name)
import Optics.TH (classUnderscoreNoPrefixFields, makeFieldLabelsWith)

makeCustomFieldLabels :: Name -> DecsQ
makeCustomFieldLabels = makeFieldLabelsWith classUnderscoreNoPrefixFields
