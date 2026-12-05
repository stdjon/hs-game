{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module DB.Effect where

import DB.Database

import Control.Monad.Logger (runNoLoggingT)
import Data.Text (Text)
import Effectful
import Effectful.Dispatch.Dynamic

data DBE :: Effect where
    CreateDB_ :: Text -> DBE m DB
    DestroyDB_ :: DB -> DBE m ()
    RunDB_ :: DB -> DBAction a -> DBE m a

type instance DispatchOf DBE = Dynamic

createDB_ :: (DBE :> es) => Text -> Eff es DB
createDB_ cs = send $ CreateDB_ cs

destroyDB_ :: (DBE :> es) => DB -> Eff es ()
destroyDB_ db = send $ DestroyDB_ db

runDB_ :: (DBE :> es) => DB -> DBAction a -> Eff es a
runDB_ db act = send $ RunDB_ db act

runDBE :: (IOE :> es) => Eff (DBE : es) a -> Eff es a
runDBE = interpret $ \env -> \case
    CreateDB_ cs -> localSeqUnlift env $ const (runNoLoggingT $ DB.Database.createDB cs)
    DestroyDB_ db -> localSeqUnlift env $ const (DB.Database.destroyDB db)
    RunDB_ db act -> localSeqUnlift env $ const (DB.Database.runDB' db act)
