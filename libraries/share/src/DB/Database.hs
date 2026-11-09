{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}

module DB.Database (
    DB,
    DBAction,
    createDB,
    destroyDB,
    runDB,
    runDB',
) where

import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.IO.Unlift (MonadUnliftIO)
import Control.Monad.Logger (MonadLoggerIO)
import Control.Monad.Reader (MonadReader, ask)
import Data.Kind (Type)
import Data.Pool (Pool, destroyAllResources)
import Data.Text (Text)
import Database.Persist.Sqlite (
    SqlBackend,
    SqlPersistT,
    createSqlitePool,
    runSqlPool,
 )

newtype DB = DB (Pool SqlBackend)
type DBAction a =
    forall (m :: Type -> Type). (MonadUnliftIO m) => SqlPersistT m a

createDB :: (MonadUnliftIO m, MonadLoggerIO m) => Text -> m DB
createDB connStr = do
    backend <- createSqlitePool connStr 8
    return $ DB backend

destroyDB :: (MonadIO m) => DB -> m ()
destroyDB (DB db) = liftIO $ destroyAllResources db

runDB :: (MonadReader DB m, MonadUnliftIO m) => DBAction a -> m a
runDB action = do
    DB db <- ask
    runSqlPool action db

runDB' :: (MonadUnliftIO m) => DB -> DBAction a -> m a
runDB' (DB db) action = runSqlPool action db
