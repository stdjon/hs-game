{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Editor.Windows.DBWindow where

import DB.Database
import DB.Schema
import Editor.AppState
import Editor.Configuration

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Lazy (gets)
import Control.Monad.Trans.Reader (runReaderT)
import DearImGui
import Data.Text (Text)
import Database.Esqueleto.Experimental (
    Value,
    from,
    select,
    table,
    unValue,
    (^.),
 )

dbWindow :: AppState'
dbWindow = do
    dbpath <- cfgDatabasePath <$> gets configuration
    db <- gets database
    liftIO $
        flip runReaderT db $
            withWindowOpen "DB" $ do
                text $ "DB: " <> dbpath
                sql <- runDB query
                forM_ sql $ \v ->
                    bulletText (unValue v)
  where
    query :: DBAction [Value Text]
    query = select $ do
        users <- from $ table @Users
        return $ users ^. UsersName

