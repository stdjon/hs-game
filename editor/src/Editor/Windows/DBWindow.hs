{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}

module Editor.Windows.DBWindow where

import DB.Database
import DB.Schema
import Editor.AppState
import Editor.Configuration

import Control.Monad (forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Reader (runReaderT)
import Control.Monad.Trans.State.Lazy (gets)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Text (Text)
import Database.Esqueleto.Experimental (
    Value,
    delete,
    from,
    insert,
    select,
    table,
    unValue,
    val,
    where_,
    (==.),
    (^.),
 )
import DearImGui

dbWindow :: AppState'
dbWindow = do
    dbpath <- cfgDatabasePath <$> gets configuration
    db <- gets database
    user <- gets userField
    liftIO $
        flip runReaderT db $
            withWindowOpen "DB" $ do
                text $ "DB: " <> dbpath
                void $ inputText "##1" user 100
                sameLine
                button "Add" >>= \clicked ->
                    when clicked $ runDB $ addUser user
                sameLine
                button "Remove" >>= \clicked ->
                    when clicked $ runDB $ removeUser user
                sql <- runDB query
                forM_ sql $ \v ->
                    bulletText (unValue v)
  where
    query :: DBAction [Value Text]
    query = select $ do
        users <- from $ table @Users
        return $ users ^. UsersName

    addUser :: IORef Text -> DBAction ()
    addUser nameRef = do
        name <- liftIO $ readIORef nameRef
        void $ insert $ Users name
        liftIO $ writeIORef nameRef ""

    removeUser :: IORef Text -> DBAction ()
    removeUser nameRef = do
        name <- liftIO $ readIORef nameRef
        delete $ do
            u <- from $ table @Users
            where_ (u ^. UsersName ==. val name)
        liftIO $ writeIORef nameRef ""
