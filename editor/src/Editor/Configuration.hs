module Editor.Configuration where

import qualified Share.Configuration as K

import Control.Monad.IO.Class (MonadIO)

type Configuration = K.Configuration

readConfigFile :: (MonadIO m) => FilePath -> m (Maybe Configuration)
readConfigFile = K.readConfigFile

writeConfigFile :: (MonadIO m) => FilePath -> Configuration -> m ()
writeConfigFile = K.writeConfigFile
