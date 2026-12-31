module Editor.Configuration where

import qualified Share.Configuration as K

import Control.Monad.IO.Class (MonadIO)
import Data.Text (Text)

type Configuration = K.Configuration

cfgDatabasePath :: Configuration -> Text
cfgDatabasePath = K.cfgDatabasePath

cfgGameDefPath :: Configuration -> Text
cfgGameDefPath = K.cfgGameDefPath

readConfigFile :: (MonadIO m) => FilePath -> m (Maybe Configuration)
readConfigFile = K.readConfigFile

writeConfigFile :: (MonadIO m) => FilePath -> Configuration -> m ()
writeConfigFile = K.writeConfigFile
