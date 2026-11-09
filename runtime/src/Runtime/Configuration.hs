{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Configuration where

import qualified Share.Configuration as K

import Data.Text (Text)
import Effectful
import Effectful.Dispatch.Dynamic

type Configuration = K.Configuration

cfgDatabasePath :: Configuration -> Text
cfgDatabasePath = K.cfgDatabasePath

--

data ConfigurationE :: Effect where
    ReadConfigFile :: FilePath -> ConfigurationE m (Maybe Configuration)
    WriteConfigFile :: FilePath -> Configuration -> ConfigurationE m ()

type instance DispatchOf ConfigurationE = Dynamic

readConfigFile ::
    (ConfigurationE :> es) => FilePath -> Eff es (Maybe Configuration)
readConfigFile p = send $ ReadConfigFile p

writeConfigFile ::
    (ConfigurationE :> es) => FilePath -> Configuration -> Eff es ()
writeConfigFile p c = send $ WriteConfigFile p c

runConfigurationE :: (IOE :> es) => Eff (ConfigurationE : es) a -> Eff es a
runConfigurationE = interpret $ \env -> \case
    ReadConfigFile p -> localSeqUnlift env $ const (readConfigFile' p)
    WriteConfigFile p c -> localSeqUnlift env $ const (writeConfigFile' p c)

--

readConfigFile' :: (IOE :> es) => FilePath -> Eff es (Maybe Configuration)
readConfigFile' path = liftIO $ K.readConfigFile path

writeConfigFile' :: (IOE :> es) => FilePath -> Configuration -> Eff es ()
writeConfigFile' path conf = liftIO $ K.writeConfigFile path conf
