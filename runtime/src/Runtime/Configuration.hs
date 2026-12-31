{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Configuration where

import qualified Persist.Bin as P
import qualified Share.Configuration as K

import Data.Text (Text)
import Effectful
import Effectful.Dispatch.Dynamic

type Configuration = K.Configuration
type GameDef = P.GameDef

cfgDatabasePath :: Configuration -> Text
cfgDatabasePath = K.cfgDatabasePath

cfgGameDefPath :: Configuration -> Text
cfgGameDefPath = K.cfgGameDefPath

--

data ConfigurationE :: Effect where
    ReadConfigFile :: FilePath -> ConfigurationE m (Maybe Configuration)
    WriteConfigFile :: FilePath -> Configuration -> ConfigurationE m ()
    ReadGameDefBS :: FilePath -> ConfigurationE m (Maybe GameDef)
    ReadGameDefYAML :: FilePath -> ConfigurationE m (Maybe GameDef)

type instance DispatchOf ConfigurationE = Dynamic

readConfigFile ::
    (ConfigurationE :> es) => FilePath -> Eff es (Maybe Configuration)
readConfigFile p = send $ ReadConfigFile p

writeConfigFile ::
    (ConfigurationE :> es) => FilePath -> Configuration -> Eff es ()
writeConfigFile p c = send $ WriteConfigFile p c

readGameDefBS :: (ConfigurationE :> es) => FilePath -> Eff es (Maybe GameDef)
readGameDefBS p = send $ ReadGameDefBS p

readGameDefYAML :: (ConfigurationE :> es) => FilePath -> Eff es (Maybe GameDef)
readGameDefYAML p = send $ ReadGameDefYAML p

runConfigurationE :: (IOE :> es) => Eff (ConfigurationE : es) a -> Eff es a
runConfigurationE = interpret $ \env -> \case
    ReadConfigFile p -> localSeqUnlift env $ const (readConfigFile' p)
    WriteConfigFile p c -> localSeqUnlift env $ const (writeConfigFile' p c)
    ReadGameDefBS p -> localSeqUnlift env $ const (readGameDefBS' p)
    ReadGameDefYAML p -> localSeqUnlift env $ const (readGameDefYAML' p)

--

readConfigFile' :: (IOE :> es) => FilePath -> Eff es (Maybe Configuration)
readConfigFile' path = liftIO $ K.readConfigFile path

writeConfigFile' :: (IOE :> es) => FilePath -> Configuration -> Eff es ()
writeConfigFile' path conf = liftIO $ K.writeConfigFile path conf

readGameDefBS' :: (IOE :> es) => FilePath -> Eff es (Maybe GameDef)
readGameDefBS' path = liftIO $ P.readGameDefBS path

readGameDefYAML' :: (IOE :> es) => FilePath -> Eff es (Maybe GameDef)
readGameDefYAML' path = liftIO $ P.readGameDefYAML path
