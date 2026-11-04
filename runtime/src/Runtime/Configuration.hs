{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Configuration where

import Control.Exception (catch)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as L
import Data.Text (Text)
import Data.YAML
import Effectful
import Effectful.Dispatch.Dynamic
import System.IO.Error (isDoesNotExistError)

data Configuration = Configuration {
    cfgDatabasePath :: Text,
    cfgSpareSetting :: Text
}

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

instance FromYAML Configuration where
    parseYAML = withMap "Configuration" $ \m ->
        Configuration
            <$> m .: "database-path" .!= "assets/gamedb.sql"
            <*> m .: "spare-setting" .!= ""

instance ToYAML Configuration where
    toYAML (Configuration d s) =
        mapping
            [ "database-path" .= d,
              "spare-setting" .= s
            ]

myReadFile :: FilePath -> IO (Maybe String)
myReadFile p = catch (Just <$> readFile p) $ do
    \e -> if isDoesNotExistError e then return Nothing else ioError e

readConfigFile' :: (IOE :> es) => FilePath -> Eff es (Maybe Configuration)
readConfigFile' path = liftIO $ do
    mFile <- myReadFile path
    case mFile of
        Just file -> do
            let bs = B.fromStrict $ C.pack file
            case decode1 bs of
                Left (loc, err) -> do
                    putStrLn
                        $ prettyPosWithSource loc bs
                        $ "YAML error: " <> show err
                    return Nothing
                Right conf -> return conf
        Nothing -> do
            putStrLn $ "YAML error: no such file " <> show path
            return Nothing

writeConfigFile' :: (IOE :> es) => FilePath -> Configuration -> Eff es ()
writeConfigFile' path conf =
    liftIO $
        writeFile path (C.unpack $ L.toStrict $ encode1 conf)
