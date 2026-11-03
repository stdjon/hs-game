{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module Runtime.Configuration where

import Control.Exception (catch)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as L
import Data.Text (Text)
import Data.YAML
import Effectful
import System.IO.Error (isDoesNotExistError)

data Configuration = Configuration {
    cfgDatabasePath :: Text,
    cfgSpareSetting :: Text
}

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

readConfigFile :: (IOE :> es) => FilePath -> Eff es (Maybe Configuration)
readConfigFile path = liftIO $ do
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

writeConfigFile :: (IOE :> es) => FilePath -> Configuration -> Eff es ()
writeConfigFile path conf =
    liftIO $
        writeFile path (C.unpack $ L.toStrict $ encode1 conf)
