{-# LANGUAGE OverloadedStrings #-}

module Share.Configuration where

import Control.Exception (catch)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import qualified Data.ByteString.Lazy as L
import Data.Text (Text)
import Data.YAML
import System.IO.Error (isDoesNotExistError)

data Configuration = Configuration {
    cfgDatabasePath :: Text,
    cfgGameDefPath :: Text
}

instance FromYAML Configuration where
    parseYAML = withMap "Configuration" $ \m ->
        Configuration
            <$> m .:? "database-path" .!= ""
            <*> m .:? "game-def-path" .!= ""

instance ToYAML Configuration where
    toYAML (Configuration d p) =
        mapping
            [ "database-path" .= d,
              "game-def-path" .= p
            ]

myReadFile :: FilePath -> IO (Maybe String)
myReadFile p = catch (Just <$> readFile p) $ do
    \e -> if isDoesNotExistError e then return Nothing else ioError e

readConfigFile :: (MonadIO m) => FilePath -> m (Maybe Configuration)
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

writeConfigFile :: (MonadIO m) => FilePath -> Configuration -> m ()
writeConfigFile path conf =
    liftIO $
        writeFile path (C.unpack $ L.toStrict $ encode1 conf)
