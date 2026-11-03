{-# LANGUAGE OverloadedStrings #-}

module Runtime.Configuration where

import Data.Text (Text)
import Data.YAML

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
