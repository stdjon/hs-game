{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Persist.Bin where

import Persist.Internal

import Control.Exception (catch)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import qualified Data.Persist as P
import Data.YAML
import GHC.Generics (Generic)
import Optics.Core ((^.))
import System.IO.Error (isDoesNotExistError)

data Vec2 = Vec2 {
    _x :: Double,
    _y :: Double
}
    deriving (Eq, Generic, P.Persist, Show)

data WorldDef = WorldDef {
    _gravity :: Vec2,
    _maximumSpeed :: Double
}
    deriving (Eq, Generic, P.Persist, Show)

data GameDef = GameDef {
    _worldDef :: WorldDef
}
    deriving (Eq, Generic, P.Persist, Show)

--

makeCustomFieldLabels ''Vec2
makeCustomFieldLabels ''WorldDef
makeCustomFieldLabels ''GameDef

instance FromYAML Vec2 where
    parseYAML = withMap "Vec2" $ \v ->
        Vec2
            <$> v .: "x"
            <*> v .: "y"
instance ToYAML Vec2 where
    toYAML v =
        mapping
            [ "x" .= (v ^. #x),
              "y" .= (v ^. #y)
            ]

instance FromYAML WorldDef where
    parseYAML = withMap "WorldDef" $ \w ->
        WorldDef
            <$> w .: "gravity"
            <*> w .: "maximumSpeed"
instance ToYAML WorldDef where
    toYAML w =
        mapping
            [ "gravity" .= (w ^. #gravity),
              "maximumSpeed" .= (w ^. #maximumSpeed)
            ]

instance FromYAML GameDef where
    parseYAML = withMap "GameDef" $ \w ->
        GameDef
            <$> w .: "worldDef"
instance ToYAML GameDef where
    toYAML w =
        mapping
            [ "worldDef" .= (w ^. #worldDef)
            ]

--

byteStringToGameDef :: ByteString -> Either String GameDef
byteStringToGameDef = P.decode

gameDefToByteString :: GameDef -> ByteString
gameDefToByteString = P.encode

yamlToGameDef :: ByteString -> Either String GameDef
yamlToGameDef bs =
    let lbs = B.fromStrict bs
    in case decode1 lbs of
        Left (loc, err) -> Left $ prettyPosWithSource loc lbs err
        Right gameDef -> Right $ gameDef

gameDefToYAML :: GameDef -> ByteString
gameDefToYAML = B.toStrict . encode1

myReadFile :: FilePath -> IO (Maybe ByteString)
myReadFile p = catch (Just <$> B.readFile p) $ do
    \e -> if isDoesNotExistError e then return Nothing else ioError e

readGameDef ::
    (ByteString -> Either String GameDef) -> FilePath -> IO (Maybe GameDef)
readGameDef f path = do
    mFile <- myReadFile path
    case mFile of
        Just bs -> do
            case f bs of
                Left err -> do
                    putStrLn err
                    return Nothing
                Right gameDef -> return $ Just gameDef
        Nothing -> return Nothing

writeGameDef :: (GameDef -> ByteString) -> GameDef -> FilePath -> IO ()
writeGameDef f gameDef path = B.writeFile path $ f gameDef

--

readGameDefBS :: FilePath -> IO (Maybe GameDef)
readGameDefBS = readGameDef byteStringToGameDef

writeGameDefBS :: GameDef -> FilePath -> IO ()
writeGameDefBS = writeGameDef gameDefToByteString

readGameDefYAML :: FilePath -> IO (Maybe GameDef)
readGameDefYAML = readGameDef yamlToGameDef

writeGameDefYAML :: GameDef -> FilePath -> IO ()
writeGameDefYAML = writeGameDef gameDefToYAML
