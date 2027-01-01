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
import qualified Data.Map as M
import qualified Data.Text as T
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

data BodyDef = BodyDef {
    _type :: Int,
    _position :: Vec2,
    _rotation :: Double
}
    deriving (Eq, Generic, P.Persist, Show)

data ShapeDef = ShapeDef {
    _type :: Int,
    _position :: Vec2,
    _rotation :: Double
}
    deriving (Eq, Generic, P.Persist, Show)

data GameDef = GameDef {
    _worldDef :: WorldDef,
    _bodyDefs :: M.Map T.Text BodyDef,
    _shapeDefs :: M.Map T.Text ShapeDef
}
    deriving (Eq, Generic, P.Persist, Show)

--

makeCustomFieldLabels ''Vec2
makeCustomFieldLabels ''WorldDef
makeCustomFieldLabels ''BodyDef
makeCustomFieldLabels ''ShapeDef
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

instance FromYAML BodyDef where
    parseYAML = withMap "BodyDef" $ \w ->
        BodyDef
            <$> w .: "type"
            <*> w .: "position"
            <*> w .: "rotation"
instance ToYAML BodyDef where
    toYAML w =
        mapping
            [ "type" .= (w ^. #type),
              "position" .= (w ^. #position),
              "rotation" .= (w ^. #rotation)
            ]

instance FromYAML ShapeDef where
    parseYAML = withMap "ShapeDef" $ \w ->
        ShapeDef
            <$> w .: "type"
            <*> w .: "position"
            <*> w .: "rotation"
instance ToYAML ShapeDef where
    toYAML w =
        mapping
            [ "type" .= (w ^. #type),
              "position" .= (w ^. #position),
              "rotation" .= (w ^. #rotation)
            ]

instance FromYAML GameDef where
    parseYAML = withMap "GameDef" $ \w ->
        GameDef
            <$> w .: "worldDef"
            <*> w .: "bodyDefs"
            <*> w .: "shapeDefs"
instance ToYAML GameDef where
    toYAML w =
        mapping
            [ "worldDef" .= (w ^. #worldDef),
              "bodyDefs" .= (w ^. #bodyDefs),
              "shapeDefs" .= (w ^. #shapeDefs)
            ]

--

type DecodeGameDef = ByteString -> Either String GameDef
type EncodeGameDef = GameDef -> ByteString

byteStringToGameDef :: DecodeGameDef
byteStringToGameDef = P.decode

gameDefToByteString :: EncodeGameDef
gameDefToByteString = P.encode

yamlToGameDef :: DecodeGameDef
yamlToGameDef bs =
    let lbs = B.fromStrict bs
    in either
        (\(loc, err) -> Left $ prettyPosWithSource loc lbs err)
        (Right . id)
        (decode1 lbs)

gameDefToYAML :: EncodeGameDef
gameDefToYAML = B.toStrict . encode1

myReadFile :: FilePath -> IO (Maybe ByteString)
myReadFile p = catch (Just <$> B.readFile p) $ do
    \e -> if isDoesNotExistError e then return Nothing else ioError e

readGameDef :: DecodeGameDef -> FilePath -> IO (Maybe GameDef)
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

writeGameDef :: EncodeGameDef -> GameDef -> FilePath -> IO ()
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
