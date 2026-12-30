{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Jordan.Benchmark.GeoJSON where

import Control.Applicative (Alternative ((<|>)))
import Control.DeepSeq
import Data.Aeson ((.:), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Encoding as AE
import qualified Data.ByteString.Lazy as LBS
import Data.Text (Text)
import GHC.Generics
import qualified Jordan as J
import Jordan.ToJSON.Class (serializeItem)

data Point = Point {x :: Double, y :: Double}
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON Point where
  fromJSON =
    J.nameParser "GeoJSON.Point.Input" $
      J.parseTuple $
        Point <$> J.consumeItem <*> J.consumeItem
  {-# INLINE fromJSON #-}

instance A.FromJSON Point where
  parseJSON o = do
    x <- A.parseJSON o
    case x of
      [x, y] -> pure $ Point x y
      _ -> fail "bad point"

instance J.ToJSON Point where
  toJSON =
    J.nameSerializer "GeoJSON.Point.Output" $
      J.serializeTuple $
        J.divide (\p -> (x p, y p)) serializeItem serializeItem
  {-# INLINE toJSON #-}

instance A.ToJSON Point where
  toJSON (Point px py) = A.toJSON [px, py]
  toEncoding (Point px py) = AE.list AE.double [px, py]
  {-# INLINE toEncoding #-}

newtype LineString = LineString {getLineString :: [Point]}
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON LineString where
  fromJSON = J.nameParser "GeoJSON.LineString.Input" $ LineString <$> J.parseArray
  {-# INLINE fromJSON #-}

instance A.FromJSON LineString where
  parseJSON o = LineString <$> A.parseJSON o
  {-# INLINE parseJSON #-}

instance J.ToJSON LineString where
  toJSON = J.nameSerializer "GeoJSON.LineString.Output" $ J.contramap getLineString J.serializeArray
  {-# INLINE toJSON #-}

instance A.ToJSON LineString where
  toJSON = A.toJSON . getLineString
  toEncoding = A.toEncoding . getLineString
  {-# INLINE toEncoding #-}

data PolygonCoordinates = PolygonCoordinates
  { boundary :: LineString,
    holes :: [LineString]
  }
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON PolygonCoordinates where
  fromJSON =
    J.nameParser "GeoJSON.Polygon.Coordinates" $
      J.validateJSON $
        mapCoords <$> J.fromJSON
    where
      mapCoords (x : xs) = Right (PolygonCoordinates x xs)
      mapCoords [] = Left "Illegal empty polygon array"

instance A.FromJSON PolygonCoordinates where
  parseJSON o = do
    res <- A.parseJSON o
    case res of
      (x : xs) -> pure $ PolygonCoordinates x xs
      _ -> fail "Not enough stuff"

instance J.ToJSON PolygonCoordinates where
  toJSON =
    J.nameSerializer "GeoJSON.Polygon.Coordinates.Output" $
      J.contramap (\pc -> boundary pc : holes pc) J.serializeArray
  {-# INLINE toJSON #-}

instance A.ToJSON PolygonCoordinates where
  toJSON pc = A.toJSON (boundary pc : holes pc)
  toEncoding pc = A.toEncoding (boundary pc : holes pc)
  {-# INLINE toEncoding #-}

newtype Polygon = Polygon
  { getPolygon :: PolygonCoordinates
  }
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON Polygon where
  fromJSON =
    J.nameParser "GeoJSON.Polygon.Input" $
      J.parseObject
        ( J.parseFieldWith @_ @() "type" (J.parseTextConstant "Polygon")
            *> J.parseFieldWith "coordinates" (Polygon <$> J.fromJSON)
        )
  {-# INLINE fromJSON #-}

instance A.FromJSON Polygon where
  parseJSON (A.Object o) = do
    (t :: Text) <- o .: "type"
    case t of
      "Polygon" -> Polygon <$> o .: "coordinates"
      _ -> fail "not a polygon"
  parseJSON _ = fail "not a polygon"

instance J.ToJSON Polygon where
  toJSON =
    J.nameSerializer "GeoJSON.Polygon.Output" $
      J.serializeObject $
        J.divide
          (\p -> ((), getPolygon p))
          (J.serializeFieldWith "type" (J.serializeTextConstant "Polygon"))
          (J.serializeField "coordinates")
  {-# INLINE toJSON #-}

instance A.ToJSON Polygon where
  toJSON (Polygon c) = A.object ["type" .= ("Polygon" :: Text), "coordinates" .= c]
  toEncoding (Polygon c) = A.pairs ("type" .= ("Polygon" :: Text) <> "coordinates" .= c)
  {-# INLINE toEncoding #-}

newtype MultiPolygon = MultiPolygon {polygons :: [Polygon]}
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON MultiPolygon where
  fromJSON =
    J.parseObject $
      J.parseFieldWith @_ @() "type" (J.parseTextConstant "MultiPolygon")
        *> J.parseFieldWith "coordinates" (MultiPolygon . map Polygon <$> J.fromJSON)

instance A.FromJSON MultiPolygon where
  parseJSON (A.Object o) = do
    (t :: Text) <- o .: "type"
    case t of
      "MultiPolygon" ->
        MultiPolygon . map Polygon <$> o .: "coordinates"
      _ -> fail "not a multipolygon"
  parseJSON _ = fail "not a multipolygon"

instance J.ToJSON MultiPolygon where
  toJSON =
    J.serializeObject $
      J.divide
        (\mp -> ((), map getPolygon (polygons mp)))
        (J.serializeFieldWith "type" (J.serializeTextConstant "MultiPolygon"))
        (J.serializeField "coordinates")
  {-# INLINE toJSON #-}

instance A.ToJSON MultiPolygon where
  toJSON (MultiPolygon ps) = A.object ["type" .= ("MultiPolygon" :: Text), "coordinates" .= map getPolygon ps]
  toEncoding (MultiPolygon ps) = A.pairs ("type" .= ("MultiPolygon" :: Text) <> "coordinates" .= map getPolygon ps)
  {-# INLINE toEncoding #-}

data Geometry
  = GPoint Point
  | GLineString LineString
  | GPolygon Polygon
  | GMultiPolygon MultiPolygon
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON Geometry where
  fromJSON =
    J.nameParser "GeoJSON.Geometry.Input" $
      (GPoint <$> J.fromJSON)
        <> (GLineString <$> J.fromJSON)
        <> (GPolygon <$> J.fromJSON)
        <> (GMultiPolygon <$> J.fromJSON)

instance A.FromJSON Geometry where
  parseJSON v =
    (GPoint <$> A.parseJSON v)
      <|> (GLineString <$> A.parseJSON v)
      <|> (GPolygon <$> A.parseJSON v)
      <|> (GMultiPolygon <$> A.parseJSON v)

instance J.ToJSON Geometry where
  toJSON =
    J.nameSerializer "GeoJSON.Geometry.Output" $
      J.select
        ( \g -> case g of
            GPoint p -> Left p
            GLineString ls -> Right (Left ls)
            GPolygon pg -> Right (Right (Left pg))
            GMultiPolygon mp -> Right (Right (Right mp))
        )
        J.toJSON
        ( J.select
            id
            J.toJSON
            (J.select id J.toJSON J.toJSON)
        )
  {-# INLINE toJSON #-}

instance A.ToJSON Geometry where
  toJSON (GPoint p) = A.toJSON p
  toJSON (GLineString ls) = A.toJSON ls
  toJSON (GPolygon pg) = A.toJSON pg
  toJSON (GMultiPolygon mp) = A.toJSON mp
  toEncoding (GPoint p) = A.toEncoding p
  toEncoding (GLineString ls) = A.toEncoding ls
  toEncoding (GPolygon pg) = A.toEncoding pg
  toEncoding (GMultiPolygon mp) = A.toEncoding mp
  {-# INLINE toEncoding #-}

newtype Feature = Feature
  {geometry :: Geometry}
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON Feature where
  fromJSON =
    J.nameParser "GeoJSON.Feature.Input" $
      J.parseObject $
        J.parseFieldWith @_ @() "type" (J.parseTextConstant "Feature")
          *> (Feature <$> J.parseField "geometry")
  {-# INLINE fromJSON #-}

instance A.FromJSON Feature where
  parseJSON (A.Object o) = do
    (t :: Text) <- o .: "type"
    case t of
      "Feature" -> Feature <$> o .: "geometry"
      _ -> fail "bad type"
  parseJSON _ = fail "not an object"

instance J.ToJSON Feature where
  toJSON =
    J.nameSerializer "GeoJSON.Feature.Output" $
      J.serializeObject $
        J.divide
          (\f -> ((), geometry f))
          (J.serializeFieldWith "type" (J.serializeTextConstant "Feature"))
          (J.serializeField "geometry")
  {-# INLINE toJSON #-}

instance A.ToJSON Feature where
  toJSON (Feature g) = A.object ["type" .= ("Feature" :: Text), "geometry" .= g]
  toEncoding (Feature g) = A.pairs ("type" .= ("Feature" :: Text) <> "geometry" .= g)
  {-# INLINE toEncoding #-}

newtype FeatureCollection = FeatureCollection {features :: [Feature]}
  deriving (Show, Read, Eq, Ord, Generic)
  deriving anyclass (NFData)

instance J.FromJSON FeatureCollection where
  fromJSON =
    J.nameParser "GeoJSON.FeatureCollection.Input" $
      J.parseObject $
        J.parseFieldWith @_ @() "type" (J.parseTextConstant "FeatureCollection")
          *> (FeatureCollection <$> J.parseField "features")
  {-# INLINE fromJSON #-}

instance A.FromJSON FeatureCollection where
  parseJSON (A.Object o) = do
    (r :: Text) <- o .: "type"
    case r of
      "FeatureCollection" -> FeatureCollection <$> o .: "features"
      _ -> fail "wrong type"
  parseJSON _ = fail "not an object"

instance J.ToJSON FeatureCollection where
  toJSON =
    J.nameSerializer "GeoJSON.FeatureCollection.Output" $
      J.serializeObject $
        J.divide
          (\fc -> ((), features fc))
          (J.serializeFieldWith "type" (J.serializeTextConstant "FeatureCollection"))
          (J.serializeField "features")
  {-# INLINE toJSON #-}

instance A.ToJSON FeatureCollection where
  toJSON (FeatureCollection fs) = A.object ["type" .= ("FeatureCollection" :: Text), "features" .= fs]
  toEncoding (FeatureCollection fs) = A.pairs ("type" .= ("FeatureCollection" :: Text) <> "features" .= fs)
  {-# INLINE toEncoding #-}
