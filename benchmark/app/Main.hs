{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Control.DeepSeq (NFData)
import Control.Monad (MonadPlus (mzero), guard)
import Criterion.Main
import qualified Data.Aeson as A
import Data.Bifunctor
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BS8
import Data.ByteString.Lazy (fromStrict, toStrict)
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isRight)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text.IO as TIO
import GHC.Generics (Generic)
import qualified Jordan as J
import Jordan.Benchmark.GeoJSON (FeatureCollection)
import Jordan.Benchmark.OnlyWanted (OnlyWanted)
import Jordan.Types.JSONError (JSONError, prettyPrintJSONError)

data ApiEvent = ApiEvent
  { evId :: !Int,
    evUser :: !Text,
    evScore :: !Double,
    evActive :: !Bool,
    evNote :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

instance J.FromJSON ApiEvent where
  fromJSON =
    J.parseObject $
      ApiEvent
        <$> J.parseField "id"
        <*> J.parseField "user"
        <*> J.parseField "score"
        <*> J.parseField "active"
        <*> J.parseFieldWithDefault "note" (Just <$> J.fromJSON) Nothing
  {-# INLINE fromJSON #-}

instance A.FromJSON ApiEvent where
  parseJSON = A.withObject "ApiEvent" $ \o ->
    ApiEvent
      <$> o A..: "id"
      <*> o A..: "user"
      <*> o A..: "score"
      <*> o A..: "active"
      <*> o A..:? "note"

mkEventsJSON :: Bool -> Int -> B.ByteString
mkEventsJSON withExtra n =
  "[" <> B.intercalate "," (map mkOne [1 .. n]) <> "]"
  where
    mkOne i =
      "{"
        <> ( if withExtra
               then
                 "\"meta\":{\"trace_id\":\"abc-123-xyz\",\"retries\":3,\"tags\":[\"prod\",\"us-east\",\"v2\"]},"
                   <> "\"timestamp\":\"2026-12-29T22:00:00Z\","
                   <> "\"headers\":{\"host\":\"api.example.com\",\"accept\":\"application/json\"},"
               else ""
           )
        <> "\"id\":"
        <> BS8.pack (show i)
        <> ",\"user\":\"user_"
        <> BS8.pack (show i)
        <> "\",\"score\":"
        <> BS8.pack (show (fromIntegral i * 1.25 :: Double))
        <> ",\"active\":"
        <> (if even i then "true" else "false")
        <> (if i `mod` 3 == 0 then ",\"note\":\"some note text\"" else "")
        <> ( if withExtra
               then ",\"raw_payload\":[1,2,3,4,5,6,7,8,9,10],\"debug\":false"
               else ""
           )
        <> "}"

data BenchmarkFiles = BenchmarkFiles
  { usStates :: B.ByteString,
    tooManyKeys :: B.ByteString
  }
  deriving (Show, Generic)

instance NFData BenchmarkFiles

readBenchmarkFiles :: IO BenchmarkFiles
readBenchmarkFiles =
  BenchmarkFiles
    <$> B.readFile "data/us-states.json"
    <*> B.readFile "data/too-many-keys.json"

benchFast (Proxy :: Proxy p) strategy bs = do
  guard True
  [bench "Jordan Fast (nf)" $ strategy (\f -> J.parseFastWith J.fromJSON f :: Either String p) bs]

benchAtto (Proxy :: Proxy p) strategy bs = do
  guard True
  [bench "Jordan Attoparsec (nf)" $ strategy (\f -> J.parseViaAttoparsecWith J.fromJSON f :: Either String p) bs]

benchRep (Proxy :: Proxy p) strategy bs = do
  guard True
  [bench "Jordan Reporting (nf)" $ strategy (\f -> J.parseOrReportWith J.fromJSON f :: Either JSONError p) bs]

benchAeson :: (A.FromJSON p, NFData p) => Proxy p -> B.ByteString -> [Benchmark]
benchAeson (Proxy :: Proxy p) bs =
  [ bench "Aeson decodeStrict' (nf)" $ nf (\f -> A.decodeStrict' f :: Maybe p) bs,
    bench "Aeson decode (nf)" $ nf (\f -> A.decode f :: Maybe p) (fromStrict bs)
  ]

makeBenchBoth ::
  (A.FromJSON p, J.FromJSON p, NFData p) =>
  String ->
  String ->
  Proxy p ->
  Benchmark
makeBenchBoth label path p@(Proxy :: Proxy p) =
  env (B.readFile path) $ \bs ->
    bgroup
      label
      $ benchFast p nf bs
        ++ benchRep p nf bs
        ++ benchAtto p nf bs
        ++ benchAeson p bs

makeBench ::
  (A.FromJSON p, J.FromJSON p, NFData p) =>
  String ->
  String ->
  Proxy p ->
  [Benchmark]
makeBench label fname p = [makeBenchBoth label fname p]

verifyEqual :: (Eq p, Show p, A.FromJSON p, J.FromJSON p) => String -> B.ByteString -> Proxy p -> IO ()
verifyEqual label bs (Proxy :: Proxy p) = do
  let rAeson = A.decodeStrict' bs :: Maybe p
      rFast = J.parseFast bs :: Either String p
      rRep = J.parseOrReport bs :: Either JSONError p
      rAtto = J.parseViaAttoparsec bs :: Either String p
  case (rAeson, rFast, rRep, rAtto) of
    (Just a, Right f, Right r, Right at)
      | a == f && a == r && a == at -> pure ()
      | otherwise -> error $ label <> ": results differ!"
    _ ->
      error $
        label
          <> ": parse failed! aeson="
          <> show (maybe False (const True) rAeson)
          <> " fast="
          <> show (isRight rFast)
          <> " rep="
          <> show (isRight rRep)
          <> " atto="
          <> show (isRight rAtto)

makeBenchBS ::
  (A.FromJSON p, J.FromJSON p, NFData p) =>
  String ->
  B.ByteString ->
  Proxy p ->
  Benchmark
makeBenchBS label bs p =
  bgroup
    label
    $ benchFast p nf bs
      ++ benchRep p nf bs
      ++ benchAtto p nf bs
      ++ benchAeson p bs

main :: IO ()
main = do
  us <- B.readFile "data/us-states.json"
  tmk <- B.readFile "data/too-many-keys.json"
  let !eventsExact = mkEventsJSON False 500
      !eventsExtra = mkEventsJSON True 500
  verifyEqual "GeoJSON of US States" us (Proxy :: Proxy FeatureCollection)
  verifyEqual "Object field with lots of extra keys" tmk (Proxy :: Proxy OnlyWanted)
  verifyEqual "500 API events (no extra keys)" eventsExact (Proxy :: Proxy [ApiEvent])
  verifyEqual "500 API events (with extra keys)" eventsExtra (Proxy :: Proxy [ApiEvent])
  defaultMain $
    makeBench "GeoJSON of US States" "data/us-states.json" (Proxy :: Proxy FeatureCollection)
      <> makeBench "Object field with lots of extra keys" "data/too-many-keys.json" (Proxy :: Proxy OnlyWanted)
      <> [ makeBenchBS "500 API events (no extra keys)" eventsExact (Proxy :: Proxy [ApiEvent]),
           makeBenchBS "500 API events (with extra keys)" eventsExtra (Proxy :: Proxy [ApiEvent])
         ]

