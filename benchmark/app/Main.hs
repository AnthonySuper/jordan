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
import Data.Aeson ((.=))
import qualified Data.Aeson as A
import Data.Bifunctor
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BS8
import Data.ByteString.Lazy (fromStrict, toStrict)
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isRight)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Generics (Generic)
import qualified Jordan as J
import Jordan.Benchmark.GeoJSON (FeatureCollection)
import Jordan.Benchmark.OnlyWanted (OnlyWanted)
import Jordan.Benchmark.Unions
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

instance J.ToJSON ApiEvent where
  toJSON =
    J.serializeObject $
      J.divide
        (\e -> (evId e, (evUser e, (evScore e, (evActive e, evNote e)))))
        (J.serializeField "id")
        ( J.divide
            id
            (J.serializeField "user")
            ( J.divide
                id
                (J.serializeField "score")
                ( J.divide
                    id
                    (J.serializeField "active")
                    (J.serializeJust "note" J.toJSON)
                )
            )
        )
  {-# INLINE toJSON #-}

instance A.ToJSON ApiEvent where
  toJSON e =
    A.object $
      [ "id" .= evId e,
        "user" .= evUser e,
        "score" .= evScore e,
        "active" .= evActive e
      ]
        ++ maybe [] (\n -> ["note" .= n]) (evNote e)
  toEncoding e =
    A.pairs $
      "id" .= evId e
        <> "user" .= evUser e
        <> "score" .= evScore e
        <> "active" .= evActive e
        <> foldMap ("note" .=) (evNote e)
  {-# INLINE toEncoding #-}

data GenericEvent = GenericEvent
  { geId :: !Int,
    geUser :: !Text,
    geScore :: !Double,
    geActive :: !Bool,
    geNote :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, J.FromJSON, J.ToJSON)

aesonGenericOpts :: A.Options
aesonGenericOpts = A.defaultOptions {A.omitNothingFields = True}

instance A.ToJSON GenericEvent where
  toJSON = A.genericToJSON aesonGenericOpts
  toEncoding = A.genericToEncoding aesonGenericOpts
  {-# INLINE toEncoding #-}

instance A.FromJSON GenericEvent where
  parseJSON = A.genericParseJSON aesonGenericOpts

mkGenericEvents :: Int -> [GenericEvent]
mkGenericEvents n =
  [ GenericEvent
      { geId = i,
        geUser = "user_" <> T.pack (show i),
        geScore = fromIntegral i * 1.25,
        geActive = even i,
        geNote = if i `mod` 3 == 0 then Just "some note text" else Nothing
      }
    | i <- [1 .. n]
  ]

mkEventMap :: Int -> Map.Map Text ApiEvent
mkEventMap n =
  Map.fromList
    [ ( "event_" <> T.pack (show i),
        ApiEvent
          { evId = i,
            evUser = "user_" <> T.pack (show i),
            evScore = fromIntegral i * 1.25,
            evActive = even i,
            evNote = if i `mod` 3 == 0 then Just "some note text" else Nothing
          }
      )
      | i <- [1 .. n]
    ]

data UserRecord = UserRecord
  { urId :: !Int,
    urName :: !Text,
    urEmail :: !Text,
    urAdmin :: !Bool,
    urBio :: !(Maybe Text)
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, J.FromJSON, J.ToJSON)

instance A.ToJSON UserRecord where
  toJSON = A.genericToJSON aesonGenericOpts
  toEncoding = A.genericToEncoding aesonGenericOpts
  {-# INLINE toEncoding #-}

instance A.FromJSON UserRecord where
  parseJSON = A.genericParseJSON aesonGenericOpts

mkUserRecords :: Int -> [UserRecord]
mkUserRecords n =
  [ UserRecord
      { urId = i,
        urName = "user_" <> T.pack (show i),
        urEmail = "user_" <> T.pack (show i) <> "@example.com",
        urAdmin = even i,
        urBio = if i `mod` 3 == 0 then Just "software engineer" else Nothing
      }
    | i <- [1 .. n]
  ]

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

verifyToJSON :: (Eq p, Show p, A.FromJSON p, A.ToJSON p, J.FromJSON p, J.ToJSON p) => String -> p -> IO ()
verifyToJSON label val = do
  let jBS = toStrict $ J.toJSONViaBuilder val
      aBS = toStrict $ A.encode val
  case (A.decodeStrict' jBS, J.parseFast jBS, A.decodeStrict' aBS) of
    (Just aFromJ, Right jFromJ, Just aFromA)
      | aFromJ == val && jFromJ == val && aFromA == val -> pure ()
      | otherwise -> error $ label <> " (ToJSON): round-trip mismatch!"
    _ -> error $ label <> " (ToJSON): failed to decode serialized output!"

makeEncodeBench ::
  (A.ToJSON p, J.ToJSON p, NFData p) =>
  String ->
  p ->
  Benchmark
makeEncodeBench label val =
  bgroup
    ("ToJSON: " <> label)
    [ bench "Jordan toJSONViaBuilder (nf)" $ nf J.toJSONViaBuilder val,
      bench "Aeson encode / toEncoding (nf)" $ nf A.encode val,
      bench "Aeson encode via Value (nf)" $ nf (A.encode . A.toJSON) val
    ]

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
  let !fc = either error id (J.parseFast us :: Either String FeatureCollection)
      !events = either error id (J.parseFast eventsExact :: Either String [ApiEvent])
      !genEvents = mkGenericEvents 500
      !eventMap = mkEventMap 200
      !users = mkUserRecords 500
      !t5First = mkTaggedJSON 5 TagFirst False 500
      !t5Last = mkTaggedJSON 5 TagLast False 500
      !t25First = mkTaggedJSON 25 TagFirst False 500
      !t25FirstExtra = mkTaggedJSON 25 TagFirst True 500
      !t25Mid = mkTaggedJSON 25 TagMiddle False 500
      !t25Last = mkTaggedJSON 25 TagLast False 500
      !t25LastExtra = mkTaggedJSON 25 TagLast True 500
      !u10Plain = mkUntaggedJSON False 500
      !u10Extra = mkUntaggedJSON True 500
      !gs10 = mkGenSum10JSON 500
  let verifyUnion :: (Eq a, A.FromJSON a) => String -> B.ByteString -> (B.ByteString -> Either String a) -> (B.ByteString -> Either String a) -> IO ()
      verifyUnion lbl bs pFused pSeq =
        case (A.decodeStrict' bs, pFused bs, pSeq bs) of
          (Just a, Right f, Right s) | a == f && a == s -> pure ()
          _ -> error $ lbl <> ": union parse mismatch!"
  verifyUnion "Tagged 5 first" t5First (J.parseFastWith parseTagged5) (runFastArray parseTagged5Seq)
  verifyUnion "Tagged 5 last" t5Last (J.parseFastWith parseTagged5) (runFastArray parseTagged5Seq)
  verifyUnion "Tagged 25 first" t25First (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq)
  verifyUnion "Tagged 25 first+extra" t25FirstExtra (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq)
  verifyUnion "Tagged 25 middle" t25Mid (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq)
  verifyUnion "Tagged 25 last" t25Last (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq)
  verifyUnion "Tagged 25 last+extra" t25LastExtra (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq)
  verifyUnion "Untagged 10 plain" u10Plain (J.parseFastWith parseUntagged10) (runFastArray parseUntagged10Seq)
  verifyUnion "Untagged 10 extra" u10Extra (J.parseFastWith parseUntagged10) (runFastArray parseUntagged10Seq)
  verifyUnion "GenSum10" gs10 (J.parseFast :: B.ByteString -> Either String [GenSum10]) (runFastArray parseGenSum10Seq)
  let mkUnionBench :: (A.FromJSON a, NFData a) => String -> B.ByteString -> (B.ByteString -> Either String a) -> (B.ByteString -> Either String a) -> Proxy a -> Benchmark
      mkUnionBench lbl bs pFused pSeq (Proxy :: Proxy a) =
        bgroup
          ("Union: " <> lbl)
          [ bench "Jordan Fast (candidate-pruning <>)" $ nf pFused bs,
            bench "Jordan Fast (sequential <>)" $ nf pSeq bs,
            bench "Aeson decodeStrict'" $ nf (A.decodeStrict' :: B.ByteString -> Maybe a) bs
          ]
  verifyToJSON "GeoJSON of US States" fc
  verifyToJSON "500 API events" events
  verifyToJSON "500 Generic events" genEvents
  verifyToJSON "200-entry Map Text ApiEvent" eventMap
  verifyToJSON "500 Generic users (Int/Text/Bool)" users
  defaultMain $
    makeBench "GeoJSON of US States" "data/us-states.json" (Proxy :: Proxy FeatureCollection)
      <> makeBench "Object field with lots of extra keys" "data/too-many-keys.json" (Proxy :: Proxy OnlyWanted)
      <> [ makeBenchBS "500 API events (no extra keys)" eventsExact (Proxy :: Proxy [ApiEvent]),
           makeBenchBS "500 API events (with extra keys)" eventsExtra (Proxy :: Proxy [ApiEvent]),
           mkUnionBench "5-var tagged (type first)" t5First (J.parseFastWith parseTagged5) (runFastArray parseTagged5Seq) (Proxy :: Proxy [TaggedEvent]),
           mkUnionBench "5-var tagged (type last)" t5Last (J.parseFastWith parseTagged5) (runFastArray parseTagged5Seq) (Proxy :: Proxy [TaggedEvent]),
           mkUnionBench "25-var tagged (type first)" t25First (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq) (Proxy :: Proxy [TaggedEvent]),
           mkUnionBench "25-var tagged (type first + extra)" t25FirstExtra (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq) (Proxy :: Proxy [TaggedEvent]),
           mkUnionBench "25-var tagged (type middle)" t25Mid (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq) (Proxy :: Proxy [TaggedEvent]),
           mkUnionBench "25-var tagged (type last)" t25Last (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq) (Proxy :: Proxy [TaggedEvent]),
           mkUnionBench "25-var tagged (type last + extra)" t25LastExtra (J.parseFastWith parseTagged25) (runFastArray parseTagged25Seq) (Proxy :: Proxy [TaggedEvent]),
           mkUnionBench "10-var untagged structural" u10Plain (J.parseFastWith parseUntagged10) (runFastArray parseUntagged10Seq) (Proxy :: Proxy [UntaggedEvent]),
           mkUnionBench "10-var untagged structural + extra" u10Extra (J.parseFastWith parseUntagged10) (runFastArray parseUntagged10Seq) (Proxy :: Proxy [UntaggedEvent]),
           mkUnionBench "10-var Generic TagInField" gs10 (J.parseFast :: B.ByteString -> Either String [GenSum10]) (runFastArray parseGenSum10Seq) (Proxy :: Proxy [GenSum10]),
           makeEncodeBench "GeoJSON of US States" fc,
           makeEncodeBench "500 API events (hand-written)" events,
           makeEncodeBench "500 Generic events (deriving Generic)" genEvents,
           makeEncodeBench "500 Generic users (Int/Text/Bool)" users,
           makeEncodeBench "200-entry Map Text ApiEvent" eventMap
         ]

