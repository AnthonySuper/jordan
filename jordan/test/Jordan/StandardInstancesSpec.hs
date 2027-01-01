{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Jordan.StandardInstancesSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), picosecondsToDiffTime)
import Data.UUID.Types (UUID)
import qualified Data.UUID.Types as UUID
import Data.Word (Word16, Word32, Word64, Word8)
import Jordan
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Test.QuickCheck.Utf8 (genValidUtf8)

parseAll :: (FromJSON a, Eq a, Show a) => BS.ByteString -> a -> Expectation
parseAll raw expected = do
  parseFast raw `shouldBe` Right expected
  parseViaAttoparsec raw `shouldBe` Right expected
  parseOrReport raw `shouldBe` Right expected

rejectAll :: forall a. (FromJSON a, Show a) => BS.ByteString -> Expectation
rejectAll raw = do
  parseFast @a raw `shouldSatisfy` isLeft
  parseViaAttoparsec @a raw `shouldSatisfy` isLeft
  parseOrReport @a raw `shouldSatisfy` isLeft

roundTripAll :: (FromJSON a, ToJSON a, Eq a, Show a) => a -> Expectation
roundTripAll val = parseAll (LBS.toStrict (toJSONViaBuilder val)) val

roundTripProp :: (FromJSON a, ToJSON a, Eq a, Show a) => a -> Property
roundTripProp val =
  let encoded = LBS.toStrict (toJSONViaBuilder val)
   in counterexample (show encoded) $
        conjoin
          [ parseFast encoded === Right val,
            parseViaAttoparsec encoded === Right val,
            parseOrReport encoded === Right val
          ]

genUUID :: Gen UUID
genUUID = UUID.fromWords <$> arbitrary <*> arbitrary <*> arbitrary <*> arbitrary

genUTCTime :: Gen UTCTime
genUTCTime = do
  y <- choose (1970, 2100)
  m <- choose (1, 12)
  d <- choose (1, 28)
  secs <- choose (0 :: Integer, 86399)
  picos <- oneof [pure 0, choose (0 :: Integer, 999999999999)]
  pure $ UTCTime (fromGregorian y m d) (picosecondsToDiffTime (secs * 1000000000000 + picos))

spec :: Spec
spec = describe "Standard FromJSON / ToJSON instances" $ do
  describe "signed and unsigned integer types" $ do
    it "round-trips boundary values for all signed and unsigned types" $ do
      roundTripAll (minBound :: Int8)
      roundTripAll (maxBound :: Int8)
      roundTripAll (0 :: Int8)
      roundTripAll (minBound :: Int16)
      roundTripAll (maxBound :: Int16)
      roundTripAll (minBound :: Int32)
      roundTripAll (maxBound :: Int32)
      roundTripAll (minBound :: Int64)
      roundTripAll (maxBound :: Int64)
      roundTripAll (minBound :: Word)
      roundTripAll (maxBound :: Word)
      roundTripAll (minBound :: Word8)
      roundTripAll (maxBound :: Word8)
      roundTripAll (minBound :: Word16)
      roundTripAll (maxBound :: Word16)
      roundTripAll (minBound :: Word32)
      roundTripAll (maxBound :: Word32)
      roundTripAll (minBound :: Word64)
      roundTripAll (maxBound :: Word64)

    it "accepts exact scientific integers like 1e2 and 42.0" $ do
      parseAll "1e2" (100 :: Word8)
      parseAll "42.0" (42 :: Int8)

    it "rejects out-of-bounds values instead of wrapping" $ do
      rejectAll @Int8 "128"
      rejectAll @Int8 "-129"
      rejectAll @Int16 "32768"
      rejectAll @Int16 "-32769"
      rejectAll @Int32 "2147483648"
      rejectAll @Int32 "-2147483649"
      rejectAll @Int64 "9223372036854775808"
      rejectAll @Int64 "-9223372036854775809"
      rejectAll @Word "-1"
      rejectAll @Word8 "-1"
      rejectAll @Word8 "256"
      rejectAll @Word16 "-1"
      rejectAll @Word16 "65536"
      rejectAll @Word32 "-1"
      rejectAll @Word32 "4294967296"
      rejectAll @Word64 "-1"
      rejectAll @Word64 "18446744073709551616"

    it "rejects fractional numbers, huge exponents, and wrong JSON types" $ do
      rejectAll @Int8 "1.5"
      rejectAll @Word8 "2.5"
      rejectAll @Int32 "1e1000000000"
      rejectAll @Word64 "1e1000000000"
      rejectAll @Word8 "\"42\""
      rejectAll @Int16 "true"

    prop "Int8 round-trips" $ \(x :: Int8) -> roundTripProp x
    prop "Int16 round-trips" $ \(x :: Int16) -> roundTripProp x
    prop "Int32 round-trips" $ \(x :: Int32) -> roundTripProp x
    prop "Int64 round-trips" $ \(x :: Int64) -> roundTripProp x
    prop "Word round-trips" $ \(x :: Word) -> roundTripProp x
    prop "Word8 round-trips" $ \(x :: Word8) -> roundTripProp x
    prop "Word16 round-trips" $ \(x :: Word16) -> roundTripProp x
    prop "Word32 round-trips" $ \(x :: Word32) -> roundTripProp x
    prop "Word64 round-trips" $ \(x :: Word64) -> roundTripProp x

  describe "Set and NonEmpty" $ do
    it "round-trips Set and deduplicates duplicate inputs" $ do
      roundTripAll (Set.empty :: Set.Set Int)
      roundTripAll (Set.fromList [1 :: Int, 2, 3])
      parseAll "[3, 1, 2, 1, 3]" (Set.fromList [1 :: Int, 2, 3])

    it "round-trips NonEmpty and rejects empty arrays" $ do
      roundTripAll (1 NE.:| ([] :: [Int]))
      roundTripAll ("a" NE.:| ["b", "c"] :: NE.NonEmpty Text)
      rejectAll @(NE.NonEmpty Int) "[]"

    prop "Set Int round-trips" $ \(xs :: [Int]) -> roundTripProp (Set.fromList xs)
    prop "NonEmpty Int round-trips" $ \(x :: Int) (xs :: [Int]) -> roundTripProp (x NE.:| xs)

  describe "tuples" $ do
    it "round-trips 2-, 3-, 4-, and 5-tuples" $ do
      roundTripAll (1 :: Int, "hello" :: Text)
      roundTripAll (True, 42 :: Word16, Just ("ok" :: Text))
      roundTripAll (1 :: Int8, 2 :: Word8, "three" :: Text, False)
      roundTripAll (1 :: Int, 2 :: Int, 3 :: Int, 4 :: Int, 5 :: Int)

    it "rejects arrays with wrong length for tuples" $ do
      rejectAll @(Int, Int) "[]"
      rejectAll @(Int, Int) "[1]"
      rejectAll @(Int, Int) "[1, 2, 3]"
      rejectAll @(Int, Text, Bool) "[1, \"a\"]"
      rejectAll @(Int, Text, Bool) "[1, \"a\", true, 4]"

    prop "(Int, Bool) round-trips" $ \(t :: (Int, Bool)) -> roundTripProp t
    prop "(Int, Text, Word32) round-trips" $
      forAll ((,,) <$> arbitrary <*> genValidUtf8 <*> arbitrary) $ \(t :: (Int, Text, Word32)) ->
        roundTripProp t
    prop "(Int8, Word16, Bool, Int32) round-trips" $ \(t :: (Int8, Word16, Bool, Int32)) ->
      roundTripProp t

  describe "UUID" $ do
    it "round-trips UUID values and Map UUID keys" $ do
      let Just u = UUID.fromText "550e8400-e29b-41d4-a716-446655440000"
      LBS.toStrict (toJSONViaBuilder u) `shouldBe` "\"550e8400-e29b-41d4-a716-446655440000\""
      roundTripAll u
      parseAll "\"550E8400-E29B-41D4-A716-446655440000\"" u
      roundTripAll (Map.singleton u (99 :: Int))

    it "rejects invalid UUID strings and keys" $ do
      rejectAll @UUID "\"not-a-uuid\""
      rejectAll @UUID "\"550e8400-e29b-41d4-a716-44665544000\""
      rejectAll @UUID "12345"
      rejectAll @(Map.Map UUID Int) "{\"not-a-uuid\": 1}"

    prop "UUID round-trips" $ forAll genUUID roundTripProp
    prop "Map UUID Int round-trips" $
      forAll (Map.fromList <$> listOf ((,) <$> genUUID <*> arbitrary)) $ \(m :: Map.Map UUID Int) ->
        roundTripProp m

  describe "UTCTime" $ do
    it "round-trips RFC 3339 timestamps with and without fractional seconds" $ do
      let t0 = UTCTime (fromGregorian 2026 1 15) 45296
          tFrac = UTCTime (fromGregorian 2026 1 15) (picosecondsToDiffTime (45296 * 1000000000000 + 123456000000))
      LBS.toStrict (toJSONViaBuilder t0) `shouldBe` "\"2026-01-15T12:34:56Z\""
      LBS.toStrict (toJSONViaBuilder tFrac) `shouldBe` "\"2026-01-15T12:34:56.123456Z\""
      roundTripAll t0
      roundTripAll tFrac
      roundTripAll (Map.singleton t0 ("event" :: Text))
      let tNegYear = UTCTime (fromGregorian (-42) 6 15) 3600
          tFarFuture = UTCTime (fromGregorian 12345 12 31) 43200
      roundTripAll tNegYear
      roundTripAll tFarFuture
      roundTripAll (Map.fromList [(tNegYear, 1 :: Int), (tFarFuture, 2)])

    it "accepts timezone offsets, lowercase t/z, and leap seconds" $ do
      let expected = UTCTime (fromGregorian 2026 1 15) 45296
      parseAll "\"2026-01-15T14:34:56+02:00\"" expected
      parseAll "\"2026-01-15T07:34:56-05:00\"" expected
      parseAll "\"2026-01-15T14:34:56+0200\"" expected
      parseAll "\"2026-01-15t12:34:56z\"" expected
      parseAll "\"2026-01-01T01:00:00+02:00\"" (UTCTime (fromGregorian 2025 12 31) (23 * 3600))
      parseAll "\"2026-01-15T23:59:60Z\"" (UTCTime (fromGregorian 2026 1 15) 86400)
      parseAll "\"2026-01-15T18:59:60-05:00\"" (UTCTime (fromGregorian 2026 1 15) 86400)
      parseAll "\"2026-01-16T00:59:60+01:00\"" (UTCTime (fromGregorian 2026 1 15) 86400)

    it "rejects invalid timestamps, missing timezones, and bad dates" $ do
      rejectAll @UTCTime "\"not-a-timestamp\""
      rejectAll @UTCTime "\"2026-01-15T12:34:56\""
      rejectAll @UTCTime "\"2026-02-30T00:00:00Z\""
      rejectAll @UTCTime "\"2026-01-15T25:00:00Z\""
      rejectAll @UTCTime "\"2026-01-15T12:60:00Z\""
      rejectAll @UTCTime "\"2026-01-15T12:34:56.Z\""
      rejectAll @UTCTime "\"2026-01-15T12:00:60Z\""
      rejectAll @UTCTime "\"2026-01-15T12:00:60+01:00\""
      rejectAll @UTCTime "\"2026-01-15T23:59:60+01:00\""
      rejectAll @UTCTime "\"2026-01-15T12:34:56Zextra\""
      rejectAll @(Map.Map UTCTime Int) "{\"bad-time\": 1}"

    prop "UTCTime round-trips" $ forAll genUTCTime roundTripProp
    prop "Map UTCTime Int round-trips" $
      forAll (Map.fromList <$> listOf ((,) <$> genUTCTime <*> arbitrary)) $ \(m :: Map.Map UTCTime Int) ->
        roundTripProp m
