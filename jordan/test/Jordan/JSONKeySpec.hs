{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Jordan.JSONKeySpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Monoid as Monoid
import qualified Data.Semigroup as Semi
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Word (Word16, Word32, Word64, Word8)
import Jordan
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

newtype ItemId = MkItemId Text
  deriving stock (Show, Eq, Ord)
  deriving newtype (FromJSONKey, ToJSONKey)

newtype UserId = MkUserId Word64
  deriving stock (Show, Eq, Ord)
  deriving newtype (FromJSONKey, ToJSONKey)

roundTripAll :: (FromJSON a, ToJSON a, Eq a, Show a) => a -> Expectation
roundTripAll val = do
  let encoded = LBS.toStrict (toJSONViaBuilder val)
  parseFast encoded `shouldBe` Right val
  parseViaAttoparsec encoded `shouldBe` Right val
  parseOrReport encoded `shouldBe` Right val

roundTripProp :: (FromJSON a, ToJSON a, Eq a, Show a) => a -> Property
roundTripProp val =
  let encoded = LBS.toStrict (toJSONViaBuilder val)
   in conjoin
        [ parseFast encoded === Right val,
          parseViaAttoparsec encoded === Right val,
          parseOrReport encoded === Right val
        ]

rejectAll :: forall a. (FromJSON a, Show a) => BS.ByteString -> Expectation
rejectAll raw = do
  parseFast @a raw `shouldSatisfy` isLeft
  parseViaAttoparsec @a raw `shouldSatisfy` isLeft
  parseOrReport @a raw `shouldSatisfy` isLeft

spec :: Spec
spec = describe "FromJSONKey / ToJSONKey" $ do
  describe "Map round-trips" $ do
    it "round-trips Text, Lazy Text, String, Char, and Bool keys" $ do
      roundTripAll (Map.fromList [("a" :: Text, 1 :: Int), ("b\"c", 2)])
      roundTripAll (Map.fromList [("lazy" :: LT.Text, 1 :: Int)])
      roundTripAll (Map.fromList [("str" :: String, 1 :: Int)])
      roundTripAll (Map.fromList [('x', 1 :: Int), ('y', 2)])
      roundTripAll (Map.fromList [(True, 1 :: Int), (False, 2)])

    it "round-trips signed and unsigned integer keys" $ do
      roundTripAll (Map.fromList [(minBound :: Int8, 1 :: Int), (maxBound, 2), (0, 3)])
      roundTripAll (Map.fromList [(minBound :: Int16, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(minBound :: Int32, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(minBound :: Int64, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(minBound :: Int, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(-999999999999999999999 :: Integer, 1 :: Int), (999999999999999999999, 2)])
      roundTripAll (Map.fromList [(0 :: Word8, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(0 :: Word16, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(0 :: Word32, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(0 :: Word64, 1 :: Int), (maxBound, 2)])
      roundTripAll (Map.fromList [(0 :: Word, 1 :: Int), (maxBound, 2)])

    it "round-trips GeneralizedNewtypeDeriving newtype keys" $ do
      roundTripAll (Map.fromList [(MkItemId "item-1", 10 :: Int), (MkItemId "item-2", 20)])
      roundTripAll (Map.fromList [(MkUserId 42, "alice" :: Text), (MkUserId 99, "bob")])

    it "round-trips IntMap" $ do
      roundTripAll (IntMap.fromList [(-5, "neg" :: Text), (0, "zero"), (42, "pos")])

    it "round-trips wrapper keys (Identity, Const, Semigroup, Monoid)" $ do
      roundTripAll (Map.fromList [(Identity (1 :: Int), True)])
      roundTripAll (Map.fromList [(Const ("k" :: Text) :: Const Text (), 7 :: Int)])
      roundTripAll (Map.fromList [(Monoid.Sum (3 :: Int), "three" :: Text)])
      roundTripAll (Map.fromList [(Semi.Min (9 :: Int), "nine" :: Text)])

  describe "invalid key rejection" $ do
    it "rejects out-of-bounds Int8 keys instead of wrapping" $ do
      rejectAll @(Map.Map Int8 Int) "{\"128\": 1}"
      rejectAll @(Map.Map Int8 Int) "{\"-129\": 1}"

    it "rejects negative and out-of-bounds Word8 keys" $ do
      rejectAll @(Map.Map Word8 Int) "{\"-1\": 1}"
      rejectAll @(Map.Map Word8 Int) "{\"256\": 1}"

    it "rejects non-integer keys for Map Integer and IntMap instead of dropping them" $ do
      rejectAll @(Map.Map Integer Int) "{\"abc\": 1}"
      rejectAll @(Map.Map Integer Int) "{\"12abc\": 1}"
      rejectAll @(IntMap.IntMap Int) "{\"abc\": 1}"

    it "rejects invalid Char and Bool keys" $ do
      rejectAll @(Map.Map Char Int) "{\"\": 1}"
      rejectAll @(Map.Map Char Int) "{\"ab\": 1}"
      rejectAll @(Map.Map Bool Int) "{\"yes\": 1}"

  describe "QuickCheck round-trip properties" $ do
    prop "Map Int Int" $ \(xs :: [(Int, Int)]) ->
      roundTripProp (Map.fromList xs)
    prop "Map Int8 Int" $ \(xs :: [(Int8, Int)]) ->
      roundTripProp (Map.fromList xs)
    prop "Map Word64 Int" $ \(xs :: [(Word64, Int)]) ->
      roundTripProp (Map.fromList xs)
    prop "Map Integer Int" $ \(xs :: [(Integer, Int)]) ->
      roundTripProp (Map.fromList xs)
    prop "Map Char Int" $ \(xs :: [(Char, Int)]) ->
      roundTripProp (Map.fromList xs)
    prop "Map Bool Int" $ \(xs :: [(Bool, Int)]) ->
      roundTripProp (Map.fromList xs)
    prop "IntMap Text" $ \(xs :: [(Int, String)]) ->
      roundTripProp (IntMap.fromList [(k, T.pack v) | (k, v) <- xs])
