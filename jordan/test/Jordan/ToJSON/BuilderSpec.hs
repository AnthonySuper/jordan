{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Jordan.ToJSON.BuilderSpec
  ( spec,
  )
where

import Data.ByteString.Builder (toLazyByteString)
import Data.ByteString.Lazy (toStrict)
import Data.Functor.Contravariant.Divisible (conquer, divide)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific, scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Jordan.SpecDefs (basicWritingSpec)
import Jordan.ToJSON.Builder (JSONBuilder (..), toJSONViaBuilder)
import Jordan.ToJSON.Class
import Test.Hspec (Spec, describe, it, shouldBe)

writeText :: (ToJSON a) => a -> Text
writeText = decodeUtf8 . toStrict . toJSONViaBuilder

data TupleTree = TupleTree Int [TupleTree]

instance ToJSON TupleTree where
  toJSON =
    serializeTuple $
      divide (\(TupleTree n cs) -> (n, cs)) serializeItem serializeItem

encodeWith :: JSONBuilder a -> a -> Text
encodeWith (JSONBuilder f) = decodeUtf8 . toStrict . toLazyByteString . f

spec :: Spec
spec = describe "Jordan.ToJSON.Builder" $ do
  basicWritingSpec writeText

  describe "primitive numeric encoders" $ do
    it "encodes Int values directly" $ do
      writeText (0 :: Int) `shouldBe` "0"
      writeText (-42 :: Int) `shouldBe` "-42"
      writeText (maxBound :: Int) `shouldBe` T.pack (show (maxBound :: Int))
      writeText (minBound :: Int) `shouldBe` T.pack (show (minBound :: Int))

    it "encodes Integer values directly" $ do
      writeText (0 :: Integer) `shouldBe` "0"
      writeText (123456789012345678901234567890 :: Integer) `shouldBe` "123456789012345678901234567890"
      writeText (-123456789012345678901234567890 :: Integer) `shouldBe` "-123456789012345678901234567890"

    it "encodes Float values and maps NaN/Infinity to null" $ do
      writeText (1.5 :: Float) `shouldBe` "1.5"
      writeText (-0.25 :: Float) `shouldBe` "-0.25"
      writeText (0 / 0 :: Float) `shouldBe` "null"
      writeText (1 / 0 :: Float) `shouldBe` "null"
      writeText (-1 / 0 :: Float) `shouldBe` "null"

    it "encodes Double values and maps NaN/Infinity to null" $ do
      writeText (1.5 :: Double) `shouldBe` "1.5"
      writeText (-123.456 :: Double) `shouldBe` "-123.456"
      writeText (0 / 0 :: Double) `shouldBe` "null"
      writeText (1 / 0 :: Double) `shouldBe` "null"
      writeText (-1 / 0 :: Double) `shouldBe` "null"

    it "encodes Scientific values" $ do
      writeText (scientific 1 0 :: Scientific) `shouldBe` "1.0"
      writeText (scientific (-105) (-1) :: Scientific) `shouldBe` "-10.5"

  describe "object builder combinations" $ do
    it "encodes empty objects" $ do
      let ser :: JSONBuilder ()
          ser = serializeObject conquer
      encodeWith ser () `shouldBe` "{}"

    it "encodes required-only objects" $ do
      let ser :: JSONBuilder (Int, Text)
          ser = serializeObject $ divide id (serializeField "a") (serializeField "b")
      encodeWith ser (1, "x") `shouldBe` "{\"a\": 1,\"b\": \"x\"}"

    it "encodes required followed by optional fields" $ do
      let ser :: JSONBuilder (Int, Maybe Text)
          ser = serializeObject $ divide id (serializeField "a") (serializeJust "b" toJSON)
      encodeWith ser (1, Nothing) `shouldBe` "{\"a\": 1}"
      encodeWith ser (1, Just "hi") `shouldBe` "{\"a\": 1,\"b\": \"hi\"}"

    it "encodes optional followed by required fields" $ do
      let ser :: JSONBuilder (Maybe Int, Text)
          ser = serializeObject $ divide id (serializeJust "a" toJSON) (serializeField "b")
      encodeWith ser (Nothing, "x") `shouldBe` "{\"b\": \"x\"}"
      encodeWith ser (Just 7, "x") `shouldBe` "{\"a\": 7,\"b\": \"x\"}"

    it "encodes all-optional objects across all presence combinations" $ do
      let ser :: JSONBuilder (Maybe Int, Maybe Int)
          ser = serializeObject $ divide id (serializeJust "a" toJSON) (serializeJust "b" toJSON)
      encodeWith ser (Nothing, Nothing) `shouldBe` "{}"
      encodeWith ser (Just 1, Nothing) `shouldBe` "{\"a\": 1}"
      encodeWith ser (Nothing, Just 2) `shouldBe` "{\"b\": 2}"
      encodeWith ser (Just 1, Just 2) `shouldBe` "{\"a\": 1,\"b\": 2}"

    it "escapes special characters in static field keys and text constants" $ do
      let ser :: JSONBuilder ()
          ser =
            serializeObject $
              serializeFieldWith "a\"b\\c\n" (serializeTextConstant "val\"\\1\t")
      encodeWith ser () `shouldBe` "{\"a\\\"b\\\\c\\n\": \"val\\\"\\\\1\\t\"}"

  describe "tuple builder" $ do
    it "encodes empty, single, and multi-item tuples" $ do
      encodeWith (serializeTuple conquer :: JSONBuilder ()) () `shouldBe` "[]"
      encodeWith (serializeTuple serializeItem :: JSONBuilder Int) 42 `shouldBe` "[42]"
      let ser :: JSONBuilder (Int, (Text, Bool))
          ser = serializeTuple $ divide id serializeItem (divide id serializeItem serializeItem)
      encodeWith ser (1, ("x", True)) `shouldBe` "[1,\"x\",true]"

    it "encodes recursive tuples containing child arrays" $ do
      writeText (TupleTree 1 []) `shouldBe` "[1,[]]"
      writeText (TupleTree 1 [TupleTree 2 [], TupleTree 3 [TupleTree 4 []]])
        `shouldBe` "[1,[[2,[]],[3,[[4,[]]]]]]"

  describe "dictionary builder" $ do
    it "encodes empty, single, and multi-entry maps" $ do
      writeText (Map.empty :: Map.Map Text Int) `shouldBe` "{}"
      writeText (Map.singleton ("a" :: Text) (1 :: Int)) `shouldBe` "{\"a\": 1}"
      writeText (Map.fromList [("a\"b" :: Text, 1 :: Int), ("c", 2)])
        `shouldBe` "{\"a\\\"b\": 1,\"c\": 2}"

  describe "text escaping" $ do
    it "escapes control characters and preserves UTF-8" $ do
      writeText ("\n\r\t\f\b\x00\x1f" :: Text) `shouldBe` "\"\\n\\r\\t\\f\\b\\u0000\\u001f\""
      writeText ("foo\10133" :: Text) `shouldBe` "\"foo\10133\""
