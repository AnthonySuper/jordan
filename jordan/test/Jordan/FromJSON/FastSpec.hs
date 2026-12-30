{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Jordan.FromJSON.FastSpec
  ( spec,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Unsafe as BSU
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Jordan
import Jordan.FromJSON.Fast
import Jordan.SpecDefs (basicParsingSpec)
import Jordan.Types.JSONError
import Jordan.Types.JSONType
import Test.Hspec

data SmallRec = SmallRec {srA :: Int, srB :: Text, srC :: Maybe Double}
  deriving (Eq, Show)

instance FromJSON SmallRec where
  fromJSON =
    parseObject $
      SmallRec
        <$> parseField "a"
        <*> parseField "b"
        <*> parseFieldWithDefault "c" (Just <$> fromJSON) Nothing

data RecNode = RecNode
  { rnVal :: Int,
    rnChildren :: [RecNode],
    rnMap :: Map.Map Text RecNode
  }
  deriving (Eq, Show)

instance FromJSON RecNode where
  fromJSON =
    parseObject $
      RecNode
        <$> parseField "val"
        <*> parseField "children"
        <*> parseFieldWithDefault "map" fromJSON Map.empty

-- | Build a 70-field object parser to exercise the >64-field (large) path.
parse70Fields :: JSONParser p => p [Int]
parse70Fields = parseObject $ traverse (\i -> parseField (T.pack ("f" <> show i))) [1 :: Int .. 70]

spec :: Spec
spec = describe "Jordan.FromJSON.Fast" $ do
  basicParsingSpec $ \t v ->
    parseFast (encodeUtf8 t) `shouldBe` Right v

  describe "skipping unknown keys" $ do
    it "skips arbitrary nested values before, between, and after wanted fields" $ do
      let input =
            "{\"skip1\": {\"nested\": [1, -2.5e+10, true, false, null, \"esc\\\"\\\\\\u0041\"]}, \
            \ \"a\": 42, \
            \ \"skip2\": [[[[{}]]], \"hello\\nworld\"], \
            \ \"b\": \"ok\", \
            \ \"skip3\": 12345678901234567890.123e-4}"
      parseFast @SmallRec input `shouldBe` Right (SmallRec 42 "ok" Nothing)
      parseOrReport @SmallRec input `shouldBe` Right (SmallRec 42 "ok" Nothing)
      parseViaAttoparsec @SmallRec input `shouldBe` Right (SmallRec 42 "ok" Nothing)

    it "rejects malformed JSON inside skipped values" $ do
      let badInputs :: [BS.ByteString]
          badInputs =
            [ "{\"skip\": tru, \"a\": 1, \"b\": \"x\"}"
            , "{\"skip\": \"unterminated, \"a\": 1, \"b\": \"x\"}"
            , "{\"skip\": [1, 2,], \"a\": 1, \"b\": \"x\"}"
            , "{\"skip\": {\"k\": 1,}, \"a\": 1, \"b\": \"x\"}"
            , "{\"skip\": 1., \"a\": 1, \"b\": \"x\"}"
            , "{\"skip\": 01, \"a\": 1, \"b\": \"x\"}"
            , "{\"skip\": [1, 2, \"a\": 1, \"b\": \"x\"}"
            ]
      mapM_ (\bs -> parseFast @SmallRec bs `shouldSatisfy` isLeft) badInputs
      mapM_ (\bs -> parseOrReport @SmallRec bs `shouldSatisfy` isLeft) badInputs

  describe "keys, defaults, duplicates, and large records" $ do
    it "matches escaped expected keys" $ do
      let input = "{\"\\u0061\": 7, \"\\u0062\": \"hi\", \"c\": 3.5}"
      parseFast @SmallRec input `shouldBe` Right (SmallRec 7 "hi" (Just 3.5))
      parseOrReport @SmallRec input `shouldBe` Right (SmallRec 7 "hi" (Just 3.5))

    it "handles duplicate keys (last write wins)" $ do
      let input = "{\"a\": 1, \"b\": \"first\", \"a\": 2, \"b\": \"second\"}"
      parseFast @SmallRec input `shouldBe` Right (SmallRec 2 "second" Nothing)
      parseOrReport @SmallRec input `shouldBe` Right (SmallRec 2 "second" Nothing)

    it "fails when required fields are missing" $ do
      parseFast @SmallRec "{}" `shouldSatisfy` isLeft
      parseFast @SmallRec "{\"a\": 1}" `shouldSatisfy` isLeft
      parseOrReport @SmallRec "{\"a\": 1}"
        `shouldBe` Left (ErrorBadObject (MkJSONObjectError (Map.singleton "b" ErrorNoValue)))

    it "handles objects with more than 64 fields" $ do
      let pairs =
            [ "\"extra_" <> BS8.pack (show i) <> "\":[1,2,3],\"f" <> BS8.pack (show i) <> "\":" <> BS8.pack (show i)
              | i <- [1 :: Int .. 70]
            ]
          input = "{" <> BS.intercalate "," pairs <> "}"
      parseFastWith parse70Fields input `shouldBe` Right ([1 .. 70] :: [Int])
      parseOrReportWith parse70Fields input `shouldBe` Right ([1 .. 70] :: [Int])
      parseViaAttoparsecWith parse70Fields input `shouldBe` Right ([1 .. 70] :: [Int])

    it "fails on >64-field object when a required field is missing" $ do
      let pairs =
            [ "\"f" <> BS8.pack (show i) <> "\":" <> BS8.pack (show i)
              | i <- [1 :: Int .. 69]
            ]
          input = "{" <> BS.intercalate "," pairs <> "}"
      parseFastWith @[Int] parse70Fields input `shouldSatisfy` isLeft
      parseOrReportWith @[Int] parse70Fields input
        `shouldBe` Left (ErrorBadObject (MkJSONObjectError (Map.singleton "f70" ErrorNoValue)))

  describe "strings and escapes" $ do
    it "decodes UTF-16 surrogate pairs" $ do
      parseFast @Text "\"\\uD83D\\uDE00\"" `shouldBe` Right "\x1F600"
      parseOrReport @Text "\"\\uD83D\\uDE00\"" `shouldBe` Right "\x1F600"

    it "rejects unescaped control characters and invalid escapes" $ do
      parseFast @Text "\"hello\nworld\"" `shouldSatisfy` isLeft
      parseFast @Text "\"\\q\"" `shouldSatisfy` isLeft
      parseFast @Text "\"\\u123G\"" `shouldSatisfy` isLeft

  describe "primitive numbers" $ do
    it "parses Int edge cases" $ do
      parseFast @Int "0" `shouldBe` Right 0
      parseFast @Int "-0" `shouldBe` Right 0
      parseFast @Int (BS8.pack (show (maxBound :: Int))) `shouldBe` Right maxBound
      parseFast @Int (BS8.pack (show (minBound :: Int))) `shouldBe` Right minBound
      parseFast @Int "1e2" `shouldBe` Right 100
      parseFast @Int "1.0" `shouldBe` Right 1

    it "parses Double edge cases" $ do
      parseFast @Double "0.0" `shouldBe` Right 0.0
      parseFast @Double "-123.456789" `shouldBe` Right (-123.456789)
      parseFast @Double "1.2345678901234567" `shouldBe` Right 1.2345678901234567
      parseFast @Double "1e-308" `shouldBe` Right 1e-308
      parseFast @Double "1e308" `shouldBe` Right 1e308

  describe "reporting parser error details" $ do
    it "reports ErrorBadType on type mismatch" $ do
      parseOrReport @Int "\"not a number\""
        `shouldBe` Left (ErrorBadType JSONTypeNumber JSONTypeText)
      parseOrReport @SmallRec "[1, 2, 3]"
        `shouldBe` Left (ErrorBadType JSONTypeObject JSONTypeArray)

    it "reports ErrorBadTextConstant on constant mismatch" $ do
      parseOrReportWith @() (parseTextConstant "expected") "\"actual\""
        `shouldBe` Left (ErrorBadTextConstant "expected" "actual")

    it "reports ErrorInvalidJSON on syntax error" $ do
      parseOrReport @Int "not json" `shouldBe` Left ErrorInvalidJSON

  describe "review regression tests" $ do
    it "copies ASCII text eagerly before input buffer is overwritten/freed" $ do
      let src = "{\"a\": 1, \"b\": \"hello-world\"}" :: BS.ByteString
          len = BS.length src
      ptr <- mallocBytes len
      BSU.unsafeUseAsCStringLen src $ \(srcPtr, n) -> copyBytes ptr srcPtr n
      bs <- BSU.unsafePackCStringLen (ptr, len)
      let resFast = parseFast @SmallRec bs
          resRep = parseOrReport @SmallRec bs
      -- Force the Either/constructor without forcing srB yet, then clobber & free buffer
      case (resFast, resRep) of
        (Right r1, Right r2) -> do
          fillBytes ptr 0x58 len
          free ptr
          srB r1 `shouldBe` "hello-world"
          srB r2 `shouldBe` "hello-world"
        other -> do
          free ptr
          expectationFailure ("unexpected parse result: " <> show other)

    it "parses recursive records with lists and maps without hanging" $ do
      let input = "{\"val\": 1, \"children\": [{\"val\": 2, \"children\": []}], \"map\": {\"k\": {\"val\": 3, \"children\": []}}}"
          expected =
            RecNode
              1
              [RecNode 2 [] Map.empty]
              (Map.singleton "k" (RecNode 3 [] Map.empty))
      parseFast @RecNode input `shouldBe` Right expected
      parseOrReport @RecNode input `shouldBe` Right expected

    it "rejects leading-zero numbers across Int, Double, and Scientific" $ do
      let badNums :: [BS.ByteString]
          badNums = ["01", "-01", "00", "00.5"]
      mapM_ (\bs -> parseFast @Int bs `shouldSatisfy` isLeft) badNums
      mapM_ (\bs -> parseFast @Double bs `shouldSatisfy` isLeft) badNums
      mapM_ (\bs -> parseFast @Scientific bs `shouldSatisfy` isLeft) badNums
      mapM_ (\bs -> parseOrReport @Int bs `shouldSatisfy` isLeft) badNums
      mapM_ (\bs -> parseOrReport @Double bs `shouldSatisfy` isLeft) badNums
      mapM_ (\bs -> parseOrReport @Scientific bs `shouldSatisfy` isLeft) badNums

    it "rejects invalid UTF-8 in skipped keys and skipped string values" $ do
      let badUtf8Inputs :: [BS.ByteString]
          badUtf8Inputs =
            [ "{\"a\": 1, \"b\": \"ok\", \"skip\": \"" <> BS.pack [0xFF] <> "\"}"
            , "{\"a\": 1, \"b\": \"ok\", \"skip\": \"" <> BS.pack [0xC0, 0xAF] <> "\"}"
            , "{\"a\": 1, \"b\": \"ok\", \"skip\": \"" <> BS.pack [0xED, 0xA0, 0x80] <> "\"}"
            , "{\"a\": 1, \"b\": \"ok\", \"skip\": \"" <> BS.pack [0xE2, 0x82] <> "\"}"
            , "{\"a\": 1, \"b\": \"ok\", \"" <> BS.pack [0xFF] <> "\": 1}"
            , "{\"a\": 1, \"b\": \"ok\", \"" <> BS.pack [0xC0, 0xAF] <> "\": 1}"
            ]
          validUtf8 =
            "{\"a\": 1, \"b\": \"ok\", \"skip\": \""
              <> encodeUtf8 "café 日本語 😀"
              <> "\", \""
              <> encodeUtf8 "键"
              <> "\": 123}"
      mapM_ (\bs -> parseFast @SmallRec bs `shouldSatisfy` isLeft) badUtf8Inputs
      mapM_ (\bs -> parseOrReport @SmallRec bs `shouldSatisfy` isLeft) badUtf8Inputs
      parseFast @SmallRec validUtf8 `shouldBe` Right (SmallRec 1 "ok" Nothing)
      parseOrReport @SmallRec validUtf8 `shouldBe` Right (SmallRec 1 "ok" Nothing)

    it "unescapes text constants with backslashes, quotes, or control characters" $ do
      -- Constant is literal a\nb (4 chars); JSON "\"a\\nb\"" decodes to a<newline>b (3 chars) -> must NOT match
      parseFastWith @() (parseTextConstant "a\\nb") "\"a\\nb\"" `shouldSatisfy` isLeft
      parseOrReportWith @() (parseTextConstant "a\\nb") "\"a\\nb\""
        `shouldBe` Left (ErrorBadTextConstant "a\\nb" "a\nb")
      -- JSON "\"a\\\\nb\"" decodes to literal a\nb -> MUST match
      parseFastWith @() (parseTextConstant "a\\nb") "\"a\\\\nb\"" `shouldBe` Right ()
      parseOrReportWith @() (parseTextConstant "a\\nb") "\"a\\\\nb\"" `shouldBe` Right ()
      -- Constant containing quote must reject unescaped quote and accept escaped quote
      parseFastWith @() (parseTextConstant "a\"b") "\"a\"b\"" `shouldSatisfy` isLeft
      parseFastWith @() (parseTextConstant "a\"b") "\"a\\\"b\"" `shouldBe` Right ()
      parseOrReportWith @() (parseTextConstant "a\"b") "\"a\\\"b\"" `shouldBe` Right ()
