{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Jordan.FromJSON.FastSpec
  ( spec,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Lazy as BSL
import qualified Data.ByteString.Unsafe as BSU
import Data.Either (isLeft, isRight)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Jordan
import Jordan.FromJSON.Fast
import Jordan.SpecDefs (basicParsingSpec)
import Jordan.Types.JSONError
import Jordan.Types.JSONType
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

newtype JsonBiasBS = JsonBiasBS BS.ByteString
  deriving (Show)

instance Arbitrary JsonBiasBS where
  arbitrary = do
    n <- chooseInt (0, 200)
    ws <- vectorOf n $ frequency
      [ (6, elements (BS.unpack "{}[],:\"\\tfn0123456789.-+eEu \t\r\n"))
      , (2, elements [0x00 .. 0x1F])
      , (3, elements [0x80 .. 0xFF])
      , (2, arbitrary :: Gen Word8)
      ]
    pure (JsonBiasBS (BS.pack ws))
  shrink (JsonBiasBS bs) =
    [JsonBiasBS (BS.take k bs) | k <- [0, BS.length bs `div` 2, BS.length bs - 1], k < BS.length bs]

toStrictJSON :: ToJSON a => a -> BS.ByteString
toStrictJSON = BSL.toStrict . toJSONViaBuilder

-- | Verify a parse result can be forced to WHNF/NF without throwing or crashing.
isTotal :: Either e a -> Bool
isTotal (Left _) = True
isTotal (Right _) = True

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

  describe "property and fuzz tests" $ do
    modifyMaxSuccess (const 1000) $
      prop "never crashes and agrees between Fast and Reporting on arbitrary raw bytes" $
        \(ws :: [Word8]) (dropN :: NonNegative Int) ->
          let raw = BS.pack ws
              bs = BS.drop (getNonNegative dropN `mod` max 1 (BS.length raw + 1)) raw
              r1 = parseFast @SmallRec bs
              r2 = parseOrReport @SmallRec bs
              t1 = parseFast @Text bs
              t2 = parseOrReport @Text bs
              n1 = parseFast @Int bs
              n2 = parseOrReport @Int bs
              d1 = parseFast @Double bs
              d2 = parseOrReport @Double bs
              m1 = parseFast @(Map.Map Text Text) bs
              m2 = parseOrReport @(Map.Map Text Text) bs
           in isTotal r1
                && isTotal r2
                && (isRight r1 == isRight r2)
                && (isRight t1 == isRight t2)
                && (isRight n1 == isRight n2)
                && (isRight d1 == isRight d2)
                && (isRight m1 == isRight m2)

    modifyMaxSuccess (const 1000) $
      prop "never crashes and agrees between Fast and Reporting on JSON-biased fuzz bytes" $
        \(JsonBiasBS bs) ->
          let r1 = parseFast @SmallRec bs
              r2 = parseOrReport @SmallRec bs
              a1 = parseFast @[SmallRec] bs
              a2 = parseOrReport @[SmallRec] bs
              rec1 = parseFast @RecNode bs
              rec2 = parseOrReport @RecNode bs
              t1 = parseFast @Text bs
              t2 = parseOrReport @Text bs
              n1 = parseFast @Int bs
              n2 = parseOrReport @Int bs
              d1 = parseFast @Double bs
              d2 = parseOrReport @Double bs
           in (isRight r1 == isRight r2)
                && (isRight a1 == isRight a2)
                && (isRight rec1 == isRight rec2)
                && (isRight t1 == isRight t2)
                && (isRight n1 == isRight n2)
                && (isRight d1 == isRight d2)
                && either (const True) (\v -> r2 == Right v) r1
                && either (const True) (\v -> t2 == Right v) t1
                && either (const True) (\v -> n2 == Right v) n1

    it "rejects every strict prefix of complex JSON documents without reading out of bounds" $ do
      let docs :: [BS.ByteString]
          docs =
            [ "{\"skip1\":{\"nested\":[1,-2.5e+10,true,false,null,\"esc\\\"\\\\\\uD83D\\uDE00\"]},\"a\":42,\"b\":\"café 日本語 😀\",\"c\":3.14}",
              "{\"val\":1,\"children\":[{\"val\":2,\"children\":[]}],\"map\":{\"k\":{\"val\":3,\"children\":[]}}}"
            ]
      mapM_
        ( \doc ->
            mapM_
              ( \k -> do
                  let prefix = BS.take k doc
                  parseFast @SmallRec prefix `shouldSatisfy` isLeft
                  parseOrReport @SmallRec prefix `shouldSatisfy` isLeft
              )
              [0 .. BS.length doc - 1]
        )
        docs
      let pairs =
            [ "\"extra_" <> BS8.pack (show i) <> "\":[true,null,\"x\"],\"f" <> BS8.pack (show i) <> "\":" <> BS8.pack (show i)
              | i <- [1 :: Int .. 70]
            ]
          largeDoc = "{" <> BS.intercalate "," pairs <> "}"
      mapM_
        ( \k -> do
            let prefix = BS.take k largeDoc
            parseFastWith @[Int] parse70Fields prefix `shouldSatisfy` isLeft
            parseOrReportWith @[Int] parse70Fields prefix `shouldSatisfy` isLeft
        )
        [0 .. BS.length largeDoc - 1]

    modifyMaxSuccess (const 500) $
      prop "produces identical results on non-zero-offset sliced ByteStrings" $
        \(a :: Int) (bStr :: String) (pre :: [Word8]) (suf :: [Word8]) ->
          let bTxt = T.pack bStr
              json =
                "{\"extra\":[1,true,null,\"skip\"],\"a\":"
                  <> toStrictJSON a
                  <> ",\"b\":"
                  <> toStrictJSON bTxt
                  <> "}"
              preBS = BS.pack pre
              sufBS = BS.pack suf
              combined = preBS <> json <> sufBS
              sliced = BS.take (BS.length json) (BS.drop (BS.length preBS) combined)
              expected = Right (SmallRec a bTxt Nothing)
           in parseFast @SmallRec sliced == expected
                && parseOrReport @SmallRec sliced == expected

    modifyMaxSuccess (const 500) $
      prop "round-trips arbitrary Text (including control chars, quotes, backslashes, Unicode) identically across parsers" $
        \(s :: String) ->
          let txt = T.pack s
              enc = toStrictJSON txt
           in parseFast @Text enc == Right txt
                && parseOrReport @Text enc == Right txt
                && parseViaAttoparsec @Text enc == Right txt

    modifyMaxSuccess (const 500) $
      prop "round-trips arbitrary Int and finite Double identically across parsers" $
        \(n :: Int) (d :: Double) ->
          let encN = toStrictJSON n
              encD = toStrictJSON d
              okN =
                parseFast @Int encN == Right n
                  && parseOrReport @Int encN == Right n
                  && parseViaAttoparsec @Int encN == Right n
              okD =
                isNaN d
                  || isInfinite d
                  || ( parseFast @Double encD == Right d
                         && parseOrReport @Double encD == Right d
                         && parseViaAttoparsec @Double encD == Right d
                     )
           in okN && okD

    modifyMaxSuccess (const 500) $
      prop "parseTextConstant matches its own JSON encoding and rejects distinct strings" $
        \(s1 :: String) (s2 :: String) ->
          let t1 = T.pack s1
              t2 = T.pack s2
              enc1 = toStrictJSON t1
              enc2 = toStrictJSON t2
              matchSelf =
                parseFastWith @() (parseTextConstant t1) enc1 == Right ()
                  && parseOrReportWith @() (parseTextConstant t1) enc1 == Right ()
              rejectOther =
                t1 == t2
                  || ( isLeft (parseFastWith @() (parseTextConstant t1) enc2)
                         && isLeft (parseOrReportWith @() (parseTextConstant t1) enc2)
                     )
           in matchSelf && rejectOther

    modifyMaxSuccess (const 300) $
      prop "agrees across Fast, Reporting, and Attoparsec with arbitrary extra keys and key orders" $
        \(a :: Int) (bStr :: String) (mc :: Maybe Int) (extras :: [(String, Int)]) ->
          let bTxt = T.pack bStr
              cVal = fmap fromIntegral mc :: Maybe Double
              safeExtras =
                [ (T.pack ("extra_" <> k), v)
                  | (k, v) <- take 10 extras
                ]
              extraPairs =
                [ toStrictJSON k <> ":" <> toStrictJSON v
                  | (k, v) <- safeExtras
                ]
              wantedPairs =
                [ "\"a\":" <> toStrictJSON a,
                  "\"b\":" <> toStrictJSON bTxt
                ]
                  <> maybe [] (\c -> ["\"c\":" <> toStrictJSON c]) cVal
              allPairs = extraPairs <> wantedPairs
              json = "{" <> BS.intercalate "," allPairs <> "}"
              expected = Right (SmallRec a bTxt cVal)
           in parseFast @SmallRec json == expected
                && parseOrReport @SmallRec json == expected
                && parseViaAttoparsec @SmallRec json == expected
