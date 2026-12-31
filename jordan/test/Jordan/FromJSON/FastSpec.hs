{-# LANGUAGE DeriveGeneric #-}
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
import Data.Functor (($>))
import Data.List (permutations)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import GHC.Generics (Generic)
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

-- | Tagged multi-variant union (10 variants + shared tag + non-const fallback).
data TaggedUnion
  = TUAlpha !Int !Text !(Maybe Double)
  | TUBeta !Int !Bool
  | TUGamma !Text !Text
  | TUSharedInt !Int
  | TUSharedText !Text
  | TUWildcard !Text !Int
  | TUEmptyDefault !Int
  deriving (Eq, Show)

instance FromJSON TaggedUnion where
  fromJSON =
    parseObject
      ( parseFieldWith @_ @() "type" (parseTextConstant "alpha")
          *> ( TUAlpha
                 <$> parseField "id"
                 <*> parseField "name"
                 <*> parseFieldWithDefault "score" (Just <$> fromJSON) Nothing
             )
      )
      <> parseObject
        ( parseFieldWith @_ @() "type" (parseTextConstant "beta")
            *> (TUBeta <$> parseField "id" <*> parseField "flag")
        )
      <> parseObject
        ( parseFieldWith @_ @() "type" (parseTextConstant "gamma")
            *> (TUGamma <$> parseField "k1" <*> parseField "k2")
        )
      <> parseObject
        ( parseFieldWith @_ @() "type" (parseTextConstant "shared")
            *> (TUSharedInt <$> parseField "payload")
        )
      <> parseObject
        ( parseFieldWith @_ @() "type" (parseTextConstant "shared")
            *> (TUSharedText <$> parseField "payload")
        )
      <> parseObject
        ( TUWildcard
            <$> parseField "type"
            <*> parseField "wild_id"
        )
      <> parseObject
        ( parseFieldWithDefault @_ @() "type" (parseTextConstant "opt") ()
            *> (TUEmptyDefault <$> parseFieldWithDefault "n" fromJSON 99)
        )

-- | Untagged structural union with overlapping keys and differing value types.
data StructuralUnion
  = SUIntPayload !Int !Int
  | SUTextPayload !Int !Text
  | SUBoolPayload !Int !Bool
  | SUOnlyTag !Text
  deriving (Eq, Show)

instance FromJSON StructuralUnion where
  fromJSON =
    parseObject (SUIntPayload <$> parseField "id" <*> parseField "payload")
      <> parseObject (SUTextPayload <$> parseField "id" <*> parseField "payload")
      <> parseObject (SUBoolPayload <$> parseField "id" <*> parseField "payload")
      <> parseObject (SUOnlyTag <$> parseField "only")

-- | Recursive sum type to verify union compilation terminates on recursive FromJSON.
data Expr
  = ELit !Int
  | EAdd !Expr !Expr
  | EMul !Expr !Expr
  deriving (Eq, Show)

instance FromJSON Expr where
  fromJSON =
    parseObject (parseFieldWith @_ @() "op" (parseTextConstant "lit") *> (ELit <$> parseField "v"))
      <> parseObject (parseFieldWith @_ @() "op" (parseTextConstant "add") *> (EAdd <$> parseField "l" <*> parseField "r"))
      <> parseObject (parseFieldWith @_ @() "op" (parseTextConstant "mul") *> (EMul <$> parseField "l" <*> parseField "r"))

-- | Mixed object / dictionary / object union to test left-bias preservation.
data MixedOrder
  = MOFirst !Int
  | MODict ![(Text, Int)]
  | MOSecond !Int
  deriving (Eq, Show)

instance FromJSON MixedOrder where
  fromJSON =
    (MOFirst <$> parseObject (parseField "first"))
      <> (MODict <$> parseDictionary fromJSON)
      <> (MOSecond <$> parseObject (parseField "second"))

-- | Generic TagInField sum type with multiple constructors.
data GenSum
  = GSOne {gsA :: Int, gsB :: Text}
  | GSTwo {gsC :: Bool}
  | GSThree {gsD :: Double, gsE :: Maybe Int}
  | GSFour {gsF :: Text}
  deriving (Eq, Show, Generic)

instance FromJSON GenSum

-- | >64 distinct keys union (25 variants x 4 unique keys = 100 keys + "type").
parse100KeyUnion :: forall p. JSONParser p => p (Int, Int)
parse100KeyUnion =
  foldr1 (<>) [mkVar i | i <- [0 :: Int .. 24]]
  where
    mkVar :: Int -> p (Int, Int)
    mkVar i =
      parseObject $
        parseFieldWith @_ @() "type" (parseTextConstant (T.pack ("v" <> show i)))
          *> ( (,) i
                 <$> ( (+)
                         <$> parseField (T.pack ("a_" <> show i))
                         <*> ( (+)
                                 <$> parseField (T.pack ("b_" <> show i))
                                 <*> ( (+)
                                         <$> parseField (T.pack ("c_" <> show i))
                                         <*> parseField (T.pack ("d_" <> show i))
                                     )
                             )
                     )
             )

-- | >64 variants union (70 variants -> exercises 64-variant chunking).
data PairTree = PLeaf !Int | PPair !PairTree !PairTree
  deriving (Eq, Show)

instance FromJSON PairTree where
  fromJSON =
    (PLeaf <$> fromJSON)
      <> parseTuple (PPair <$> consumeItem <*> consumeItem)

-- | Recursive TagInField sum types (both Branch-first and Leaf-first) to verify O(N) decoding.
data DeepChainA = DeepWrapA !DeepChainA | DeepEndA !Int
  deriving (Eq, Show, Generic)

instance FromJSON DeepChainA

data DeepChainB = DeepEndB !Int | DeepWrapB !DeepChainB
  deriving (Eq, Show, Generic)

instance FromJSON DeepChainB

parse70VariantUnion :: forall p. JSONParser p => p (Int, Int)
parse70VariantUnion =
  foldr1 (<>) [mkVar i | i <- [0 :: Int .. 69]]
  where
    mkVar :: Int -> p (Int, Int)
    mkVar i =
      parseObject $
        parseFieldWith @_ @() "type" (parseTextConstant (T.pack ("v" <> show i)))
          *> ((,) i <$> parseField "val")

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

  describe "candidate-pruning object union (<>)" $ do
    it "handles tagged unions with tag first, middle, last, and with leading extra keys" $ do
      let inputs :: [(BS.ByteString, TaggedUnion)]
          inputs =
            [ ("{\"type\":\"alpha\",\"id\":1,\"name\":\"hi\"}", TUAlpha 1 "hi" Nothing),
              ("{\"extra\":[1,2],\"type\":\"alpha\",\"id\":2,\"name\":\"ok\",\"score\":3.5}", TUAlpha 2 "ok" (Just 3.5)),
              ("{\"id\":3,\"type\":\"alpha\",\"name\":\"mid\"}", TUAlpha 3 "mid" Nothing),
              ("{\"id\":4,\"name\":\"last\",\"type\":\"alpha\"}", TUAlpha 4 "last" Nothing),
              ("{\"\\u0074ype\":\"\\u0062eta\",\"id\":5,\"flag\":true}", TUBeta 5 True),
              ("{\"type\":\"shared\",\"payload\":42}", TUSharedInt 42),
              ("{\"type\":\"shared\",\"payload\":\"hello\"}", TUSharedText "hello"),
              ("{\"payload\":\"hello\",\"type\":\"shared\"}", TUSharedText "hello"),
              ("{\"type\":\"other\",\"wild_id\":77}", TUWildcard "other" 77),
              ("{\"wild_id\":88,\"type\":\"other\"}", TUWildcard "other" 88),
              ("{}", TUEmptyDefault 99),
              ("{\"unknown\":123}", TUEmptyDefault 99),
              ("{\"type\":\"opt\",\"n\":12}", TUEmptyDefault 12)
            ]
      mapM_
        ( \(bs, expected) -> do
            parseFast @TaggedUnion bs `shouldBe` Right expected
            parseOrReport @TaggedUnion bs `shouldBe` Right expected
            parseViaAttoparsec @TaggedUnion bs `shouldBe` Right expected
        )
        inputs

    it "rejects non-matching tagged union inputs identically across parsers" $ do
      let badInputs :: [BS.ByteString]
          badInputs =
            [ "{\"type\":\"alpha\",\"id\":\"not-int\",\"name\":\"hi\"}",
              "{\"type\":\"shared\",\"payload\":true}",
              "{\"type\":123,\"id\":1}",
              "{\"type\":\"beta\",\"id\":1,\"flag\":true,\"bad\":tru}",
              "[1,2,3]",
              "\"hello\"",
              "null"
            ]
      mapM_
        ( \bs -> do
            parseFast @TaggedUnion bs `shouldSatisfy` isLeft
            parseOrReport @TaggedUnion bs `shouldSatisfy` isLeft
            parseViaAttoparsec @TaggedUnion bs `shouldSatisfy` isLeft
        )
        badInputs

    it "handles untagged structural unions with overlapping keys and differing value types" $ do
      let inputs :: [(BS.ByteString, StructuralUnion)]
          inputs =
            [ ("{\"id\":1,\"payload\":10}", SUIntPayload 1 10),
              ("{\"payload\":\"abc\",\"id\":2}", SUTextPayload 2 "abc"),
              ("{\"id\":3,\"payload\":false,\"extra\":{\"x\":1}}", SUBoolPayload 3 False),
              ("{\"only\":\"yes\",\"id\":1}", SUOnlyTag "yes"),
              -- Left-biased priority: SUIntPayload wins over SUOnlyTag when both match
              ("{\"id\":9,\"payload\":99,\"only\":\"both\"}", SUIntPayload 9 99)
            ]
      mapM_
        ( \(bs, expected) -> do
            parseFast @StructuralUnion bs `shouldBe` Right expected
            parseOrReport @StructuralUnion bs `shouldBe` Right expected
            parseViaAttoparsec @StructuralUnion bs `shouldBe` Right expected
        )
        inputs

    it "matches sequential semantics on duplicate keys in unions" $ do
      let cases :: [BS.ByteString]
          cases =
            [ "{\"type\":\"alpha\",\"id\":1,\"id\":2,\"name\":\"ok\"}",
              "{\"id\":\"bad\",\"id\":2,\"payload\":10}",
              "{\"id\":1,\"payload\":\"bad\",\"payload\":2}",
              "{\"type\":\"alpha\",\"type\":\"beta\",\"id\":1,\"flag\":true,\"name\":\"x\"}",
              "{\"id\":1,\"type\":\"alpha\",\"id\":2,\"name\":\"ok\"}"
            ]
      mapM_
        ( \bs -> do
            let rFast = parseFast @TaggedUnion bs
                rRep = parseOrReport @TaggedUnion bs
                rAtto = parseViaAttoparsec @TaggedUnion bs
            isRight rFast `shouldBe` isRight rRep
            isRight rFast `shouldBe` isRight rAtto
            case (rFast, rRep, rAtto) of
              (Right a, Right b, Right c) -> do
                a `shouldBe` b
                a `shouldBe` c
              _ -> pure ()
        )
        cases
      mapM_
        ( \bs -> do
            let rFast = parseFast @StructuralUnion bs
                rRep = parseOrReport @StructuralUnion bs
                rAtto = parseViaAttoparsec @StructuralUnion bs
            isRight rFast `shouldBe` isRight rRep
            isRight rFast `shouldBe` isRight rAtto
            case (rFast, rRep, rAtto) of
              (Right a, Right b, Right c) -> do
                a `shouldBe` b
                a `shouldBe` c
              _ -> pure ()
        )
        cases

    it "preserves left-bias across mixed object and non-object alternatives" $ do
      -- {"second": 5} matches MODict BEFORE MOSecond!
      let bs1 = "{\"second\": 5}"
      parseFast @MixedOrder bs1 `shouldBe` Right (MODict [("second", 5)])
      parseOrReport @MixedOrder bs1 `shouldBe` Right (MODict [("second", 5)])
      -- {"second": 5, "extra": "not-int"} fails MODict, so falls through to MOSecond!
      let bs2 = "{\"second\": 5, \"extra\": \"not-int\"}"
      parseFast @MixedOrder bs2 `shouldBe` Right (MOSecond 5)
      parseOrReport @MixedOrder bs2 `shouldBe` Right (MOSecond 5)
      -- {"first": 1, "second": 2} matches MOFirst first!
      let bs3 = "{\"first\": 1, \"second\": 2}"
      parseFast @MixedOrder bs3 `shouldBe` Right (MOFirst 1)
      parseOrReport @MixedOrder bs3 `shouldBe` Right (MOFirst 1)

    it "parses recursive sum types without hanging" $ do
      let input = "{\"op\":\"add\",\"l\":{\"op\":\"lit\",\"v\":1},\"r\":{\"op\":\"mul\",\"l\":{\"op\":\"lit\",\"v\":2},\"r\":{\"op\":\"lit\",\"v\":3}}}"
          expected = EAdd (ELit 1) (EMul (ELit 2) (ELit 3))
      parseFast @Expr input `shouldBe` Right expected
      parseOrReport @Expr input `shouldBe` Right expected
      parseViaAttoparsec @Expr input `shouldBe` Right expected

    it "parses Generic TagInField sum types identically across parsers" $ do
      let inputs :: [(BS.ByteString, GenSum)]
          inputs =
            [ ("{\"GSOne\":{\"gsA\":1,\"gsB\":\"hi\"}}", GSOne 1 "hi"),
              ("{\"GSTwo\":{\"gsC\":true}}", GSTwo True),
              ("{\"GSThree\":{\"gsD\":2.5}}", GSThree 2.5 Nothing),
              ("{\"GSFour\":{\"gsF\":\"ok\"}}", GSFour "ok")
            ]
      mapM_
        ( \(bs, expected) -> do
            parseFast @GenSum bs `shouldBe` Right expected
            parseOrReport @GenSum bs `shouldBe` Right expected
            parseViaAttoparsec @GenSum bs `shouldBe` Right expected
        )
        inputs

    it "handles unions with >64 distinct keys (100+ keys)" $ do
      mapM_
        ( \i -> do
            let s = BS8.pack (show i)
                bsFirst = "{\"type\":\"v" <> s <> "\",\"a_" <> s <> "\":1,\"b_" <> s <> "\":2,\"c_" <> s <> "\":3,\"d_" <> s <> "\":4}"
                bsLast = "{\"a_" <> s <> "\":1,\"b_" <> s <> "\":2,\"c_" <> s <> "\":3,\"d_" <> s <> "\":4,\"type\":\"v" <> s <> "\"}"
            parseFastWith parse100KeyUnion bsFirst `shouldBe` Right (i, 10 :: Int)
            parseFastWith parse100KeyUnion bsLast `shouldBe` Right (i, 10 :: Int)
            parseOrReportWith parse100KeyUnion bsLast `shouldBe` Right (i, 10 :: Int)
        )
        [0 :: Int, 12, 24]

    it "handles unions with >64 variants (70 variants via chunking)" $ do
      mapM_
        ( \(i :: Int) -> do
            let s = BS8.pack (show i)
                bsFirst = "{\"type\":\"v" <> s <> "\",\"val\":" <> s <> "}"
                bsLast = "{\"val\":" <> s <> ",\"type\":\"v" <> s <> "\"}"
            parseFastWith parse70VariantUnion bsFirst `shouldBe` Right (i, i)
            parseFastWith parse70VariantUnion bsLast `shouldBe` Right (i, i)
            parseOrReportWith parse70VariantUnion bsLast `shouldBe` Right (i, i)
        )
        [0 :: Int, 31, 63, 64, 69]

    it "does not return defaults for a rejected variant whose unique optional field failed" $ do
      let p :: forall p. JSONParser p => p (Either Int Int)
          p =
            parseObject (Left <$> parseFieldWithDefault "opt" fromJSON 0)
              <> parseObject (Right <$> parseField "other")
          bs = "{\"opt\":\"not_an_int\"}"
      parseFastWith @(Either Int Int) p bs `shouldSatisfy` isLeft
      parseOrReportWith @(Either Int Int) p bs `shouldSatisfy` isLeft
      -- When a second default variant follows, the second variant (not the rejected first) wins:
      let p2 :: forall p. JSONParser p => p (Either Int Int)
          p2 =
            parseObject (Left <$> parseFieldWithDefault "opt" fromJSON 0)
              <> parseObject (Right <$> parseFieldWithDefault "other" fromJSON 99)
      parseFastWith @(Either Int Int) p2 bs `shouldBe` Right (Right 99)
      parseOrReportWith @(Either Int Int) p2 bs `shouldBe` Right (Right 99)

    it "handles recursive tuple parsers without hanging" $ do
      let bs = "[[1,2],[3,[4,5]]]"
          expected = Right (PPair (PPair (PLeaf 1) (PLeaf 2)) (PPair (PLeaf 3) (PPair (PLeaf 4) (PLeaf 5))))
      parseFast @PairTree bs `shouldBe` expected
      parseOrReport @PairTree bs `shouldBe` expected
      parseViaAttoparsec @PairTree bs `shouldBe` expected
      parseFast @PairTree "42" `shouldBe` Right (PLeaf 42)

    it "decodes deep recursive TagInField sums in linear time regardless of constructor order" $ do
      let depth = 4000 :: Int
          mkChainA 0 = "{\"DeepEndA\":42}"
          mkChainA n = "{\"DeepWrapA\":" <> mkChainA (n - 1) <> "}"
          mkValA 0 = DeepEndA 42
          mkValA n = DeepWrapA (mkValA (n - 1))
          mkChainB 0 = "{\"DeepEndB\":42}"
          mkChainB n = "{\"DeepWrapB\":" <> mkChainB (n - 1) <> ",\"ignored\":1}"
          mkValB 0 = DeepEndB 42
          mkValB n = DeepWrapB (mkValB (n - 1))
      parseFast @DeepChainA (mkChainA depth) `shouldBe` Right (mkValA depth)
      parseFast @DeepChainB (mkChainB depth) `shouldBe` Right (mkValB depth)
      -- Left-bias when both constructors appear in the same object:
      let collideB = "{\"DeepWrapB\":{\"DeepEndB\":1},\"DeepEndB\":99}"
      parseFast @DeepChainB collideB `shouldBe` Right (DeepEndB 99)
      parseOrReport @DeepChainB collideB `shouldBe` Right (DeepEndB 99)
      -- Adversarial deep chain with failing earlier-variant key at every level (must stay O(N), not O(2^N)):
      let mkAdvB 0 = "{\"DeepEndB\":42}"
          mkAdvB n = "{\"DeepWrapB\":" <> mkAdvB (n - 1) <> ",\"DeepEndB\":\"bad\"}"
      parseFast @DeepChainB (mkAdvB depth) `shouldBe` Right (mkValB depth)

    it "handles all key permutations identically for tagged unions" $ do
      let kvs = ["\"type\":\"alpha\"", "\"id\":7", "\"name\":\"perm\"", "\"score\":1.5", "\"extra\":[1,true]"]
      mapM_
        ( \perm -> do
            let bs = "{" <> BS.intercalate "," perm <> "}"
                expected = Right (TUAlpha 7 "perm" (Just 1.5))
            parseFast @TaggedUnion bs `shouldBe` expected
            parseOrReport @TaggedUnion bs `shouldBe` expected
            parseViaAttoparsec @TaggedUnion bs `shouldBe` expected
        )
        (permutations kvs)

    modifyMaxSuccess (const 1000) $
      prop "never crashes and agrees between Fast and Reporting on JSON-biased fuzz bytes for unions" $
        \(JsonBiasBS bs) ->
          let t1 = parseFast @TaggedUnion bs
              t2 = parseOrReport @TaggedUnion bs
              s1 = parseFast @StructuralUnion bs
              s2 = parseOrReport @StructuralUnion bs
              e1 = parseFast @Expr bs
              e2 = parseOrReport @Expr bs
              m1 = parseFast @MixedOrder bs
              m2 = parseOrReport @MixedOrder bs
           in (isRight t1 == isRight t2)
                && (isRight s1 == isRight s2)
                && (isRight e1 == isRight e2)
                && (isRight m1 == isRight m2)
                && either (const True) (\v -> t2 == Right v) t1
                && either (const True) (\v -> s2 == Right v) s1
                && either (const True) (\v -> e2 == Right v) e1
                && either (const True) (\v -> m2 == Right v) m1
