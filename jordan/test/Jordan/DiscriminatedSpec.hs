{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Jordan.DiscriminatedSpec
  ( spec,
  )
where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Either (isLeft)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Jordan
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck

data Hello = MkHello
  { helloName :: Text,
    helloVolume :: Int
  }
  deriving (Eq, Show, Generic)

instance Discriminated Hello where
  type Discriminant Hello = "hello"

deriving via AsVariant Hello instance ToJSON Hello
deriving via AsVariant Hello instance FromJSON Hello
deriving via AsVariant Hello instance HasDiscriminants Hello

data Bye = MkBye
  deriving (Eq, Show, Generic)

instance Discriminated Bye where
  type Discriminant Bye = "bye"

deriving via AsVariant Bye instance ToJSON Bye
deriving via AsVariant Bye instance FromJSON Bye
deriving via AsVariant Bye instance HasDiscriminants Bye

data Shout = MkShout
  { shoutWords :: [Text],
    shoutNote :: Maybe Text
  }
  deriving (Eq, Show, Generic)

instance Discriminated Shout where
  type Discriminant Shout = "shout"

deriving via AsVariant Shout instance ToJSON Shout
deriving via AsVariant Shout instance FromJSON Shout
deriving via AsVariant Shout instance HasDiscriminants Shout

data Greeting
  = GHello Hello
  | GBye Bye
  deriving (Eq, Show, Generic)

deriving via AsUnion Greeting instance ToJSON Greeting
deriving via AsUnion Greeting instance FromJSON Greeting
deriving via AsUnion Greeting instance HasDiscriminants Greeting

data Chat
  = CGreeting Greeting
  | CShout Shout
  deriving (Eq, Show, Generic)

deriving via AsUnion Chat instance ToJSON Chat
deriving via AsUnion Chat instance FromJSON Chat
deriving via AsUnion Chat instance HasDiscriminants Chat

genSmallText :: Gen Text
genSmallText = T.pack <$> listOf (elements (['a' .. 'z'] <> ['A' .. 'Z'] <> ['0' .. '9'] <> " -_!\"\\"))

instance Arbitrary Hello where
  arbitrary = MkHello <$> genSmallText <*> arbitrary

instance Arbitrary Bye where
  arbitrary = pure MkBye

instance Arbitrary Shout where
  arbitrary = MkShout <$> listOf genSmallText <*> frequency [(1, pure Nothing), (2, Just <$> genSmallText)]

instance Arbitrary Greeting where
  arbitrary = oneof [GHello <$> arbitrary, GBye <$> arbitrary]

instance Arbitrary Chat where
  arbitrary = oneof [CGreeting <$> arbitrary, CShout <$> arbitrary]

encodeStrict :: (ToJSON a) => a -> BS.ByteString
encodeStrict = BSL.toStrict . toJSONViaBuilder

assertAllParsersDecode :: (Eq a, Show a, FromJSON a) => BS.ByteString -> a -> Expectation
assertAllParsersDecode bs expected = do
  parseFast bs `shouldBe` Right expected
  parseOrReport bs `shouldBe` Right expected
  parseViaAttoparsec bs `shouldBe` Right expected

assertAllParsersReject :: forall a. (Show a, FromJSON a) => Proxy a -> BS.ByteString -> Expectation
assertAllParsersReject _ bs = do
  (parseFast bs :: Either String a) `shouldSatisfy` isLeft
  parseOrReport @a bs `shouldSatisfy` isLeft
  (parseViaAttoparsec bs :: Either String a) `shouldSatisfy` isLeft

dee :: Hello
dee = MkHello "Dee" 3

spec :: Spec
spec = describe "Jordan.Discriminated" $ do
  describe "AsVariant" $ do
    it "reports its discriminant via discriminant and HasDiscriminants" $ do
      discriminant (Proxy @Hello) `shouldBe` "hello"
      discriminant (Proxy @Bye) `shouldBe` "bye"
      discriminants (Proxy @Hello) `shouldBe` ["hello"]
      discriminants (Proxy @Bye) `shouldBe` ["bye"]

    it "encodes a record with a type field and its record fields" $ do
      encodeStrict dee `shouldBe` "{\"type\": \"hello\",\"helloName\": \"Dee\",\"helloVolume\": 3}"

    it "encodes a nullary constructor as just the type tag" $ do
      encodeStrict MkBye `shouldBe` "{\"type\": \"bye\"}"

    it "omits Nothing fields and includes Just fields" $ do
      encodeStrict (MkShout ["hi"] Nothing) `shouldBe` "{\"type\": \"shout\",\"shoutWords\": [\"hi\"]}"
      encodeStrict (MkShout ["hi"] (Just "loud"))
        `shouldBe` "{\"type\": \"shout\",\"shoutWords\": [\"hi\"],\"shoutNote\": \"loud\"}"

    it "decodes its own tag across all parsers, regardless of key order" $ do
      assertAllParsersDecode "{\"type\":\"hello\",\"helloName\":\"Dee\",\"helloVolume\":3}" dee
      assertAllParsersDecode "{\"helloVolume\":3,\"helloName\":\"Dee\",\"type\":\"hello\"}" dee
      assertAllParsersDecode "{\"type\":\"bye\"}" MkBye
      assertAllParsersDecode "{\"type\":\"shout\",\"shoutWords\":[\"a\",\"b\"]}" (MkShout ["a", "b"] Nothing)
      assertAllParsersDecode
        "{\"shoutNote\":\"n\",\"shoutWords\":[],\"type\":\"shout\"}"
        (MkShout [] (Just "n"))

    it "rejects another message's tag across all parsers" $ do
      assertAllParsersReject (Proxy @Hello) "{\"type\":\"bye\",\"helloName\":\"Dee\",\"helloVolume\":3}"
      assertAllParsersReject (Proxy @Bye) "{\"type\":\"hello\"}"

    it "rejects an object without a type tag across all parsers" $ do
      assertAllParsersReject (Proxy @Hello) "{\"helloName\":\"Dee\",\"helloVolume\":3}"
      assertAllParsersReject (Proxy @Bye) "{}"

    it "rejects missing required fields across all parsers" $ do
      assertAllParsersReject (Proxy @Hello) "{\"type\":\"hello\",\"helloName\":\"Dee\"}"

  describe "AsUnion" $ do
    it "lists every discriminant in declaration order, including nested unions" $ do
      discriminants (Proxy @Greeting) `shouldBe` ["hello", "bye"]
      discriminants (Proxy @Chat) `shouldBe` ["hello", "bye", "shout"]

    it "encodes as the inner message without extra nesting" $ do
      encodeStrict (CGreeting (GHello dee)) `shouldBe` encodeStrict dee
      encodeStrict (CGreeting (GBye MkBye)) `shouldBe` encodeStrict MkBye
      encodeStrict (CShout (MkShout ["yo"] Nothing)) `shouldBe` encodeStrict (MkShout ["yo"] Nothing)

    it "decodes through nested unions across all parsers, regardless of key order" $ do
      assertAllParsersDecode
        "{\"type\":\"hello\",\"helloName\":\"Dee\",\"helloVolume\":3}"
        (CGreeting (GHello dee))
      assertAllParsersDecode
        "{\"helloVolume\":3,\"helloName\":\"Dee\",\"type\":\"hello\"}"
        (CGreeting (GHello dee))
      assertAllParsersDecode
        "{\"type\":\"bye\"}"
        (CGreeting (GBye MkBye))
      assertAllParsersDecode
        "{\"shoutWords\":[\"hey\"],\"type\":\"shout\"}"
        (CShout (MkShout ["hey"] Nothing))

    it "ignores extra unknown fields when decoding unions" $ do
      assertAllParsersDecode
        "{\"extra\":true,\"type\":\"bye\",\"ignored\":[1,2,3]}"
        (CGreeting (GBye MkBye))
      assertAllParsersDecode
        "{\"extra\":1,\"helloName\":\"Dee\",\"type\":\"hello\",\"helloVolume\":3}"
        (CGreeting (GHello dee))

    it "rejects unknown tags across all parsers" $ do
      assertAllParsersReject (Proxy @Chat) "{\"type\":\"wave\"}"
      assertAllParsersReject (Proxy @Greeting) "{\"type\":\"shout\",\"shoutWords\":[]}"

    it "rejects objects without a type tag across all parsers" $ do
      assertAllParsersReject (Proxy @Chat) "{\"helloName\":\"Dee\",\"helloVolume\":3}"
      assertAllParsersReject (Proxy @Chat) "{}"

    prop "round-trips nested unions through parseFast, parseOrReport, and Attoparsec" $ \(c :: Chat) -> do
      let encoded = encodeStrict c
      parseFast encoded `shouldBe` Right c
      parseOrReport encoded `shouldBe` Right c
      parseViaAttoparsec encoded `shouldBe` Right c
