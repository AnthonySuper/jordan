{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

module Jordan.GenericOptionsSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Jordan
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
import Test.QuickCheck.Utf8 (genValidUtf8)

-- | Snake-case enum using ConstructorTagModifier.
data TaskStatus
  = NotStarted
  | InProgress
  | WaitingForReview
  | HTTPTimeout
  deriving (Show, Eq, Ord, Bounded, Enum, Generic)

deriving via
  (WithOptions '[ConstructorTagModifier SnakeCase] TaskStatus)
  instance
    FromJSON TaskStatus

deriving via
  (WithOptions '[ConstructorTagModifier SnakeCase] TaskStatus)
  instance
    ToJSON TaskStatus

instance Arbitrary TaskStatus where
  arbitrary = arbitraryBoundedEnum

-- | Prefixed record with DropPrefix + SnakeCase and OmitNothingFields.
data UserProfile = UserProfile
  { userFirstName :: Text,
    userLastName :: Text,
    userHTTPUrl :: Maybe Text,
    userAge :: Int
  }
  deriving (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "user") SnakeCase), OmitNothingFields] UserProfile)
  instance
    FromJSON UserProfile

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "user") SnakeCase), OmitNothingFields] UserProfile)
  instance
    ToJSON UserProfile

instance Arbitrary UserProfile where
  arbitrary =
    UserProfile
      <$> genValidUtf8
      <*> genValidUtf8
      <*> oneof [pure Nothing, Just <$> genValidUtf8]
      <*> arbitrary

-- | Prefixed record using stacked FieldLabelModifiers (left-to-right composition) + KeepNothingFields.
data OrderItem = OrderItem
  { oiProductName :: Text,
    oiDiscountCode :: Maybe Text
  }
  deriving (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (DropPrefix "oi"), FieldLabelModifier LowerFirst, KeepNothingFields] OrderItem)
  instance
    FromJSON OrderItem

deriving via
  (WithOptions '[FieldLabelModifier (DropPrefix "oi"), FieldLabelModifier LowerFirst, KeepNothingFields] OrderItem)
  instance
    ToJSON OrderItem

instance Arbitrary OrderItem where
  arbitrary =
    OrderItem
      <$> genValidUtf8
      <*> oneof [pure Nothing, Just <$> genValidUtf8]

-- | Mixed sum type (nullary + record + payload constructors) with both modifiers.
data ApiEvent
  = EventPing
  | EventUserCreated {evUserId :: Int, evDisplayName :: Text}
  | EventErrorMessage Text
  deriving (Show, Eq, Generic)

deriving via
  ( WithOptions
      '[ ConstructorTagModifier (ComposeModifier (DropPrefix "Event") SnakeCase),
         FieldLabelModifier (ComposeModifier (DropPrefix "ev") SnakeCase)
       ]
      ApiEvent
  )
  instance
    FromJSON ApiEvent

deriving via
  ( WithOptions
      '[ ConstructorTagModifier (ComposeModifier (DropPrefix "Event") SnakeCase),
         FieldLabelModifier (ComposeModifier (DropPrefix "ev") SnakeCase)
       ]
      ApiEvent
  )
  instance
    ToJSON ApiEvent

instance Arbitrary ApiEvent where
  arbitrary =
    oneof
      [ pure EventPing,
        EventUserCreated <$> arbitrary <*> genValidUtf8,
        EventErrorMessage <$> genValidUtf8
      ]

-- | Kebab-case enum and DropN record.
data LogLevel
  = VeryVerbose
  | NormalInfo
  deriving (Show, Eq, Bounded, Enum, Generic)

deriving via
  (WithOptions '[ConstructorTagModifier KebabCase] LogLevel)
  instance
    FromJSON LogLevel

deriving via
  (WithOptions '[ConstructorTagModifier KebabCase] LogLevel)
  instance
    ToJSON LogLevel

data ShortPrefixed = ShortPrefixed
  { sp_alpha :: Int,
    sp_beta :: Bool
  }
  deriving (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (DropN 3)] ShortPrefixed)
  instance
    FromJSON ShortPrefixed

deriving via
  (WithOptions '[FieldLabelModifier (DropN 3)] ShortPrefixed)
  instance
    ToJSON ShortPrefixed

-- | Custom user-defined StringModifier.
data ShoutyModifier

instance StringModifier ShoutyModifier where
  modifyString _ s = "x_" <> camelTo2 '_' s

data CustomModRec = CustomModRec
  { myKey :: Int
  }
  deriving (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier ShoutyModifier] CustomModRec)
  instance
    FromJSON CustomModRec

deriving via
  (WithOptions '[FieldLabelModifier ShoutyModifier] CustomModRec)
  instance
    ToJSON CustomModRec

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

roundTripProp :: (FromJSON a, ToJSON a, Eq a, Show a) => a -> Property
roundTripProp val =
  let encoded = LBS.toStrict (toJSONViaBuilder val)
   in counterexample (show encoded) $
        conjoin
          [ parseFast encoded === Right val,
            parseViaAttoparsec encoded === Right val,
            parseOrReport encoded === Right val
          ]

spec :: Spec
spec = describe "Generic WithOptions modifiers" $ do
  describe "camelTo2" $ do
    it "converts camelCase, PascalCase, and acronyms cleanly" $ do
      camelTo2 '_' "firstName" `shouldBe` "first_name"
      camelTo2 '_' "HTTPResponse" `shouldBe` "http_response"
      camelTo2 '_' "userID" `shouldBe` "user_id"
      camelTo2 '_' "getHTTPResponseCode" `shouldBe` "get_http_response_code"
      camelTo2 '_' "foo_Bar" `shouldBe` "foo_bar"
      camelTo2 '_' "already_snake" `shouldBe` "already_snake"
      camelTo2 '_' "A" `shouldBe` "a"
      camelTo2 '_' "" `shouldBe` ""
      camelTo2 '-' "WaitingForReview" `shouldBe` "waiting-for-review"

  describe "ConstructorTagModifier" $ do
    it "encodes and decodes snake_case enums" $ do
      LBS.toStrict (toJSONViaBuilder NotStarted) `shouldBe` "\"not_started\""
      LBS.toStrict (toJSONViaBuilder InProgress) `shouldBe` "\"in_progress\""
      LBS.toStrict (toJSONViaBuilder WaitingForReview) `shouldBe` "\"waiting_for_review\""
      LBS.toStrict (toJSONViaBuilder HTTPTimeout) `shouldBe` "\"http_timeout\""
      parseAll "\"not_started\"" NotStarted
      parseAll "\"waiting_for_review\"" WaitingForReview
      parseAll "\"http_timeout\"" HTTPTimeout
      rejectAll @TaskStatus "\"NotStarted\""

    it "encodes and decodes kebab-case enums" $ do
      LBS.toStrict (toJSONViaBuilder VeryVerbose) `shouldBe` "\"very-verbose\""
      parseAll "\"very-verbose\"" VeryVerbose
      parseAll "\"normal-info\"" NormalInfo

  describe "FieldLabelModifier" $ do
    it "applies ComposeModifier (DropPrefix + SnakeCase) and OmitNothingFields" $ do
      let u = UserProfile "Ada" "Lovelace" Nothing 36
          encoded = LBS.toStrict (toJSONViaBuilder u)
      encoded `shouldBe` "{\"first_name\": \"Ada\",\"last_name\": \"Lovelace\",\"age\": 36}"
      parseAll encoded u
      parseAll "{\"first_name\":\"Ada\",\"last_name\":\"Lovelace\",\"http_url\":\"https://example.com\",\"age\":36}" (u {userHTTPUrl = Just "https://example.com"})
      rejectAll @UserProfile "{\"userFirstName\":\"Ada\",\"userLastName\":\"Lovelace\",\"userAge\":36}"

    it "composes stacked FieldLabelModifiers left-to-right with KeepNothingFields" $ do
      let item = OrderItem "Widget" Nothing
          encoded = LBS.toStrict (toJSONViaBuilder item)
      encoded `shouldBe` "{\"productName\": \"Widget\",\"discountCode\": null}"
      parseAll encoded item
      rejectAll @OrderItem "{\"productName\": \"Widget\"}"

    it "supports DropN and custom StringModifier instances" $ do
      let sp = ShortPrefixed 42 True
      LBS.toStrict (toJSONViaBuilder sp) `shouldBe` "{\"alpha\": 42,\"beta\": true}"
      parseAll "{\"alpha\": 42, \"beta\": true}" sp
      let cm = CustomModRec 7
      LBS.toStrict (toJSONViaBuilder cm) `shouldBe` "{\"x_my_key\": 7}"
      parseAll "{\"x_my_key\": 7}" cm

  describe "combined ConstructorTagModifier + FieldLabelModifier on sum types" $ do
    it "transforms nullary constructors, sum tags, and inner record fields" $ do
      LBS.toStrict (toJSONViaBuilder EventPing) `shouldBe` "\"ping\""
      parseAll "\"ping\"" EventPing

      let created = EventUserCreated 10 "alice"
      LBS.toStrict (toJSONViaBuilder created)
        `shouldBe` "{\"user_created\": {\"user_id\": 10,\"display_name\": \"alice\"}}"
      parseAll "{\"user_created\": {\"user_id\": 10, \"display_name\": \"alice\"}}" created

      let errEv = EventErrorMessage "boom"
      LBS.toStrict (toJSONViaBuilder errEv) `shouldBe` "{\"error_message\": \"boom\"}"
      parseAll "{\"error_message\": \"boom\"}" errEv

      rejectAll @ApiEvent "{\"EventPing\": null}"
      rejectAll @ApiEvent "{\"EventUserCreated\": {\"evUserId\": 10, \"evDisplayName\": \"alice\"}}"

  describe "QuickCheck round-trip properties" $ do
    prop "TaskStatus (snake_case enum)" $ \(s :: TaskStatus) -> roundTripProp s
    prop "UserProfile (DropPrefix + SnakeCase + OmitNothingFields)" $ \(u :: UserProfile) -> roundTripProp u
    prop "OrderItem (stacked modifiers + KeepNothingFields)" $ \(o :: OrderItem) -> roundTripProp o
    prop "ApiEvent (sum tags + record fields)" $ \(e :: ApiEvent) -> roundTripProp e
