{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Data.Aeson (Value (..), encode)
import qualified Data.ByteString.Lazy as BS
#if MIN_VERSION_openapi3(3,2,5)
import qualified Data.HashMap.Strict.InsOrd.Compat as I
#else
import qualified Data.HashMap.Strict.InsOrd as I
#endif
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List.NonEmpty (NonEmpty)
import Data.OpenApi
import Data.OpenApi.Declare (Declare, evalDeclare, execDeclare)
import Data.OpenApi.Internal
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Generics (Generic)
import Jordan
import Jordan.OpenAPI (JordanToJSONSchema, getFromNamed, getToNamed)
import Jordan.OpenAPI.SpecDefs
import Optics.Operators ((^.))
import Optics.Optic ((%))
import Test.Hspec (Expectation, SpecWith, before, describe, hspec, it, shouldBe, shouldContain)

data SnakeUser = SnakeUser
  { suFirstName :: Text,
    suLastName :: Maybe Text
  }
  deriving (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "su") SnakeCase), OmitNothingFields] SnakeUser)
  instance
    FromJSON SnakeUser

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "su") SnakeCase), OmitNothingFields] SnakeUser)
  instance
    ToJSON SnakeUser

data SnakeEnum
  = FirstOption
  | SecondOption
  deriving (Show, Eq, Generic)

deriving via
  (WithOptions '[ConstructorTagModifier SnakeCase] SnakeEnum)
  instance
    FromJSON SnakeEnum

deriving via
  (WithOptions '[ConstructorTagModifier SnakeCase] SnakeEnum)
  instance
    ToJSON SnakeEnum

data DescribedDoc = DescribedDoc
  { ddTitle :: Text,
    ddSummary :: Maybe Text
  }
  deriving (Show, Eq)

instance FromJSON DescribedDoc where
  fromJSON =
    nameParser "DescribedDoc" $
      parseObject $
        DescribedDoc
          <$> parseDescribeFieldWith "title" "Document title" fromJSON
          <*> parseDescribeFieldWithDefault "summary" "Optional summary" (Just <$> fromJSON) Nothing

instance ToJSON DescribedDoc where
  toJSON =
    nameSerializer "DescribedDoc" $
      serializeObject $
        divide
          (\(DescribedDoc t s) -> (t, s))
          (serializeDescribeFieldWith "title" "Document title" toJSON)
          (serializeJust "summary" toJSON)

main = do
  hspec $ do
    fileScenarios
    entryScenarios
    recursiveScenarios
    primitiveScenarios
    discriminatorScenarios
    standardInstanceSchemas
    genericOptionSchemas
    fieldDescriptionSchemas

shouldMakeNamedTo ::
  (ToJSON a) =>
  Proxy a ->
  Text ->
  Expectation
shouldMakeNamedTo p@Proxy name =
  (evalDeclare (getToNamed p) mempty ^. #_namedSchemaName) `shouldBe` Just name

shouldDeclareTo ::
  (ToJSON a) =>
  Proxy a ->
  Text ->
  Expectation
shouldDeclareTo p@Proxy name =
  I.keys (execDeclare (getToNamed p) mempty) `shouldContain` [name]

fileScenarios = describe "basic scenarios with file-like types" $ do
  it "works with file" $ do
    (Proxy @File) `shouldMakeNamedTo` "Jordan.OpenAPI.SpecDefs.File"
  it "works with directory" $ do
    (Proxy @Directory) `shouldMakeNamedTo` "Jordan.OpenAPI.SpecDefs.Directory"

entryScenarios = describe "bsaic scenarios with a directory-entry-like type" $ do
  it "includes definition for a file" $ do
    (Proxy @FileEntry) `shouldDeclareTo` "Jordan.OpenAPI.SpecDefs.File"
  it "includes definition for a directory" $ do
    (Proxy @FileEntry) `shouldDeclareTo` "Jordan.OpenAPI.SpecDefs.Directory"

recursiveScenarios = describe "scenarios with a recursive data type" $ do
  it "contains the top-level type" $ do
    (Proxy @Managership) `shouldDeclareTo` "Jordan.OpenAPI.SpecDefs.Managership"
  it "contains a nested type" $ do
    (Proxy @Managership) `shouldDeclareTo` "Jordan.OpenAPI.SpecDefs.Person"

primitiveScenarios = describe "primitive FromJSON/ToJSON schema parity" $ do
  it "emits OpenApiInteger for Int in both FromJSON and ToJSON" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @Int)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @Int)) mempty ^. #_namedSchemaSchema
    (toS ^. #_schemaType) `shouldBe` Just OpenApiInteger
    (fromS ^. #_schemaType) `shouldBe` Just OpenApiInteger
  it "emits OpenApiInteger for Integer in both FromJSON and ToJSON" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @Integer)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @Integer)) mempty ^. #_namedSchemaSchema
    (toS ^. #_schemaType) `shouldBe` Just OpenApiInteger
    (fromS ^. #_schemaType) `shouldBe` Just OpenApiInteger
  it "emits float and double formats in both FromJSON and ToJSON" $ do
    let toF = evalDeclare (getToNamed (Proxy @Float)) mempty ^. #_namedSchemaSchema
        fromF = evalDeclare (getFromNamed (Proxy @Float)) mempty ^. #_namedSchemaSchema
        toD = evalDeclare (getToNamed (Proxy @Double)) mempty ^. #_namedSchemaSchema
        fromD = evalDeclare (getFromNamed (Proxy @Double)) mempty ^. #_namedSchemaSchema
    (toF ^. #_schemaFormat) `shouldBe` Just "float"
    (fromF ^. #_schemaFormat) `shouldBe` Just "float"
    (toD ^. #_schemaFormat) `shouldBe` Just "double"
    (fromD ^. #_schemaFormat) `shouldBe` Just "double"

discriminatorScenarios = describe "OpenAPI 3 discriminator support" $ do
  it "names AsVariant schemas cleanly with required single-value string enum on type" $ do
    let fromNS = evalDeclare (getFromNamed (Proxy @Hello)) mempty
        toNS = evalDeclare (getToNamed (Proxy @Hello)) mempty
    (fromNS ^. #_namedSchemaName) `shouldBe` Just "Jordan.OpenAPI.SpecDefs.Hello"
    (toNS ^. #_namedSchemaName) `shouldBe` Just "Jordan.OpenAPI.SpecDefs.Hello"
    (fromNS ^. #_namedSchemaSchema % #_schemaType) `shouldBe` Just OpenApiObject
    (toNS ^. #_namedSchemaSchema % #_schemaType) `shouldBe` Just OpenApiObject
    (fromNS ^. #_namedSchemaSchema % #_schemaRequired) `shouldContain` ["type"]
    (toNS ^. #_namedSchemaSchema % #_schemaRequired) `shouldContain` ["type"]

  it "emits discriminator and mapping for AsUnion (FromJSON and ToJSON)" $ do
    let expectedDisc =
          Just $
            Discriminator
              "type"
              ( I.fromList
                  [ ("hello", "#/components/schemas/Jordan.OpenAPI.SpecDefs.Hello"),
                    ("bye", "#/components/schemas/Jordan.OpenAPI.SpecDefs.Bye")
                  ]
              )
        expectedOneOf =
          Just
            [ Ref (Reference "Jordan.OpenAPI.SpecDefs.Hello"),
              Ref (Reference "Jordan.OpenAPI.SpecDefs.Bye")
            ]
        fromS = evalDeclare (getFromNamed (Proxy @Greeting)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @Greeting)) mempty ^. #_namedSchemaSchema
        fromDefs = execDeclare (getFromNamed (Proxy @Greeting)) mempty
        toDefs = execDeclare (getToNamed (Proxy @Greeting)) mempty
    (fromS ^. #_schemaOneOf) `shouldBe` expectedOneOf
    (toS ^. #_schemaOneOf) `shouldBe` expectedOneOf
    (fromS ^. #_schemaDiscriminator) `shouldBe` expectedDisc
    (toS ^. #_schemaDiscriminator) `shouldBe` expectedDisc
    I.keys fromDefs `shouldContain` ["Jordan.OpenAPI.SpecDefs.Hello", "Jordan.OpenAPI.SpecDefs.Bye"]
    I.keys toDefs `shouldContain` ["Jordan.OpenAPI.SpecDefs.Hello", "Jordan.OpenAPI.SpecDefs.Bye"]

  it "emits full discriminator mapping for nested AsUnion (FromJSON and ToJSON)" $ do
    let expectedDisc =
          Just $
            Discriminator
              "type"
              ( I.fromList
                  [ ("hello", "#/components/schemas/Jordan.OpenAPI.SpecDefs.Hello"),
                    ("bye", "#/components/schemas/Jordan.OpenAPI.SpecDefs.Bye"),
                    ("shout", "#/components/schemas/Jordan.OpenAPI.SpecDefs.Shout")
                  ]
              )
        fromS = evalDeclare (getFromNamed (Proxy @Chat)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @Chat)) mempty ^. #_namedSchemaSchema
        fromDefs = execDeclare (getFromNamed (Proxy @Chat)) mempty
        toDefs = execDeclare (getToNamed (Proxy @Chat)) mempty
    (fromS ^. #_schemaDiscriminator) `shouldBe` expectedDisc
    (toS ^. #_schemaDiscriminator) `shouldBe` expectedDisc
    I.keys fromDefs
      `shouldContain` [ "Jordan.OpenAPI.SpecDefs.Greeting",
                        "Jordan.OpenAPI.SpecDefs.Hello",
                        "Jordan.OpenAPI.SpecDefs.Bye",
                        "Jordan.OpenAPI.SpecDefs.Shout"
                      ]
    I.keys toDefs
      `shouldContain` [ "Jordan.OpenAPI.SpecDefs.Greeting",
                        "Jordan.OpenAPI.SpecDefs.Hello",
                        "Jordan.OpenAPI.SpecDefs.Bye",
                        "Jordan.OpenAPI.SpecDefs.Shout"
                      ]

  it "emits discriminator for hand-written tagged unions with named branches" $ do
    let expectedDisc =
          Just $
            Discriminator
              "kind"
              ( I.fromList
                  [ ("alpha", "#/components/schemas/HandTagged.Alpha"),
                    ("beta", "#/components/schemas/HandTagged.Beta")
                  ]
              )
        fromS = evalDeclare (getFromNamed (Proxy @HandTagged)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @HandTagged)) mempty ^. #_namedSchemaSchema
    (fromS ^. #_schemaDiscriminator) `shouldBe` expectedDisc
    (toS ^. #_schemaDiscriminator) `shouldBe` expectedDisc

  it "does not emit discriminator for inline (unnamed) branches or non-tagged unions" $ do
    let inlineS = evalDeclare (getFromNamed (Proxy @InlineTagged)) mempty ^. #_namedSchemaSchema
        eitherS = evalDeclare (getFromNamed (Proxy @(Either File Directory))) mempty ^. #_namedSchemaSchema
    (inlineS ^. #_schemaDiscriminator) `shouldBe` Nothing
    (eitherS ^. #_schemaDiscriminator) `shouldBe` Nothing

standardInstanceSchemas = describe "standard instance schemas" $ do
  it "emits OpenApiInteger for signed and unsigned bounded integer types" $ do
    let checkInt :: forall a. (FromJSON a, ToJSON a) => Proxy a -> Maybe Text -> Expectation
        checkInt p expectedFmt = do
          let fromS = evalDeclare (getFromNamed p) mempty ^. #_namedSchemaSchema
              toS = evalDeclare (getToNamed p) mempty ^. #_namedSchemaSchema
          (fromS ^. #_schemaType) `shouldBe` Just OpenApiInteger
          (toS ^. #_schemaType) `shouldBe` Just OpenApiInteger
          (fromS ^. #_schemaFormat) `shouldBe` expectedFmt
          (toS ^. #_schemaFormat) `shouldBe` expectedFmt
    checkInt (Proxy @Int8) Nothing
    checkInt (Proxy @Int16) Nothing
    checkInt (Proxy @Int32) (Just "int32")
    checkInt (Proxy @Int64) (Just "int64")
    checkInt (Proxy @Word) Nothing
    checkInt (Proxy @Word8) Nothing
    checkInt (Proxy @Word16) Nothing
    checkInt (Proxy @Word32) Nothing
    checkInt (Proxy @Word64) Nothing

  it "emits uniqueItems: true for Set in both FromJSON and ToJSON" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @(Set Int))) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @(Set Int))) mempty ^. #_namedSchemaSchema
    (fromS ^. #_schemaType) `shouldBe` Just OpenApiArray
    (toS ^. #_schemaType) `shouldBe` Just OpenApiArray
    (fromS ^. #_schemaUniqueItems) `shouldBe` Just True
    (toS ^. #_schemaUniqueItems) `shouldBe` Just True

  it "emits minItems: 1 for NonEmpty in both FromJSON and ToJSON" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @(NonEmpty Int))) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @(NonEmpty Int))) mempty ^. #_namedSchemaSchema
    (fromS ^. #_schemaType) `shouldBe` Just OpenApiArray
    (toS ^. #_schemaType) `shouldBe` Just OpenApiArray
    (fromS ^. #_schemaMinItems) `shouldBe` Just 1
    (toS ^. #_schemaMinItems) `shouldBe` Just 1

  it "emits OpenApiArray with OpenApiItemsArray for tuples" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @(Int, Text, Bool))) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @(Int, Text, Bool))) mempty ^. #_namedSchemaSchema
    (fromS ^. #_schemaType) `shouldBe` Just OpenApiArray
    (toS ^. #_schemaType) `shouldBe` Just OpenApiArray
    case fromS ^. #_schemaItems of
      Just (OpenApiItemsArray xs) -> length xs `shouldBe` 3
      other -> error ("Unexpected FromJSON tuple items: " <> show other)
    case toS ^. #_schemaItems of
      Just (OpenApiItemsArray xs) -> length xs `shouldBe` 3
      other -> error ("Unexpected ToJSON tuple items: " <> show other)

  it "emits uuid format for UUID in both FromJSON and ToJSON" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @UUID)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @UUID)) mempty ^. #_namedSchemaSchema
    (fromS ^. #_schemaType) `shouldBe` Just OpenApiString
    (toS ^. #_schemaType) `shouldBe` Just OpenApiString
    (fromS ^. #_schemaFormat) `shouldBe` Just "uuid"
    (toS ^. #_schemaFormat) `shouldBe` Just "uuid"

  it "emits date-time format for UTCTime in both FromJSON and ToJSON" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @UTCTime)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @UTCTime)) mempty ^. #_namedSchemaSchema
    (fromS ^. #_schemaType) `shouldBe` Just OpenApiString
    (toS ^. #_schemaType) `shouldBe` Just OpenApiString
    (fromS ^. #_schemaFormat) `shouldBe` Just "date-time"
    (toS ^. #_schemaFormat) `shouldBe` Just "date-time"

genericOptionSchemas = describe "Generic WithOptions OpenAPI schemas" $ do
  it "applies FieldLabelModifier to object properties and required list" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @SnakeUser)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @SnakeUser)) mempty ^. #_namedSchemaSchema
    I.keys (fromS ^. #_schemaProperties) `shouldBe` ["first_name", "last_name"]
    I.keys (toS ^. #_schemaProperties) `shouldBe` ["first_name", "last_name"]
    (fromS ^. #_schemaRequired) `shouldBe` ["first_name"]
    (toS ^. #_schemaRequired) `shouldBe` ["first_name"]

  it "applies ConstructorTagModifier to enum values" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @SnakeEnum)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @SnakeEnum)) mempty ^. #_namedSchemaSchema
    (fromS ^. #_schemaEnum) `shouldBe` Just [String "first_option", String "second_option"]
    (toS ^. #_schemaEnum) `shouldBe` Just [String "first_option", String "second_option"]

fieldDescriptionSchemas = describe "field descriptions" $ do
  it "preserves field descriptions in both FromJSON and ToJSON schemas" $ do
    let fromS = evalDeclare (getFromNamed (Proxy @DescribedDoc)) mempty ^. #_namedSchemaSchema
        toS = evalDeclare (getToNamed (Proxy @DescribedDoc)) mempty ^. #_namedSchemaSchema
    case I.lookup "title" (fromS ^. #_schemaProperties) of
      Just (Inline s) -> (s ^. #_schemaDescription) `shouldBe` Just "Document title"
      other -> error ("Unexpected FromJSON title property: " <> show other)
    case I.lookup "summary" (fromS ^. #_schemaProperties) of
      Just (Inline s) -> (s ^. #_schemaDescription) `shouldBe` Just "Optional summary"
      other -> error ("Unexpected FromJSON summary property: " <> show other)
    case I.lookup "title" (toS ^. #_schemaProperties) of
      Just (Inline s) -> (s ^. #_schemaDescription) `shouldBe` Just "Document title"
      other -> error ("Unexpected ToJSON title property: " <> show other)
