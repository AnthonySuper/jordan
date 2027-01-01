{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BS
#if MIN_VERSION_openapi3(3,2,5)
import qualified Data.HashMap.Strict.InsOrd.Compat as I
#else
import qualified Data.HashMap.Strict.InsOrd as I
#endif
import Data.OpenApi
import Data.OpenApi.Declare (Declare, evalDeclare, execDeclare)
import Data.OpenApi.Internal
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Jordan (FromJSON (..), ToJSON (..))
import Jordan.OpenAPI (JordanToJSONSchema, getFromNamed, getToNamed)
import Jordan.OpenAPI.SpecDefs
import Optics.Operators ((^.))
import Optics.Optic ((%))
import Test.Hspec (Expectation, SpecWith, before, describe, hspec, it, shouldBe, shouldContain)

main = do
  hspec $ do
    fileScenarios
    entryScenarios
    recursiveScenarios
    primitiveScenarios
    discriminatorScenarios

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
