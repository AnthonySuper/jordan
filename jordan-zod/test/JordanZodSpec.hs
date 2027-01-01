{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Data.Either (isLeft, isRight)
import Data.Int (Int16, Int32, Int64, Int8)
import qualified Data.IntMap.Strict as IntMap
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Ratio (Ratio)
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Data.Word (Word16, Word32, Word64, Word8)
import Jordan (FromJSON, ToJSON)
import Jordan.Zod
import Jordan.Zod.SpecDefs
import Test.Hspec

main :: IO ()
main = hspec $ do
  primitiveTests
  recordTests
  enumAndUnionTests
  discriminatedUnionTests
  recursiveTests
  collectionAndTupleTests
  parityTests

primitiveTests :: Spec
primitiveTests = describe "primitives and formats" $ do
  it "renders standard primitives cleanly" $ do
    zodRootExpr (fromJSONSchema (Proxy @Text)) `shouldBe` ZString Nothing
    zodRootExpr (fromJSONSchema (Proxy @Bool)) `shouldBe` ZBool
    zodRootExpr (fromJSONSchema (Proxy @())) `shouldBe` ZNull
    zodRootExpr (fromJSONSchema (Proxy @Int)) `shouldBe` ZNumber ZInt
    zodRootExpr (fromJSONSchema (Proxy @Integer)) `shouldBe` ZNumber ZInt
    zodRootExpr (fromJSONSchema (Proxy @Double)) `shouldBe` ZNumber ZFloat
    zodRootExpr (fromJSONSchema (Proxy @Float)) `shouldBe` ZNumber ZFloat
    renderZodExpr Map.empty (ZNumber ZInt) `shouldBe` "z.int()"
    renderZodExpr Map.empty (ZNumber ZFloat) `shouldBe` "z.number()"

  it "renders UUID and UTCTime with Zod v4 format helpers" $ do
    renderZodExpr Map.empty (zodRootExpr (fromJSONSchema (Proxy @UUID))) `shouldBe` "z.uuid()"
    renderZodExpr Map.empty (zodRootExpr (toJSONSchema (Proxy @UUID))) `shouldBe` "z.uuid()"
    renderZodExpr Map.empty (zodRootExpr (fromJSONSchema (Proxy @UTCTime))) `shouldBe` "z.iso.datetime({ offset: true })"
    renderZodExpr Map.empty (zodRootExpr (toJSONSchema (Proxy @UTCTime))) `shouldBe` "z.iso.datetime({ offset: true })"

  it "treats all bounded integer types as ZNumber ZInt" $ do
    let checkInt :: forall a. (FromJSON a, ToJSON a) => Proxy a -> Expectation
        checkInt p = do
          zodRootExpr (fromJSONSchema p) `shouldBe` ZNumber ZInt
          zodRootExpr (toJSONSchema p) `shouldBe` ZNumber ZInt
    checkInt (Proxy @Int8)
    checkInt (Proxy @Int16)
    checkInt (Proxy @Int32)
    checkInt (Proxy @Int64)
    checkInt (Proxy @Word)
    checkInt (Proxy @Word8)
    checkInt (Proxy @Word16)
    checkInt (Proxy @Word32)
    checkInt (Proxy @Word64)

recordTests :: Spec
recordTests = describe "records and optional fields" $ do
  it "emits record fields in alphabetical order with clean TypeScript" $ do
    let rendered = renderToJSON (Proxy @Person)
    rendered
      `shouldBe` T.unlines
        [ "import { z } from \"zod\";",
          "",
          "export const PersonSchema = z.object({",
          "  age: z.int(),",
          "  firstName: z.string(),",
          "  lastName: z.string(),",
          "});",
          "export type Person = z.infer<typeof PersonSchema>;"
        ]

  it "renders optional fields for OmitNothingFields and nullable fields for KeepNothingFields" $ do
    let toSnake = renderToJSON (Proxy @SnakeUser)
        fromSnake = renderFromJSON (Proxy @SnakeUser)
        keepNull = renderToJSON (Proxy @KeepNullUser)
    toSnake `shouldSatisfy` T.isInfixOf "first_name: z.string(),"
    toSnake `shouldSatisfy` T.isInfixOf "last_name: z.string().optional(),"
    fromSnake `shouldSatisfy` T.isInfixOf "last_name: z.string().nullable().optional(),"
    keepNull `shouldSatisfy` T.isInfixOf "bio: z.string().nullable(),"

  it "renders field descriptions when present" $ do
    let rendered = renderFromJSON (Proxy @(Ratio Int))
    rendered `shouldSatisfy` T.isInfixOf ".describe(\"numerator of the ratio\")"
    rendered `shouldSatisfy` T.isInfixOf ".describe(\"denominator of the ratio\")"

enumAndUnionTests :: Spec
enumAndUnionTests = describe "enums and union simplification" $ do
  it "collapses string literal unions into z.enum" $ do
    let rendered = renderToJSON (Proxy @SnakeEnum)
    rendered `shouldSatisfy` T.isInfixOf "z.enum([\"first_option\", \"second_option\", \"third_option\"])"

  it "collapses T | null into .nullable() regardless of branch order" $ do
    zodRootExpr (fromJSONSchema (Proxy @(Maybe Text))) `shouldBe` ZNullable (ZString Nothing)
    zodRootExpr (toJSONSchema (Proxy @(Maybe Text))) `shouldBe` ZNullable (ZString Nothing)
    renderZodExpr Map.empty (zodRootExpr (fromJSONSchema (Proxy @(Maybe Text)))) `shouldBe` "z.string().nullable()"

discriminatedUnionTests :: Spec
discriminatedUnionTests = describe "discriminated unions" $ do
  it "emits z.discriminatedUnion for AsUnion with topologically ordered arms" $ do
    let rendered = renderToJSON (Proxy @Greeting)
    rendered `shouldSatisfy` T.isInfixOf "export const ByeSchema = z.object({"
    rendered `shouldSatisfy` T.isInfixOf "export const HelloSchema = z.object({"
    rendered `shouldSatisfy` T.isInfixOf "export const GreetingSchema = z.discriminatedUnion(\"type\", [HelloSchema, ByeSchema]);"
    let byePos = T.length (fst (T.breakOn "export const ByeSchema" rendered))
        helloPos = T.length (fst (T.breakOn "export const HelloSchema" rendered))
        greetingPos = T.length (fst (T.breakOn "export const GreetingSchema" rendered))
    byePos `shouldSatisfy` (< greetingPos)
    helloPos `shouldSatisfy` (< greetingPos)

  it "flattens nested AsUnion into a single z.discriminatedUnion of object arms" $ do
    let rendered = renderToJSON (Proxy @Chat)
    rendered `shouldSatisfy` T.isInfixOf "export const ChatSchema = z.discriminatedUnion(\"type\", [HelloSchema, ByeSchema, ShoutSchema]);"

  it "detects hand-written tagged unions with custom discriminator key" $ do
    let rendered = renderToJSON (Proxy @HandTagged)
    rendered `shouldSatisfy` T.isInfixOf "z.discriminatedUnion(\"kind\", [AlphaSchema, BetaSchema])"

  it "detects inline unnamed tagged unions as z.discriminatedUnion" $ do
    let rendered = renderFromJSON (Proxy @InlineTagged)
    rendered `shouldSatisfy` T.isInfixOf "z.discriminatedUnion(\"type\", ["

recursiveTests :: Spec
recursiveTests = describe "recursive and mutually recursive types" $ do
  it "uses Zod v4 getter syntax for self-recursive object properties" $ do
    let rendered = renderToJSON (Proxy @Managership)
    rendered `shouldSatisfy` T.isInfixOf "get underlings() {\n    return z.array(ManagershipSchema);\n  },"
    rendered `shouldNotSatisfy` T.isInfixOf "z.lazy"
    rendered `shouldSatisfy` T.isInfixOf "export type Managership = z.infer<typeof ManagershipSchema>;"

  it "uses getter syntax for mutually recursive objects without z.lazy" $ do
    let rendered = renderToJSON (Proxy @FileEntry)
    rendered `shouldSatisfy` T.isInfixOf "get getEntries() {\n    return z.array(FileEntrySchema);\n  },"
    rendered `shouldNotSatisfy` T.isInfixOf "z.lazy"
    let dirPos = T.length (fst (T.breakOn "export const DirectorySchema" rendered))
        fileEntryPos = T.length (fst (T.breakOn "export const FileEntrySchema" rendered))
    dirPos `shouldSatisfy` (< fileEntryPos)

  it "handles recursive sum types without looping" $ do
    let rendered = renderToJSON (Proxy @Rank)
    rendered `shouldSatisfy` T.isInfixOf "export const RankSchema"

  it "falls back to z.lazy with explicit z.ZodType annotation for pure non-object cycles" $ do
    let rendered = renderToJSON (Proxy @RecList)
    rendered `shouldSatisfy` T.isInfixOf "export type RecList = RecList[];"
    rendered `shouldSatisfy` T.isInfixOf "export const RecListSchema: z.ZodType<RecList> = z.array(z.lazy(() => RecListSchema));"

collectionAndTupleTests :: Spec
collectionAndTupleTests = describe "collections and tuples" $ do
  it "renders Map and IntMap as z.record(z.string(), ...)" $ do
    renderZodExpr Map.empty (zodRootExpr (toJSONSchema (Proxy @(Map.Map Text Int))))
      `shouldBe` "z.record(z.string(), z.int())"
    renderZodExpr Map.empty (zodRootExpr (toJSONSchema (Proxy @(IntMap.IntMap Text))))
      `shouldBe` "z.record(z.string(), z.string())"

  it "renders NonEmpty with .min(1)" $ do
    renderZodExpr Map.empty (zodRootExpr (fromJSONSchema (Proxy @(NonEmpty Int))))
      `shouldBe` "z.array(z.int()).min(1)"
    renderZodExpr Map.empty (zodRootExpr (toJSONSchema (Proxy @(NonEmpty Int))))
      `shouldBe` "z.array(z.int()).min(1)"

  it "renders tuples as z.tuple([...])" $ do
    renderZodExpr Map.empty (zodRootExpr (fromJSONSchema (Proxy @(Int, Text, Bool))))
      `shouldBe` "z.tuple([z.int(), z.string(), z.boolean()])"

parityTests :: Spec
parityTests = describe "FromJSON/ToJSON structural parity checking" $ do
  it "passes for matching types across records, unions, recursion, collections, and validateJSON" $ do
    let expectMatch :: forall a. (FromJSON a, ToJSON a) => Proxy a -> Expectation
        expectMatch p = case checkSchemaParity p of
          Right _ -> pure ()
          Left diffs -> expectationFailure (T.unpack (renderSchemaDiffs diffs))
    expectMatch (Proxy @Person)
    expectMatch (Proxy @SnakeUser)
    expectMatch (Proxy @KeepNullUser)
    expectMatch (Proxy @SnakeEnum)
    expectMatch (Proxy @Greeting)
    expectMatch (Proxy @Chat)
    expectMatch (Proxy @HandTagged)
    expectMatch (Proxy @Managership)
    expectMatch (Proxy @FileEntry)
    expectMatch (Proxy @Rank)
    expectMatch (Proxy @RecList)
    expectMatch (Proxy @(Maybe Text))
    expectMatch (Proxy @(Either Int Text))
    expectMatch (Proxy @(Int, Text, Bool))
    expectMatch (Proxy @(Map.Map Text Int))
    expectMatch (Proxy @(NonEmpty Int))
    expectMatch (Proxy @(Set Int))
    expectMatch (Proxy @UUID)
    expectMatch (Proxy @UTCTime)
    expectMatch (Proxy @(Ratio Int))
    expectMatch (Proxy @NonEmptyName)

  it "passes strict parity for KeepNullUser and flags OmitNothingFields nullability asymmetry under strictParityOptions" $ do
    checkSchemaParityWith strictParityOptions (Proxy @KeepNullUser) `shouldSatisfy` isRight
    checkSchemaParityWith strictParityOptions (Proxy @SnakeUser) `shouldSatisfy` isLeft

  it "always flags reverse nullability asymmetry (ToJSON emitting null when FromJSON rejects it)" $ do
    checkSchemaParity (Proxy @ReverseNullMismatch) `shouldSatisfy` isLeft

  it "detects missing field in ToJSON" $ do
    case checkSchemaParity (Proxy @MissingFieldMismatch) of
      Left [SchemaDiff [] (MissingInToJSON "b" _)] -> pure ()
      other -> expectationFailure ("unexpected: " <> show other)

  it "detects extra field in ToJSON" $ do
    case checkSchemaParity (Proxy @ExtraFieldMismatch) of
      Left [SchemaDiff [] (MissingInFromJSON "b" _)] -> pure ()
      other -> expectationFailure ("unexpected: " <> show other)

  it "detects field type mismatch" $ do
    case checkSchemaParity (Proxy @FieldTypeMismatch) of
      Left [SchemaDiff [PathField "count"] (TypeMismatch (ZNumber ZInt) (ZString Nothing))] -> pure ()
      other -> expectationFailure ("unexpected: " <> show other)

  it "detects field optionality mismatch" $ do
    case checkSchemaParity (Proxy @OptionalityMismatch) of
      Left (SchemaDiff [] (FieldOptionalityMismatch "note" True False) : _) -> pure ()
      other -> expectationFailure ("unexpected: " <> show other)

  it "detects enum mismatch" $ do
    case checkSchemaParity (Proxy @EnumMismatch) of
      Left [SchemaDiff [] (EnumValuesMismatch onlyF onlyT)] -> do
        onlyF `shouldSatisfy` (\s -> "b" `elem` s)
        onlyT `shouldSatisfy` (\s -> "c" `elem` s)
      other -> expectationFailure ("unexpected: " <> show other)

  it "detects tuple length mismatch" $ do
    case checkSchemaParity (Proxy @TupleLenMismatch) of
      Left [SchemaDiff [] (TupleLengthMismatch 2 1)] -> pure ()
      other -> expectationFailure ("unexpected: " <> show other)

  it "detects format mismatch" $ do
    case checkSchemaParity (Proxy @FormatMismatchType) of
      Left [SchemaDiff [] (FormatMismatch (Just ZFmtUUID) Nothing)] -> pure ()
      other -> expectationFailure ("unexpected: " <> show other)

  it "detects array constraint mismatch" $ do
    case checkSchemaParity (Proxy @ArrayConstraintMismatchType) of
      Left [SchemaDiff [] (ArrayConstraintMismatch (Just 1) Nothing False False)] -> pure ()
      other -> expectationFailure ("unexpected: " <> show other)

  it "renders bidirectional output when parity succeeds" $ do
    renderBidirectional (Proxy @Greeting) `shouldSatisfy` isRight
    renderBidirectional (Proxy @FieldTypeMismatch) `shouldSatisfy` isLeft
