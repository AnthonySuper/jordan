{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Jordan.SchemaSpec (spec) where

import Data.Functor (($>))
import Data.Int (Int16, Int32, Int64, Int8)
import Data.IntMap.Strict (IntMap)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Ratio (Ratio)
import Data.Scientific (Scientific)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Data.Word (Word16, Word32, Word64, Word8)
import GHC.Generics (Generic)
import Jordan
import Jordan.Schema
import Test.Hspec
import Test.QuickCheck

-- ---------------------------------------------------------------------------
-- Test data types
-- ---------------------------------------------------------------------------

data SnakeRecord = SnakeRecord
  { srFirstName :: Text,
    srLastName :: Maybe Text,
    srAge :: Int
  }
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "sr") SnakeCase), OmitNothingFields] SnakeRecord)
  instance
    FromJSON SnakeRecord

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "sr") SnakeCase), OmitNothingFields] SnakeRecord)
  instance
    ToJSON SnakeRecord

data KeepNullRecord = KeepNullRecord
  { knName :: Text,
    knNick :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[KeepNothingFields] KeepNullRecord)
  instance
    FromJSON KeepNullRecord

deriving via
  (WithOptions '[KeepNothingFields] KeepNullRecord)
  instance
    ToJSON KeepNullRecord

data Color
  = ColorRed
  | ColorGreen
  | ColorBlue
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[ConstructorTagModifier (ComposeModifier (DropPrefix "Color") LowerCase)] Color)
  instance
    FromJSON Color

deriving via
  (WithOptions '[ConstructorTagModifier (ComposeModifier (DropPrefix "Color") LowerCase)] Color)
  instance
    ToJSON Color

data Category = Category
  { catName :: Text,
    catChildren :: [Category]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data MutualA = MutualA
  { aLabel :: Text,
    aNext :: Maybe MutualB
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data MutualB = MutualB
  { bCount :: Int,
    bBack :: [MutualA]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data PingMsg = PingMsg {pingSeq :: Int}
  deriving stock (Show, Eq, Generic)

instance Discriminated PingMsg where
  type Discriminant PingMsg = "ping"

deriving via AsVariant PingMsg instance FromJSON PingMsg
deriving via AsVariant PingMsg instance ToJSON PingMsg
deriving via AsVariant PingMsg instance HasDiscriminants PingMsg

data PongMsg = PongMsg {pongSeq :: Int, pongOk :: Bool}
  deriving stock (Show, Eq, Generic)

instance Discriminated PongMsg where
  type Discriminant PongMsg = "pong"

deriving via AsVariant PongMsg instance FromJSON PongMsg
deriving via AsVariant PongMsg instance ToJSON PongMsg
deriving via AsVariant PongMsg instance HasDiscriminants PongMsg

data ResetMsg = ResetMsg
  deriving stock (Show, Eq, Generic)

instance Discriminated ResetMsg where
  type Discriminant ResetMsg = "reset"

deriving via AsVariant ResetMsg instance FromJSON ResetMsg
deriving via AsVariant ResetMsg instance ToJSON ResetMsg
deriving via AsVariant ResetMsg instance HasDiscriminants ResetMsg

data ControlMsg
  = CPing PingMsg
  | CPong PongMsg
  deriving stock (Show, Eq, Generic)

deriving via AsUnion ControlMsg instance FromJSON ControlMsg
deriving via AsUnion ControlMsg instance ToJSON ControlMsg
deriving via AsUnion ControlMsg instance HasDiscriminants ControlMsg

data WireMsg
  = WControl ControlMsg
  | WReset ResetMsg
  deriving stock (Show, Eq, Generic)

deriving via AsUnion WireMsg instance FromJSON WireMsg
deriving via AsUnion WireMsg instance ToJSON WireMsg
deriving via AsUnion WireMsg instance HasDiscriminants WireMsg

data DescribedRec = DescribedRec
  { drId :: Int,
    drNote :: Maybe Text
  }
  deriving stock (Show, Eq)

instance FromJSON DescribedRec where
  fromJSON =
    parseObject $
      DescribedRec
        <$> parseDescribeFieldWith "id" "Unique identifier" fromJSON
        <*> parseDescribeFieldWithDefault "note" "Optional note" (Just <$> fromJSON) Nothing

instance ToJSON DescribedRec where
  toJSON =
    serializeObject $
      divide
        (\(DescribedRec i n) -> (i, n))
        (serializeDescribeFieldWith "id" "Unique identifier" toJSON)
        (serializeJust "note" toJSON)

newtype PositiveInt = PositiveInt Int
  deriving stock (Show, Eq)

instance FromJSON PositiveInt where
  fromJSON = validateJSON (check <$> parseInt)
    where
      check n
        | n > 0 = Right (PositiveInt n)
        | otherwise = Left "must be positive"

instance ToJSON PositiveInt where
  toJSON = contramap (\(PositiveInt n) -> n) serializeInt

-- Deliberately mismatched FromJSON / ToJSON types for parity failure tests
data MissingToFieldRec = MissingToFieldRec Int Text

instance FromJSON MissingToFieldRec where
  fromJSON = parseObject $ MissingToFieldRec <$> parseField "a" <*> parseField "b"

instance ToJSON MissingToFieldRec where
  toJSON = serializeObject $ contramap (\(MissingToFieldRec a _) -> a) (serializeField "a")

data MissingFromFieldRec = MissingFromFieldRec Int Text

instance FromJSON MissingFromFieldRec where
  fromJSON = parseObject $ (`MissingFromFieldRec` "") <$> parseField "a"

instance ToJSON MissingFromFieldRec where
  toJSON =
    serializeObject $
      divide
        (\(MissingFromFieldRec a b) -> (a, b))
        (serializeField "a")
        (serializeField "b")

data TypeMismatchRec = TypeMismatchRec Int

instance FromJSON TypeMismatchRec where
  fromJSON = parseObject $ TypeMismatchRec <$> parseField "x"

instance ToJSON TypeMismatchRec where
  toJSON = serializeObject $ contramap (\(TypeMismatchRec n) -> T.pack (show n)) (serializeField "x")

data RequiredMismatchRec = RequiredMismatchRec (Maybe Int)

instance FromJSON RequiredMismatchRec where
  fromJSON = parseObject $ RequiredMismatchRec <$> parseFieldWithDefault "x" (Just <$> fromJSON) Nothing

instance ToJSON RequiredMismatchRec where
  toJSON = serializeObject $ contramap (\(RequiredMismatchRec x) -> x) (serializeField "x")

data FormatMismatchRec = FormatMismatchRec Text

instance FromJSON FormatMismatchRec where
  fromJSON = addFormat "uuid" (FormatMismatchRec <$> parseText)

instance ToJSON FormatMismatchRec where
  toJSON = addSerializerFormat "date-time" (contramap (\(FormatMismatchRec t) -> t) serializeText)

data ReverseNullMismatch = ReverseNullMismatch (Maybe Text)

instance FromJSON ReverseNullMismatch where
  fromJSON = parseObject $ ReverseNullMismatch <$> parseFieldWithDefault "x" (Just <$> parseText) Nothing

instance ToJSON ReverseNullMismatch where
  toJSON =
    serializeObject $
      contramap (\(ReverseNullMismatch x) -> fmap Just x) (serializeJust "x" toJSON)

-- ---------------------------------------------------------------------------
-- QuickCheck generator for arbitrary TypeDefinitions
-- ---------------------------------------------------------------------------

genIdent :: Gen Text
genIdent = T.pack <$> listOf1 (elements ['a' .. 'z'])

genTypeDef :: Int -> Gen TypeDefinition
genTypeDef n
  | n <= 0 =
      oneof
        [ pure JordanString,
          pure JordanNum,
          pure JordanInt,
          pure JordanBool,
          pure JordanNull,
          JordanLiteral <$> genIdent
        ]
  | otherwise =
      oneof
        [ genTypeDef 0,
          JordanFormatted <$> elements ["uuid", "date-time", "int32", "double", "email"] <*> genTypeDef (n - 1),
          JordanDictionary <$> genTypeDef (n - 1),
          JordanArray <$> genTypeDef (n - 1) <*> elements [Nothing, Just 1, Just 2] <*> arbitrary,
          JordanTuple <$> resize 3 (listOf1 (genTypeDef (n - 1))),
          JordanObject . Map.fromList <$> resize 4 (listOf genField),
          JordanOneOf <$> resize 3 (listOf1 (genTypeDef (n - 1)))
        ]
  where
    genField = do
      k <- genIdent
      ty <- genTypeDef (n - 1)
      req <- arbitrary
      pure (k, SchemaField ty req Nothing)

-- ---------------------------------------------------------------------------
-- Spec
-- ---------------------------------------------------------------------------

spec :: Spec
spec = describe "Jordan.Schema" $ do
  describe "primitive and formatted schemas" $ do
    it "uses nullary constructors for unformatted primitives" $ do
      schemaRoot (fromJSONSchema (Proxy @Text)) `shouldBe` JordanString
      schemaRoot (toJSONSchema (Proxy @Text)) `shouldBe` JordanString
      schemaRoot (fromJSONSchema (Proxy @Bool)) `shouldBe` JordanBool
      schemaRoot (toJSONSchema (Proxy @Bool)) `shouldBe` JordanBool
      schemaRoot (fromJSONSchema (Proxy @())) `shouldBe` JordanNull
      schemaRoot (toJSONSchema (Proxy @())) `shouldBe` JordanNull
      schemaRoot (fromJSONSchema (Proxy @Scientific)) `shouldBe` JordanNum
      schemaRoot (toJSONSchema (Proxy @Scientific)) `shouldBe` JordanNum
      schemaRoot (fromJSONSchema (Proxy @Int)) `shouldBe` JordanInt
      schemaRoot (toJSONSchema (Proxy @Int)) `shouldBe` JordanInt
      schemaRoot (fromJSONSchema (Proxy @Integer)) `shouldBe` JordanInt
      schemaRoot (toJSONSchema (Proxy @Integer)) `shouldBe` JordanInt

    it "wraps formatted primitives with JordanFormatted Text TypeDefinition" $ do
      schemaRoot (fromJSONSchema (Proxy @Float)) `shouldBe` JordanFormatted "float" JordanNum
      schemaRoot (toJSONSchema (Proxy @Float)) `shouldBe` JordanFormatted "float" JordanNum
      schemaRoot (fromJSONSchema (Proxy @Double)) `shouldBe` JordanFormatted "double" JordanNum
      schemaRoot (toJSONSchema (Proxy @Double)) `shouldBe` JordanFormatted "double" JordanNum
      schemaRoot (fromJSONSchema (Proxy @Int32)) `shouldBe` JordanFormatted "int32" JordanInt
      schemaRoot (toJSONSchema (Proxy @Int32)) `shouldBe` JordanFormatted "int32" JordanInt
      schemaRoot (fromJSONSchema (Proxy @Int64)) `shouldBe` JordanFormatted "int64" JordanInt
      schemaRoot (toJSONSchema (Proxy @Int64)) `shouldBe` JordanFormatted "int64" JordanInt
      schemaRoot (fromJSONSchema (Proxy @UUID)) `shouldBe` JordanFormatted "uuid" JordanString
      schemaRoot (toJSONSchema (Proxy @UUID)) `shouldBe` JordanFormatted "uuid" JordanString
      schemaRoot (fromJSONSchema (Proxy @UTCTime)) `shouldBe` JordanFormatted "date-time" JordanString
      schemaRoot (toJSONSchema (Proxy @UTCTime)) `shouldBe` JordanFormatted "date-time" JordanString

  describe "collections, tuples, objects, and metadata" $ do
    it "records uniqueItems for Set and minItems for NonEmpty" $ do
      schemaRoot (fromJSONSchema (Proxy @(Set Int))) `shouldBe` JordanArray JordanInt Nothing True
      schemaRoot (toJSONSchema (Proxy @(Set Int))) `shouldBe` JordanArray JordanInt Nothing True
      schemaRoot (fromJSONSchema (Proxy @(NonEmpty Text))) `shouldBe` JordanArray JordanString (Just 1) False
      schemaRoot (toJSONSchema (Proxy @(NonEmpty Text))) `shouldBe` JordanArray JordanString (Just 1) False

    it "records dictionaries and tuples" $ do
      schemaRoot (fromJSONSchema (Proxy @(Map.Map Text Int))) `shouldBe` JordanDictionary JordanInt
      schemaRoot (toJSONSchema (Proxy @(IntMap Bool))) `shouldBe` JordanDictionary JordanBool
      schemaRoot (fromJSONSchema (Proxy @(Int, Text, Bool))) `shouldBe` JordanTuple [JordanInt, JordanString, JordanBool]
      schemaRoot (toJSONSchema (Proxy @(Int, Text, Bool))) `shouldBe` JordanTuple [JordanInt, JordanString, JordanBool]

    it "stores object fields in deterministic alphabetical Map order and preserves descriptions" $ do
      let fromS = fromJSONSchema (Proxy @SnakeRecord)
          toS = toJSONSchema (Proxy @SnakeRecord)
      case schemaRoot fromS of
        JordanObject fields -> Map.keys fields `shouldBe` ["age", "first_name", "last_name"]
        other -> expectationFailure ("Expected JordanObject, got: " <> show other)
      case schemaRoot toS of
        JordanObject fields -> Map.keys fields `shouldBe` ["age", "first_name", "last_name"]
        other -> expectationFailure ("Expected JordanObject, got: " <> show other)

      let descFrom = fromJSONSchema (Proxy @DescribedRec)
          descTo = toJSONSchema (Proxy @DescribedRec)
      case schemaRoot descFrom of
        JordanObject fields -> do
          fmap fieldDescription (Map.lookup "id" fields) `shouldBe` Just (Just "Unique identifier")
          fmap fieldDescription (Map.lookup "note" fields) `shouldBe` Just (Just "Optional note")
          fmap fieldRequired (Map.lookup "note" fields) `shouldBe` Just False
        other -> expectationFailure ("Expected JordanObject, got: " <> show other)
      case schemaRoot descTo of
        JordanObject fields ->
          fmap fieldDescription (Map.lookup "id" fields) `shouldBe` Just (Just "Unique identifier")
        other -> expectationFailure ("Expected JordanObject, got: " <> show other)

  describe "schema analysis helpers" $ do
    it "collapses string literal unions into enums" $ do
      let s = fromJSONSchema (Proxy @Color)
      case schemaRoot s of
        JordanOneOf branches -> collapseStringEnum branches `shouldBe` Just ["red", "green", "blue"]
        other -> expectationFailure ("Expected JordanOneOf, got: " <> show other)

    it "detects nullable unions regardless of branch order" $ do
      case schemaRoot (fromJSONSchema (Proxy @(Maybe Int))) of
        JordanOneOf branches -> splitNullable branches `shouldBe` (True, [JordanInt])
        other -> expectationFailure ("Expected JordanOneOf, got: " <> show other)
      case schemaRoot (toJSONSchema (Proxy @(Maybe Int))) of
        JordanOneOf branches -> splitNullable branches `shouldBe` (True, [JordanInt])
        other -> expectationFailure ("Expected JordanOneOf, got: " <> show other)

    it "infers discriminators for AsUnion and nested AsUnion" $ do
      let ctrl = fromJSONSchema (Proxy @ControlMsg)
      case schemaRoot ctrl of
        JordanOneOf branches ->
          inferDiscriminator (schemaDefs ctrl) branches
            `shouldBe` Just
              ( DiscriminatorInfo
                  "type"
                  [ ("ping", "Jordan.SchemaSpec.PingMsg"),
                    ("pong", "Jordan.SchemaSpec.PongMsg")
                  ]
              )
        other -> expectationFailure ("Expected JordanOneOf, got: " <> show other)

      let wire = toJSONSchema (Proxy @WireMsg)
      case schemaRoot wire of
        JordanOneOf branches ->
          inferDiscriminator (schemaDefs wire) branches
            `shouldBe` Just
              ( DiscriminatorInfo
                  "type"
                  [ ("ping", "Jordan.SchemaSpec.PingMsg"),
                    ("pong", "Jordan.SchemaSpec.PongMsg"),
                    ("reset", "Jordan.SchemaSpec.ResetMsg")
                  ]
              )
        other -> expectationFailure ("Expected JordanOneOf, got: " <> show other)

    it "does not infer discriminator for non-tagged unions" $ do
      let s = fromJSONSchema (Proxy @(Either PingMsg Category))
      case schemaRoot s of
        JordanOneOf branches -> inferDiscriminator (schemaDefs s) branches `shouldBe` Nothing
        other -> expectationFailure ("Expected JordanOneOf, got: " <> show other)

    it "detects self-recursive and mutually recursive definitions via SCCs" $ do
      let catS = fromJSONSchema (Proxy @Category)
      recursiveDefNames (schemaDefs catS) `shouldBe` Set.singleton "Jordan.SchemaSpec.Category"

      let mutS = fromJSONSchema (Proxy @MutualA)
      recursiveDefNames (schemaDefs mutS)
        `shouldBe` Set.fromList ["Jordan.SchemaSpec.MutualA", "Jordan.SchemaSpec.MutualB"]

  describe "checkSchemaParity" $ do
    it "succeeds on standard instances, WithOptions, AsVariant/AsUnion, Ratio, JSONValue, and recursive types" $ do
      checkSchemaParity (Proxy @Int) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Int8) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Int16) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Int32) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Int64) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Word) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Word8) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Word16) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Word32) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Word64) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Float) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Double) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @UUID) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @UTCTime) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @(Set Int)) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @(NonEmpty Text)) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @(Maybe Int)) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @(Either Int Text)) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @(Map.Map Text Int)) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @(IntMap Bool)) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @(Ratio Int)) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @JSONValue) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @SnakeRecord) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @KeepNullRecord) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Color) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @Category) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @MutualA) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @PingMsg) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @ControlMsg) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @WireMsg) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @DescribedRec) `shouldSatisfy` isRight
      checkSchemaParity (Proxy @PositiveInt) `shouldSatisfy` isRight

    it "respects strictParityOptions on OmitNothingFields records" $ do
      checkSchemaParityWith defaultParityOptions (Proxy @SnakeRecord) `shouldSatisfy` isRight
      checkSchemaParityWith strictParityOptions (Proxy @SnakeRecord) `shouldSatisfy` isLeft
      checkSchemaParityWith strictParityOptions (Proxy @KeepNullRecord) `shouldSatisfy` isRight

    it "reports missing fields, type mismatches, required mismatches, format mismatches, and reverse-null mismatches" $ do
      case checkSchemaParity (Proxy @MissingToFieldRec) of
        Left [SchemaDiff _ (MissingToField "b")] -> pure ()
        other -> expectationFailure ("Unexpected result: " <> show other)

      case checkSchemaParity (Proxy @MissingFromFieldRec) of
        Left [SchemaDiff _ (MissingFromField "b")] -> pure ()
        other -> expectationFailure ("Unexpected result: " <> show other)

      case checkSchemaParity (Proxy @TypeMismatchRec) of
        Left [SchemaDiff [StepField "x"] (KindMismatch JordanInt JordanString)] -> pure ()
        other -> expectationFailure ("Unexpected result: " <> show other)

      case checkSchemaParity (Proxy @RequiredMismatchRec) of
        Left diffs ->
          any (\d -> case diffKind d of FieldRequiredMismatch "x" False True -> True; _ -> False) diffs
            `shouldBe` True
        other -> expectationFailure ("Unexpected result: " <> show other)

      case checkSchemaParity (Proxy @FormatMismatchRec) of
        Left [SchemaDiff [] (FormatMismatch (Just "uuid") (Just "date-time"))] -> pure ()
        other -> expectationFailure ("Unexpected result: " <> show other)

      checkSchemaParity (Proxy @ReverseNullMismatch) `shouldSatisfy` isLeft

    it "detects deeper mismatches when a recursive ref meets different inline nodes" $ do
      let recArr = JordanSchema (Just "Rec") (JordanArray (JordanRef "Rec") Nothing False) (Map.singleton "Rec" (JordanArray (JordanRef "Rec") Nothing False))
          finArr = JordanSchema Nothing (JordanArray (JordanArray JordanString Nothing False) Nothing False) Map.empty
      checkSchemas recArr finArr `shouldSatisfy` isLeft
      checkSchemas finArr recArr `shouldSatisfy` isLeft

    it "compares definitions when both roots are self-referential JordanRef nodes" $ do
      let s1 = JordanSchema (Just "A") (JordanRef "A") (Map.singleton "A" JordanString)
          s2 = JordanSchema (Just "A") (JordanRef "A") (Map.singleton "A" JordanInt)
      checkSchemas s1 s2 `shouldSatisfy` isLeft

    it "matches union branches order-independently under optional-null asymmetry" $ do
      let optNullObj =
            JordanObject
              (Map.singleton "x" (SchemaField (JordanOneOf [JordanString, JordanNull]) False Nothing))
          optNonNullObj =
            JordanObject
              (Map.singleton "x" (SchemaField JordanString False Nothing))
          fromU = JordanSchema Nothing (JordanOneOf [optNullObj, optNonNullObj]) Map.empty
          toU1 = JordanSchema Nothing (JordanOneOf [optNullObj, optNonNullObj]) Map.empty
          toU2 = JordanSchema Nothing (JordanOneOf [optNonNullObj, optNullObj]) Map.empty
      checkSchemas fromU toU1 `shouldSatisfy` isRight
      checkSchemas fromU toU2 `shouldSatisfy` isRight

  describe "QuickCheck properties" $ do
    it "checkSchemas is reflexive on arbitrary schemas" $
      property $
        forAll (genTypeDef 3) $ \td ->
          let s = JordanSchema Nothing td Map.empty
           in checkSchemas s s == Right s

    it "checkSchemas is invariant under JordanOneOf branch reversal" $
      property $
        forAll (listOf1 (genTypeDef 2)) $ \branches ->
          let s1 = JordanSchema Nothing (JordanOneOf branches) Map.empty
              s2 = JordanSchema Nothing (JordanOneOf (reverse branches)) Map.empty
           in isRight (checkSchemas s1 s2)

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight (Left _) = False

isLeft :: Either a b -> Bool
isLeft = not . isRight
