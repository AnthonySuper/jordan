{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

module Jordan.Zod.SpecDefs where

import Data.Functor.Contravariant (contramap)
import Data.Functor.Contravariant.Divisible (divide)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Jordan
import Jordan.ToJSON.Class (serializeItem)

data Person = Person
  { firstName :: Text,
    lastName :: Text,
    age :: Int
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data SnakeUser = SnakeUser
  { suFirstName :: Text,
    suLastName :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "su") SnakeCase), OmitNothingFields] SnakeUser)
  instance
    FromJSON SnakeUser

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "su") SnakeCase), OmitNothingFields] SnakeUser)
  instance
    ToJSON SnakeUser

data KeepNullUser = KeepNullUser
  { knName :: Text,
    knBio :: Maybe Text
  }
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "kn") SnakeCase), KeepNothingFields] KeepNullUser)
  instance
    FromJSON KeepNullUser

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "kn") SnakeCase), KeepNothingFields] KeepNullUser)
  instance
    ToJSON KeepNullUser

data SnakeEnum
  = FirstOption
  | SecondOption
  | ThirdOption
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[ConstructorTagModifier SnakeCase] SnakeEnum)
  instance
    FromJSON SnakeEnum

deriving via
  (WithOptions '[ConstructorTagModifier SnakeCase] SnakeEnum)
  instance
    ToJSON SnakeEnum

data Managership = Managership
  { manager :: Person,
    underlings :: [Managership],
    feelings :: Map.Map Text Text
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Rank
  = RankNested {top :: Text, nest :: Rank}
  | RankSplit {left :: Rank, right :: Rank}
  | RankBottom {label :: Text}
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

data FileEntry = FileEntry
  { entryName :: Text,
    contents :: Either File Directory
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

newtype File = File {getFile :: Text}
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

newtype Directory = Directory {getEntries :: [FileEntry]}
  deriving stock (Show, Eq, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Pure non-object recursive type (cannot use object getters, must use z.lazy).
newtype RecList = RecList [RecList]
  deriving stock (Show, Eq, Generic)

instance FromJSON RecList where
  fromJSON = nameParser "Jordan.Zod.SpecDefs.RecList" (RecList <$> parseArray)

instance ToJSON RecList where
  toJSON = nameSerializer "Jordan.Zod.SpecDefs.RecList" (contramap (\(RecList xs) -> xs) serializeArray)

data Hello = MkHello
  { helloName :: Text,
    helloVolume :: Int
  }
  deriving stock (Show, Eq, Generic)

instance Discriminated Hello where
  type Discriminant Hello = "hello"

deriving via AsVariant Hello instance ToJSON Hello
deriving via AsVariant Hello instance FromJSON Hello
deriving via AsVariant Hello instance HasDiscriminants Hello

data Bye = MkBye
  deriving stock (Show, Eq, Generic)

instance Discriminated Bye where
  type Discriminant Bye = "bye"

deriving via AsVariant Bye instance ToJSON Bye
deriving via AsVariant Bye instance FromJSON Bye
deriving via AsVariant Bye instance HasDiscriminants Bye

data Shout = MkShout
  { shoutWords :: [Text]
  }
  deriving stock (Show, Eq, Generic)

instance Discriminated Shout where
  type Discriminant Shout = "shout"

deriving via AsVariant Shout instance ToJSON Shout
deriving via AsVariant Shout instance FromJSON Shout
deriving via AsVariant Shout instance HasDiscriminants Shout

data Greeting
  = GHello Hello
  | GBye Bye
  deriving stock (Show, Eq, Generic)

deriving via AsUnion Greeting instance ToJSON Greeting
deriving via AsUnion Greeting instance FromJSON Greeting
deriving via AsUnion Greeting instance HasDiscriminants Greeting

data Chat
  = CGreeting Greeting
  | CShout Shout
  deriving stock (Show, Eq, Generic)

deriving via AsUnion Chat instance ToJSON Chat
deriving via AsUnion Chat instance FromJSON Chat
deriving via AsUnion Chat instance HasDiscriminants Chat

data HandTagged
  = HandAlpha Int
  | HandBeta Text
  deriving stock (Show, Eq)

instance FromJSON HandTagged where
  fromJSON =
    nameParser
      "HandTagged.Alpha"
      ( parseObject $
          parseFieldWith @_ @() "kind" (parseTextConstant "alpha")
            *> (HandAlpha <$> parseField "value")
      )
      <> nameParser
        "HandTagged.Beta"
        ( parseObject $
            parseFieldWith @_ @() "kind" (parseTextConstant "beta")
              *> (HandBeta <$> parseField "label")
        )

instance ToJSON HandTagged where
  toJSON =
    select
      (\x -> case x of HandAlpha n -> Left n; HandBeta s -> Right s)
      ( nameSerializer "HandTagged.Alpha" $
          serializeObject $
            divide
              (\n -> ((), n))
              (serializeFieldWith "kind" (serializeTextConstant "alpha"))
              (serializeField "value")
      )
      ( nameSerializer "HandTagged.Beta" $
          serializeObject $
            divide
              (\s -> ((), s))
              (serializeFieldWith "kind" (serializeTextConstant "beta"))
              (serializeField "label")
      )

data InlineTagged
  = InlineA Int
  | InlineB Text
  deriving stock (Show, Eq)

instance FromJSON InlineTagged where
  fromJSON =
    parseObject
      ( parseFieldWith @_ @() "type" (parseTextConstant "a")
          *> (InlineA <$> parseField "n")
      )
      <> parseObject
        ( parseFieldWith @_ @() "type" (parseTextConstant "b")
            *> (InlineB <$> parseField "s")
        )

-- | Validated newtype: FromJSON uses validateJSON, ToJSON serializes plain Text.
newtype NonEmptyName = NonEmptyName Text
  deriving stock (Show, Eq)

instance FromJSON NonEmptyName where
  fromJSON = validateJSON (check <$> parseText)
    where
      check t
        | T.null t = Left "empty name"
        | otherwise = Right (NonEmptyName t)

instance ToJSON NonEmptyName where
  toJSON = contramap (\(NonEmptyName t) -> t) serializeText

-- | Intentionally mismatched types for parity tests.

data MissingFieldMismatch = MissingFieldMismatch Text Int
  deriving stock (Show, Eq)

instance FromJSON MissingFieldMismatch where
  fromJSON =
    parseObject $
      MissingFieldMismatch <$> parseField "a" <*> parseField "b"

instance ToJSON MissingFieldMismatch where
  toJSON =
    serializeObject $
      contramap (\(MissingFieldMismatch a _) -> a) (serializeField "a")

data ExtraFieldMismatch = ExtraFieldMismatch Text Int
  deriving stock (Show, Eq)

instance FromJSON ExtraFieldMismatch where
  fromJSON =
    parseObject $
      ExtraFieldMismatch <$> parseField "a" <*> pure 0

instance ToJSON ExtraFieldMismatch where
  toJSON =
    serializeObject $
      divide (\(ExtraFieldMismatch a b) -> (a, b)) (serializeField "a") (serializeField "b")

data FieldTypeMismatch = FieldTypeMismatch Int
  deriving stock (Show, Eq)

instance FromJSON FieldTypeMismatch where
  fromJSON = parseObject $ FieldTypeMismatch <$> parseField "count"

instance ToJSON FieldTypeMismatch where
  toJSON =
    serializeObject $
      contramap (\(FieldTypeMismatch n) -> T.pack (show n)) (serializeField "count")

data OptionalityMismatch = OptionalityMismatch (Maybe Text)
  deriving stock (Show, Eq)

instance FromJSON OptionalityMismatch where
  fromJSON = parseObject $ OptionalityMismatch <$> parseFieldWithDefault "note" (Just <$> parseText) Nothing

instance ToJSON OptionalityMismatch where
  toJSON = serializeObject $ contramap (\(OptionalityMismatch m) -> m) (serializeField "note")

-- | Dangerous asymmetry: ToJSON emits null on an optional field that FromJSON rejects null for.
data ReverseNullMismatch = ReverseNullMismatch (Maybe Text)
  deriving stock (Show, Eq)

instance FromJSON ReverseNullMismatch where
  fromJSON = parseObject $ ReverseNullMismatch <$> parseFieldWithDefault "note" (Just <$> parseText) Nothing

instance ToJSON ReverseNullMismatch where
  toJSON =
    serializeObject $
      contramap (\(ReverseNullMismatch m) -> Just m) (serializeJust "note" toJSON)

data EnumMismatch = EnumA | EnumB
  deriving stock (Show, Eq)

instance FromJSON EnumMismatch where
  fromJSON = (EnumA <$ parseTextConstant "a") <> (EnumB <$ parseTextConstant "b")

instance ToJSON EnumMismatch where
  toJSON =
    select
      (\x -> case x of EnumA -> Left (); EnumB -> Right ())
      (serializeTextConstant "a")
      (serializeTextConstant "c")

data TupleLenMismatch = TupleLenMismatch Int Text
  deriving stock (Show, Eq)

instance FromJSON TupleLenMismatch where
  fromJSON = parseTuple $ TupleLenMismatch <$> consumeItem <*> consumeItem

instance ToJSON TupleLenMismatch where
  toJSON = serializeTuple $ contramap (\(TupleLenMismatch n _) -> n) serializeItem

data FormatMismatchType = FormatMismatchType Text
  deriving stock (Show, Eq)

instance FromJSON FormatMismatchType where
  fromJSON = addFormat "uuid" (FormatMismatchType <$> parseText)

instance ToJSON FormatMismatchType where
  toJSON = contramap (\(FormatMismatchType t) -> t) serializeText

data ArrayConstraintMismatchType = ArrayConstraintMismatchType [Int]
  deriving stock (Show, Eq)

instance FromJSON ArrayConstraintMismatchType where
  fromJSON = addMinItems 1 (ArrayConstraintMismatchType <$> parseArray)

instance ToJSON ArrayConstraintMismatchType where
  toJSON = contramap (\(ArrayConstraintMismatchType xs) -> xs) serializeArray
