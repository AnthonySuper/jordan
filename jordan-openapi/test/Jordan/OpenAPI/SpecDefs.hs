{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
module Jordan.OpenAPI.SpecDefs
    where

import qualified Data.Map as Map
import qualified Data.Text as T
import GHC.Generics (Generic)
import Jordan

data Person
  = Person
  { firstName :: T.Text
  , lastName :: T.Text
  , age :: Int
  } deriving (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Managership
  = Managership
  { manager :: Person
  , underlings :: [Managership]
  , feelings :: Map.Map T.Text T.Text
  }
  deriving (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Rank
  = RankNested { top :: T.Text, nest :: Rank }
  | RankSplit { left :: Rank, right :: Rank }
  | RankBottom { label :: T.Text }
  deriving (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

data FileEntry
  = FileEntry
  { name :: T.Text
  , contents :: Either File Directory
  }
  deriving (Show, Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON)

newtype File = File { getFile :: T.Text }
  deriving (Show, Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON)

newtype Directory = Directory { getEntries :: [FileEntry] }
  deriving (Show, Eq, Ord, Generic)
  deriving anyclass (ToJSON, FromJSON)

data Hello = MkHello
  { helloName :: T.Text
  , helloVolume :: Int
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
  { shoutWords :: [T.Text]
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
  | HandBeta T.Text
  deriving stock (Show, Eq)

instance FromJSON HandTagged where
  fromJSON =
    nameParser "HandTagged.Alpha"
      ( parseObject $
          parseFieldWith @_ @() "kind" (parseTextConstant "alpha")
            *> (HandAlpha <$> parseField "value")
      )
      <> nameParser "HandTagged.Beta"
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
  | InlineB T.Text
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
