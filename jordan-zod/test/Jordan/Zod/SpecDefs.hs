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

import Data.Int (Int32, Int64)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import GHC.Generics (Generic)
import Jordan

data Profile = Profile
  { profId :: UUID,
    profCreatedAt :: UTCTime,
    profScore :: Int32,
    profBig :: Int64,
    profTags :: Set Text,
    profAliases :: NonEmpty Text,
    profNickname :: Maybe Text,
    profMeta :: Map Text Double
  }
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "prof") SnakeCase), OmitNothingFields] Profile)
  instance
    FromJSON Profile

deriving via
  (WithOptions '[FieldLabelModifier (ComposeModifier (DropPrefix "prof") SnakeCase), OmitNothingFields] Profile)
  instance
    ToJSON Profile

data Status
  = StatusPending
  | StatusInProgress
  | StatusDone
  deriving stock (Show, Eq, Generic)

deriving via
  (WithOptions '[ConstructorTagModifier (ComposeModifier (DropPrefix "Status") SnakeCase)] Status)
  instance
    FromJSON Status

deriving via
  (WithOptions '[ConstructorTagModifier (ComposeModifier (DropPrefix "Status") SnakeCase)] Status)
  instance
    ToJSON Status

-- Self-recursive object (matches Zod v4 recursive objects doc example)
data Category = Category
  { name :: Text,
    subcategories :: [Category]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- Mutually recursive objects (User <-> Post)
data User = User
  { email :: Text,
    posts :: [Post]
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data Post = Post
  { title :: Text,
    author :: User
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- Discriminated unions (AsVariant / AsUnion + nested AsUnion)
data Ping = Ping {pingId :: Int}
  deriving stock (Show, Eq, Generic)

instance Discriminated Ping where
  type Discriminant Ping = "ping"

deriving via AsVariant Ping instance FromJSON Ping
deriving via AsVariant Ping instance ToJSON Ping
deriving via AsVariant Ping instance HasDiscriminants Ping

data Pong = Pong {pongId :: Int, pongLatency :: Double}
  deriving stock (Show, Eq, Generic)

instance Discriminated Pong where
  type Discriminant Pong = "pong"

deriving via AsVariant Pong instance FromJSON Pong
deriving via AsVariant Pong instance ToJSON Pong
deriving via AsVariant Pong instance HasDiscriminants Pong

data Bye = Bye
  deriving stock (Show, Eq, Generic)

instance Discriminated Bye where
  type Discriminant Bye = "bye"

deriving via AsVariant Bye instance FromJSON Bye
deriving via AsVariant Bye instance ToJSON Bye
deriving via AsVariant Bye instance HasDiscriminants Bye

data Heartbeat
  = HPing Ping
  | HPong Pong
  deriving stock (Show, Eq, Generic)

deriving via AsUnion Heartbeat instance FromJSON Heartbeat
deriving via AsUnion Heartbeat instance ToJSON Heartbeat
deriving via AsUnion Heartbeat instance HasDiscriminants Heartbeat

data ProtocolMsg
  = PHeartbeat Heartbeat
  | PBye Bye
  deriving stock (Show, Eq, Generic)

deriving via AsUnion ProtocolMsg instance FromJSON ProtocolMsg
deriving via AsUnion ProtocolMsg instance ToJSON ProtocolMsg
deriving via AsUnion ProtocolMsg instance HasDiscriminants ProtocolMsg

-- Described fields & non-identifier keys
data DescribedEvent = DescribedEvent
  { deEventId :: UUID,
    deLabel :: Maybe Text
  }
  deriving stock (Show, Eq)

instance FromJSON DescribedEvent where
  fromJSON =
    nameParser "DescribedEvent" $
      parseObject $
        DescribedEvent
          <$> parseDescribeFieldWith "event-id" "Event identifier" fromJSON
          <*> parseDescribeFieldWithDefault "note" "Optional note" (Just <$> fromJSON) Nothing

instance ToJSON DescribedEvent where
  toJSON =
    nameSerializer "DescribedEvent" $
      serializeObject $
        divide
          (\(DescribedEvent i n) -> (i, n))
          (serializeDescribeFieldWith "event-id" "Event identifier" toJSON)
          (serializeJust "note" toJSON)

-- Mismatched FromJSON/ToJSON for bidirectional failure test
data BrokenRec = BrokenRec Int Text

instance FromJSON BrokenRec where
  fromJSON = parseObject $ BrokenRec <$> parseField "a" <*> parseField "b"

instance ToJSON BrokenRec where
  toJSON = serializeObject $ contramap (\(BrokenRec a _) -> a) (serializeField "a")

data BrokenRec2 = BrokenRec2 Bool Double

instance FromJSON BrokenRec2 where
  fromJSON = parseObject $ BrokenRec2 <$> parseField "x" <*> parseField "y"

instance ToJSON BrokenRec2 where
  toJSON = serializeObject $ contramap (\(BrokenRec2 x _) -> x) (serializeField "x")

-- Named primitive newtypes for branding and shared-definition bundle tests
newtype PlayerId = PlayerId UUID
  deriving stock (Show, Eq)

instance FromJSON PlayerId where
  fromJSON = nameParser "PlayerId" (PlayerId <$> fromJSON)

instance ToJSON PlayerId where
  toJSON = nameSerializer "PlayerId" (contramap (\(PlayerId u) -> u) toJSON)

newtype Score = Score Int
  deriving stock (Show, Eq)

instance FromJSON Score where
  fromJSON = nameParser "Score" (Score <$> fromJSON)

instance ToJSON Score where
  toJSON = nameSerializer "Score" (contramap (\(Score n) -> n) toJSON)

newtype IsReady = IsReady Bool
  deriving stock (Show, Eq)

instance FromJSON IsReady where
  fromJSON = nameParser "IsReady" (IsReady <$> fromJSON)

instance ToJSON IsReady where
  toJSON = nameSerializer "IsReady" (contramap (\(IsReady b) -> b) toJSON)

data PlayerLobby = PlayerLobby
  { lobbyHost :: PlayerId,
    lobbyStatus :: Status
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)

data MatchResult = MatchResult
  { matchWinner :: PlayerId,
    matchScore :: Score,
    matchStatus :: Status,
    matchReady :: IsReady
  }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (FromJSON, ToJSON)
