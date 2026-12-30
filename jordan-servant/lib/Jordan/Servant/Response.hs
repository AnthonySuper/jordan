{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}

-- | Helpers for rendering responses via Jordan.
module Jordan.Servant.Response where

import qualified Data.ByteString.Lazy as LBS
import Data.Kind (Type)
import Data.Proxy
import GHC.Generics
import Jordan
import Jordan.Servant.Query.Parse (parseDeepQuery)
import Jordan.Servant.Query.Render (renderDeepQuery)
import Servant.API
import Servant.API.ContentTypes
import Servant.API.Modifiers
#if MIN_VERSION_servant(0,20,2)
import Servant.API.QueryString (FromDeepQuery (..), ToDeepQuery (..))
#endif
#if MIN_VERSION_servant(0,20,3)
import Data.SOP (I (..), NP (..))
import Servant.API.MultiVerb (AsConstructor (..), Respond, RespondAs)
#endif

-- | Wrapper to perform JSON serialization via Jordan.
--
-- Types used with this wrapper should have isomorphic 'Jordan.ToJSON' and 'Jordan.FromJSON' instances.
-- A utility is provided to check this.
newtype ViaJordan a = ViaJordan {getViaJordan :: a}
  deriving (Show, Read, Eq, Ord, Generic)

instance FromJSON a => FromJSON (ViaJordan a) where
  fromJSON = ViaJordan <$> fromJSON

instance ToJSON a => ToJSON (ViaJordan a) where
  toJSON = contramap getViaJordan toJSON

instance (HasStatus a) => HasStatus (ViaJordan a) where
  type StatusOf (ViaJordan a) = StatusOf a

-- | Overlapping instance: sidestep Aeson, use Jordan.
instance {-# OVERLAPPING #-} (ToJSON a) => MimeRender JSON (ViaJordan a) where
  mimeRender Proxy = toJSONViaBuilder . getViaJordan

-- | Overlapping instance: sidestep Aeson, parse via Jordan's fast parser ('parseFast').
instance {-# OVERLAPPING #-} (FromJSON a) => MimeUnrender JSON (ViaJordan a) where
  mimeUnrender Proxy = fmap ViaJordan . parseFast . LBS.toStrict
  mimeUnrenderWithType Proxy _ = fmap ViaJordan . parseFast . LBS.toStrict

#if MIN_VERSION_servant(0,20,2)
-- | Parse a Servant 'Servant.API.QueryString.DeepQuery' via Jordan's 'FromJSON'.
instance (FromJSON a) => FromDeepQuery (ViaJordan a) where
  fromDeepQuery = fmap ViaJordan . parseDeepQuery

-- | Render a Servant 'Servant.API.QueryString.DeepQuery' via Jordan's 'ToJSON'.
instance (ToJSON a) => ToDeepQuery (ViaJordan a) where
  toDeepQuery = renderDeepQuery . getViaJordan
#endif

#if MIN_VERSION_servant(0,20,3)
-- | Allow 'Servant.API.MultiVerb.MultiVerb' response ADTs derived with
-- 'Servant.API.MultiVerb.GenericAsUnion' to hold bare @a@ values even when the
-- route specifies @Respond code desc (ViaJordan a)@.
instance {-# OVERLAPPING #-} AsConstructor '[a] (Respond code description (ViaJordan a)) where
  toConstructor (ViaJordan x) = I x :* Nil
  fromConstructor (I x :* Nil) = ViaJordan x

-- | Allow 'Servant.API.MultiVerb.MultiVerb' response ADTs derived with
-- 'Servant.API.MultiVerb.GenericAsUnion' to hold bare @a@ values even when the
-- route specifies @RespondAs ct code desc (ViaJordan a)@.
instance {-# OVERLAPPING #-} AsConstructor '[a] (RespondAs (ct :: Type) code description (ViaJordan a)) where
  toConstructor (ViaJordan x) = I x :* Nil
  fromConstructor (I x :* Nil) = ViaJordan x
#endif
