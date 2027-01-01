{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Discriminated unions in JSON: every message is an object with a
-- @"type"@ field naming it, like TypeScript's discriminated unions.
--
-- Each message type declares its own tag with a 'Discriminated' instance
-- and derives its JSON instances via 'AsVariant' (using @StandaloneDeriving@
-- and @DerivingVia@, just like 'Jordan.Generic.Options.WithOptions'):
--
-- > data PingedMessage = MkPingedMessage {mapId :: MapId, at :: BoardPoint}
-- >   deriving stock (Generic)
-- >
-- > instance Discriminated PingedMessage where
-- >   type Discriminant PingedMessage = "pinged"
-- >
-- > deriving via AsVariant PingedMessage instance ToJSON PingedMessage
-- > deriving via AsVariant PingedMessage instance FromJSON PingedMessage
-- > deriving via AsVariant PingedMessage instance HasDiscriminants PingedMessage
--
-- Sums of messages derive theirs via 'AsUnion', which adds no tag of its own:
-- a value encodes as the message inside it does, and decoding selects the
-- matching arm using Jordan's candidate-pruning @('<>')@. Unions can contain
-- other unions without adding nesting on the wire.
module Jordan.Discriminated
  ( Discriminated (..),
    discriminant,
    HasDiscriminants (..),
    AsVariant (..),
    AsUnion (..),
  )
where

import Data.Functor.Contravariant (contramap)
import Data.Functor.Contravariant.Divisible (divide)
import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Typeable (Typeable, typeRep)
import GHC.Generics
import GHC.TypeLits
import Jordan.FromJSON.Class
import Jordan.Generic.Options (fullyQualifyName)
import Jordan.ToJSON.Class

-- | A message with a fixed wire tag, decoupled from its Haskell type name.
class (KnownSymbol (Discriminant a)) => Discriminated a where
  type Discriminant a :: Symbol

-- | The tag of a discriminated message type.
discriminant :: forall a proxy. (Discriminated a) => proxy a -> Text
discriminant _ = T.pack (symbolVal (Proxy @(Discriminant a)))

-- | The tags a type decodes from: one for a message, every tag inside it for
-- a union. Takes 'Proxy' rather than a polymorphic @proxy@ so @DerivingVia@
-- can coerce it.
class HasDiscriminants a where
  discriminants :: Proxy a -> [Text]

-- | JSON for a message: its record fields plus @"type"@ set to its 'Discriminant'.
--
-- The type must have a single constructor whose fields are all named (or no
-- fields at all, which encodes as just @{"type": "<tag>"}@). Decoding rejects
-- objects with any other tag.
newtype AsVariant a = MkAsVariant a

class GVariantFromJSON f where
  gVariantFromJSON :: (JSONObjectParser p) => FromJSONOptions -> p (f x)

instance (GFromJSONObject fields) => GVariantFromJSON (D1 d (C1 c fields)) where
  gVariantFromJSON opts = M1 . M1 <$> gFromJSONObject opts
  {-# INLINE gVariantFromJSON #-}

class GVariantToJSON f where
  gVariantToJSON :: (JSONObjectSerializer s) => ToJSONOptions -> s (f x)

instance (GToJSONObject fields) => GVariantToJSON (D1 d (C1 c fields)) where
  gVariantToJSON opts = contramap (\(M1 (M1 x)) -> x) (gToJSONObject opts)
  {-# INLINE gVariantToJSON #-}

instance
  ( Discriminated a,
    Generic a,
    Typeable a,
    CheckVariant a (Rep a),
    GVariantFromJSON (Rep a)
  ) =>
  FromJSON (AsVariant a)
  where
  fromJSON =
    nameParser schemaName $
      parseObject $
        parseFieldWith @_ @() "type" (parseTextConstant tag)
          *> (MkAsVariant . to <$> gVariantFromJSON defaultOptions {fromJSONBaseName = bn})
    where
      tag = discriminant (Proxy @a)
      schemaName = fullyQualifyName (typeRep (Proxy @a))
      bn = T.unpack schemaName

instance
  ( Discriminated a,
    Generic a,
    Typeable a,
    CheckVariant a (Rep a),
    GVariantToJSON (Rep a)
  ) =>
  ToJSON (AsVariant a)
  where
  toJSON =
    nameSerializer schemaName $
      serializeObject $
        divide
          (\(MkAsVariant a) -> ((), from a))
          (serializeFieldWith "type" (serializeTextConstant tag))
          (gVariantToJSON defaultToJSONOptions {toJSONBaseName = bn})
    where
      tag = discriminant (Proxy @a)
      schemaName = fullyQualifyName (typeRep (Proxy @a))
      bn = T.unpack schemaName

instance (Discriminated a) => HasDiscriminants (AsVariant a) where
  discriminants _ = [discriminant (Proxy @a)]

type family CheckVariant (a :: Type) (rep :: Type -> Type) :: Constraint where
  CheckVariant a (D1 _ (C1 _ fields)) = CheckFields a fields
  CheckVariant a _ =
    TypeError
      ( 'ShowType a
          ':<>: 'Text " needs exactly one constructor to derive via AsVariant."
          ':$$: 'Text "For a sum of messages, use AsUnion."
      )

type family CheckFields (a :: Type) (fields :: Type -> Type) :: Constraint where
  CheckFields _ U1 = ()
  CheckFields a (f :*: g) = (CheckFields a f, CheckFields a g)
  CheckFields _ (S1 ('MetaSel ('Just _) _ _ _) _) = ()
  CheckFields a (S1 ('MetaSel 'Nothing _ _ _) _) =
    TypeError
      ( 'ShowType a
          ':<>: 'Text " has unnamed fields; AsVariant needs a record."
      )

-- | JSON for a sum of messages. Every constructor must hold exactly one value
-- with 'HasDiscriminants' (a message or another union).
--
-- Encodes as the value inside without extra nesting. Decodes via @('<>')@ over
-- the arms, which gives single-pass constant-tag dispatch under 'parseFast'.
newtype AsUnion a = MkAsUnion a

type family CheckUnion (a :: Type) (rep :: Type -> Type) :: Constraint where
  CheckUnion a (D1 _ f) = CheckUnionArms a f
  CheckUnion a _ =
    TypeError
      ( 'ShowType a
          ':<>: 'Text " must be a datatype to derive via AsUnion."
      )

type family CheckUnionArms (a :: Type) (rep :: Type -> Type) :: Constraint where
  CheckUnionArms a (f :+: g) = (CheckUnionArms a f, CheckUnionArms a g)
  CheckUnionArms _ (C1 _ (S1 _ (K1 _ _))) = ()
  CheckUnionArms a (C1 _ U1) =
    TypeError
      ( 'ShowType a
          ':<>: 'Text ": every constructor of an AsUnion type must hold exactly one message, not none."
      )
  CheckUnionArms a (C1 _ (_ :*: _)) =
    TypeError
      ( 'ShowType a
          ':<>: 'Text ": every constructor of an AsUnion type must hold exactly one message, not several."
      )
  CheckUnionArms a V1 =
    TypeError
      ( 'ShowType a
          ':<>: 'Text " has no constructors; AsUnion needs at least one constructor."
      )

class GUnionFromJSON f where
  gUnionFromJSON :: (JSONParser p) => p (f x)

instance (GUnionFromJSON f) => GUnionFromJSON (D1 m f) where
  gUnionFromJSON = M1 <$> gUnionFromJSON
  {-# INLINE gUnionFromJSON #-}

instance (GUnionFromJSON f, GUnionFromJSON g) => GUnionFromJSON (f :+: g) where
  gUnionFromJSON = (L1 <$> gUnionFromJSON) <> (R1 <$> gUnionFromJSON)
  {-# INLINE gUnionFromJSON #-}

instance (FromJSON a, HasDiscriminants a) => GUnionFromJSON (C1 m (S1 s (K1 i a))) where
  gUnionFromJSON = M1 . M1 . K1 <$> fromJSON
  {-# INLINE gUnionFromJSON #-}

class GUnionToJSON f where
  gUnionToJSON :: (JSONSerializer s) => s (f x)

instance (GUnionToJSON f) => GUnionToJSON (D1 m f) where
  gUnionToJSON = contramap (\(M1 x) -> x) gUnionToJSON
  {-# INLINE gUnionToJSON #-}

instance (GUnionToJSON f, GUnionToJSON g) => GUnionToJSON (f :+: g) where
  gUnionToJSON = select sumToEither gUnionToJSON gUnionToJSON
  {-# INLINE gUnionToJSON #-}

instance (ToJSON a, HasDiscriminants a) => GUnionToJSON (C1 m (S1 s (K1 i a))) where
  gUnionToJSON = contramap (\(M1 (M1 (K1 a))) -> a) toJSON
  {-# INLINE gUnionToJSON #-}

class GUnionDiscriminants (f :: Type -> Type) where
  gUnionDiscriminants :: Proxy f -> [Text]

instance (GUnionDiscriminants f) => GUnionDiscriminants (D1 m f) where
  gUnionDiscriminants _ = gUnionDiscriminants (Proxy @f)

instance (GUnionDiscriminants f, GUnionDiscriminants g) => GUnionDiscriminants (f :+: g) where
  gUnionDiscriminants _ =
    gUnionDiscriminants (Proxy @f) <> gUnionDiscriminants (Proxy @g)

instance (HasDiscriminants a) => GUnionDiscriminants (C1 m (S1 s (K1 i a))) where
  gUnionDiscriminants _ = discriminants (Proxy @a)

instance
  ( Generic a,
    Typeable a,
    CheckUnion a (Rep a),
    GUnionFromJSON (Rep a)
  ) =>
  FromJSON (AsUnion a)
  where
  fromJSON =
    nameParser schemaName (MkAsUnion . to <$> gUnionFromJSON)
    where
      schemaName = fullyQualifyName (typeRep (Proxy @a))

instance
  ( Generic a,
    Typeable a,
    CheckUnion a (Rep a),
    GUnionToJSON (Rep a)
  ) =>
  ToJSON (AsUnion a)
  where
  toJSON =
    nameSerializer schemaName (contramap (\(MkAsUnion a) -> from a) gUnionToJSON)
    where
      schemaName = fullyQualifyName (typeRep (Proxy @a))

instance
  ( CheckUnion a (Rep a),
    GUnionDiscriminants (Rep a)
  ) =>
  HasDiscriminants (AsUnion a)
  where
  discriminants _ = gUnionDiscriminants (Proxy @(Rep a))
