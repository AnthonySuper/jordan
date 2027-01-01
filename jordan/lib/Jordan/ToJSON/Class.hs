{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Jordan.ToJSON.Class where

import Data.Foldable (fold)
import Data.Functor.Const (Const (..))
import Data.Functor.Contravariant
import Data.Functor.Contravariant.Divisible
import Data.Functor.Identity (Identity (..))
import qualified Data.Int as I
import qualified Data.IntMap.Strict as IntMap
import Data.Kind (Type)
import Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Monoid as Monoid
import qualified Data.Ratio as Ratio
import Data.Scientific
import qualified Data.Scientific as Sci
import qualified Data.Semigroup as Semi
import qualified Data.Set as Set
import Data.Text (Text, pack)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Builder.Int as TBi
import Data.Time.Calendar (toGregorian)
import Data.Time.Clock (UTCTime (..), diffTimeToPicoseconds)
import Data.Typeable (Proxy (..), TypeRep, Typeable, splitTyConApp, tyConModule, tyConName, typeRep, typeRepTyCon)
import Data.UUID.Types (UUID)
import qualified Data.UUID.Types as UUID
import Data.Void (Void, absurd)
import qualified Data.Word as W
import GHC.Generics
import GHC.TypeLits (KnownSymbol, symbolVal)
import Jordan.Generic.Options

-- | Basically just 'Data.Functor.Contravariant.Divisible.Decidable' but without
-- a superclass constraint that we cannot implement for JSON.
--
-- More specifically, we can quite easily serialize some object into either a string or a number
-- as a top-level JSON value, but we cannot serialize both a string and a number as a top level key.
-- This means that we cannot implement 'Data.Functor.Contravariant.Divisible', but we can implement
-- all the operations from 'Data.Functor.Contravariant.Divisible.Decidable'.
--
-- This class lets us decide without being able to divide, which is fun to say.
class (Contravariant f) => Selectable f where
  -- | Give up trying to decide.
  giveUp :: (arg -> Void) -> f arg

  -- | Pick one thing, or another, as long as you can serialize both options.
  select :: (arg -> Either lhs rhs) -> f lhs -> f rhs -> f arg

selected :: (Selectable f) => f lhs -> f rhs -> f (Either lhs rhs)
selected = select id
{-# INLINE selected #-}

-- | An abstract representation of how to serialize a JSON object.
-- Since serializing is the exact opposite of parsing, we have to be
-- 'Data.Functor.Contravariant.Decidable' instead of 'Control.Applicative.Alternative'.
--
-- That is, if we are serializing a JSON object, we need to be able to break things apart.
--
-- Unfortunately the combinators for breaking things apart are more annoying to use than
-- the combinators for putting things together, and involve a lot of tuples everywhere.
--
-- Thankfully we provide a good interface to derive these classes generically!
class (Divisible f, Representational f) => JSONObjectSerializer f where
  serializeFieldWith ::
    -- | Label for the field to serialize
    Text ->
    -- | How to serialize the field.
    -- The forall ensures that JSON serialization is kept completely abstract.
    -- You can only use the methods of 'JSONSerializer' here.
    (forall jsonSerializer. JSONSerializer jsonSerializer => jsonSerializer a) ->
    f a
  serializeField :: (ToJSON a) => Text -> f a
  serializeField t = serializeFieldWith t toJSON
  {-# INLINE serializeField #-}
  serializeDescribeFieldWith ::
    -- | Field key to serialize.
    Text ->
    -- | Field description.
    Text ->
    -- | Serializer for the field.
    (forall valueSerializer. JSONSerializer valueSerializer => valueSerializer a) ->
    f a
  serializeDescribeFieldWith t _ = serializeFieldWith t
  {-# INLINE serializeDescribeFieldWith #-}

  -- | Write if we have Just a value. Do not add the field otherwise.
  serializeJust ::
    -- | Label for the field to serialize
    Text ->
    -- | Serializer for Just
    (forall jsonSerializer. JSONSerializer jsonSerializer => jsonSerializer a) ->
    f (Maybe a)

class (Divisible f, Representational f) => JSONTupleSerializer f where
  serializeItemWith ::
    -- | Write a single item into the tuple.
    -- The forall keeps things abstract.
    (forall jsonSerializer. JSONSerializer jsonSerializer => jsonSerializer a) ->
    f a
  serializeItem ::
    (ToJSON a) => f a
  serializeItem = serializeItemWith toJSON
  {-# INLINE serializeItem #-}

-- | An abstract representation of how to serialize a Haskell value into JSON.
class (Selectable f, Representational f) => JSONSerializer f where
  serializeObject ::
    -- | How to serialize the object.
    -- The forall here keeps things abstract: you are only allowed to use the methods of 'JSONObjectSerializer' here.
    (forall objSerializer. JSONObjectSerializer objSerializer => objSerializer a) ->
    f a
  serializeDictionary ::
    (Foldable t) =>
    (forall jsonSerializer. JSONSerializer jsonSerializer => jsonSerializer a) ->
    f (t (Text, a))
  serializeText ::
    f Text

  -- | Serialize some text constant.
  -- Note that this returns a serializer of anything: if you are always going to serialize out the same string,
  -- we don't need to even look at the thing we\'re serializing!
  serializeTextConstant ::
    Text ->
    f a

  serializeNull ::
    f any
  serializeNumber ::
    f Scientific
  serializeInt ::
    f Int
  serializeInt = contramap fromIntegral serializeNumber
  {-# INLINE serializeInt #-}
  serializeInt8 ::
    f I.Int8
  serializeInt8 = contramap toInteger serializeInteger
  {-# INLINE serializeInt8 #-}
  serializeInt16 ::
    f I.Int16
  serializeInt16 = contramap toInteger serializeInteger
  {-# INLINE serializeInt16 #-}
  serializeInt32 ::
    f I.Int32
  serializeInt32 = contramap toInteger serializeInteger
  {-# INLINE serializeInt32 #-}
  serializeInt64 ::
    f I.Int64
  serializeInt64 = contramap toInteger serializeInteger
  {-# INLINE serializeInt64 #-}
  serializeWord ::
    f Word
  serializeWord = contramap toInteger serializeInteger
  {-# INLINE serializeWord #-}
  serializeWord8 ::
    f W.Word8
  serializeWord8 = contramap toInteger serializeInteger
  {-# INLINE serializeWord8 #-}
  serializeWord16 ::
    f W.Word16
  serializeWord16 = contramap toInteger serializeInteger
  {-# INLINE serializeWord16 #-}
  serializeWord32 ::
    f W.Word32
  serializeWord32 = contramap toInteger serializeInteger
  {-# INLINE serializeWord32 #-}
  serializeWord64 ::
    f W.Word64
  serializeWord64 = contramap toInteger serializeInteger
  {-# INLINE serializeWord64 #-}
  serializeInteger ::
    f Integer
  serializeInteger = contramap fromInteger serializeNumber
  {-# INLINE serializeInteger #-}
  serializeFloat ::
    f Float
  serializeFloat = contramap realToFrac serializeNumber
  {-# INLINE serializeFloat #-}
  serializeDouble ::
    f Double
  serializeDouble = contramap realToFrac serializeNumber
  {-# INLINE serializeDouble #-}
  serializeBool ::
    f Bool
  serializeTuple ::
    (forall tupleSerializer. JSONTupleSerializer tupleSerializer => tupleSerializer a) ->
    f a
  serializeArray ::
    (ToJSON a) =>
    f [a]

  -- | Give a name to a serializer.
  -- Should be globally unique, if possible.
  nameSerializer ::
    Text ->
    f a ->
    f a
  nameSerializer _ a = a
  {-# INLINE nameSerializer #-}

  -- | Annotate a serializer with a format string (used for documentation).
  addSerializerFormat ::
    Text ->
    f a ->
    f a
  addSerializerFormat _ a = a
  {-# INLINE addSerializerFormat #-}

  -- | Annotate an array serializer as having unique items (used for documentation).
  addSerializerUniqueItems ::
    f a ->
    f a
  addSerializerUniqueItems = id
  {-# INLINE addSerializerUniqueItems #-}

  -- | Annotate an array serializer with a minimum item count (used for documentation).
  addSerializerMinItems ::
    Integer ->
    f a ->
    f a
  addSerializerMinItems _ = id
  {-# INLINE addSerializerMinItems #-}

-- | A class to provide the canonical way to encode a JSON.
--
-- This class uses finally tagless style to keep the instructions for serializing abstract.
-- This allows us to automatically generate documentation, and to generate serializers that always avoid the need for intermediate structures.
--
-- This class is derivable generically, and will generate a \"nice\" format.
-- In my opinion, at least.
--
-- If you want to customize this JSON, the newtype 'WithOptions' can be helpful, as it allows you to specify options for the generic serialization.
-- Unfortunately, due to a weird GHC quirk, you need to use it with @ -XStandaloneDeriving @ as well as @ -XDerivingVia @.
-- That is, you should write:
--
--
-- @
-- data PersonFilter = PersonFilter { filterFirstName :: Maybe Text, filterLastName :: Maybe Text }
--   deriving (Show, Read, Eq, Ord, Generic)
--
-- deriving via (WithOptions '[KeepNothingFields] PersonFilter) instance (ToJSON PersonFilter)
-- @

---- === __Laws__
--
-- This instance is lawless, unless 'Jordan.FromJSON.Class.FromJSON' is also defined for this type.
-- In that case, the representation serialized by 'ToJSON' should match that of the representation parsed by
-- 'Jordan.FromJSON.Class.FromJSON'.
class ToJSON v where
  toJSON :: (forall f. (JSONSerializer f) => f v)
  {-# INLINE toJSON #-}
  default toJSON :: (Generic v, GToJSON (Rep v), Typeable v) => (JSONSerializer f) => f v
  toJSON = contramap from $ gToJSON defaultToJSONOptions {toJSONBaseName = fq}
    where
      fq = T.unpack $ fullyQualifyName $ typeRep (Proxy :: Proxy v)

instance (Generic a, GToJSON (Rep a), Typeable a, SpecifiesToJSONOptions options) => ToJSON (WithOptions options a) where
  toJSON = contramap getWithOptions . contramap from $ gToJSON (specifiedToJSONOptions @options) {toJSONBaseName = fq}
    where
      fq = T.unpack $ fullyQualifyName $ typeRep (Proxy :: Proxy a)
  {-# INLINE toJSON #-}

instance ToJSON () where
  toJSON = serializeNull
  {-# INLINE toJSON #-}

instance ToJSON Text where
  toJSON = serializeText
  {-# INLINE toJSON #-}

instance ToJSON Scientific where
  toJSON = serializeNumber
  {-# INLINE toJSON #-}

instance {-# OVERLAPPABLE #-} (ToJSON a) => ToJSON [a] where
  toJSON = serializeArray
  {-# INLINE toJSON #-}

-- | Nothings get serialized as null.
instance (ToJSON a) => ToJSON (Maybe a) where
  toJSON = select find serializeNull toJSON
    where
      find Nothing = Left ()
      find (Just a) = Right a
  {-# INLINE toJSON #-}

instance (ToJSON lhs, ToJSON rhs) => ToJSON (Either lhs rhs) where
  toJSON = select id toJSON toJSON
  {-# INLINE toJSON #-}

instance ToJSON Bool where
  toJSON = serializeBool
  {-# INLINE toJSON #-}

instance ToJSON Int where
  toJSON = serializeInt
  {-# INLINE toJSON #-}

instance ToJSON I.Int8 where
  toJSON = serializeInt8
  {-# INLINE toJSON #-}

instance ToJSON I.Int16 where
  toJSON = serializeInt16
  {-# INLINE toJSON #-}

instance ToJSON I.Int32 where
  toJSON = addSerializerFormat "int32" serializeInt32
  {-# INLINE toJSON #-}

instance ToJSON I.Int64 where
  toJSON = addSerializerFormat "int64" serializeInt64
  {-# INLINE toJSON #-}

instance ToJSON Word where
  toJSON = serializeWord
  {-# INLINE toJSON #-}

instance ToJSON W.Word8 where
  toJSON = serializeWord8
  {-# INLINE toJSON #-}

instance ToJSON W.Word16 where
  toJSON = serializeWord16
  {-# INLINE toJSON #-}

instance ToJSON W.Word32 where
  toJSON = serializeWord32
  {-# INLINE toJSON #-}

instance ToJSON W.Word64 where
  toJSON = serializeWord64
  {-# INLINE toJSON #-}

instance ToJSON Integer where
  toJSON = serializeInteger
  {-# INLINE toJSON #-}

instance ToJSON Float where
  toJSON = serializeFloat
  {-# INLINE toJSON #-}

instance ToJSON Double where
  toJSON = serializeDouble
  {-# INLINE toJSON #-}

instance {-# OVERLAPPING #-} ToJSON String where
  toJSON = contramap T.pack serializeText
  {-# INLINE toJSON #-}

instance (ToJSON a, ToJSON b) => ToJSON (a, b) where
  toJSON = serializeTuple $ divide id serializeItem serializeItem
  {-# INLINE toJSON #-}

instance (ToJSON a, ToJSON b, ToJSON c) => ToJSON (a, b, c) where
  toJSON =
    serializeTuple $
      divide (\(a, b, c) -> (a, (b, c))) serializeItem (divide id serializeItem serializeItem)
  {-# INLINE toJSON #-}

instance (ToJSON a, ToJSON b, ToJSON c, ToJSON d) => ToJSON (a, b, c, d) where
  toJSON =
    serializeTuple $
      divide
        (\(a, b, c, d) -> ((a, b), (c, d)))
        (divide id serializeItem serializeItem)
        (divide id serializeItem serializeItem)
  {-# INLINE toJSON #-}

instance (ToJSON a, ToJSON b, ToJSON c, ToJSON d, ToJSON e) => ToJSON (a, b, c, d, e) where
  toJSON =
    serializeTuple $
      divide
        (\(a, b, c, d, e) -> ((a, b), (c, (d, e))))
        (divide id serializeItem serializeItem)
        (divide id serializeItem (divide id serializeItem serializeItem))
  {-# INLINE toJSON #-}

instance ToJSON UUID where
  toJSON = addSerializerFormat "uuid" $ contramap UUID.toText serializeText
  {-# INLINE toJSON #-}

formatUTCTimeRFC3339 :: UTCTime -> Text
formatUTCTimeRFC3339 (UTCTime day dt) =
  LT.toStrict . TB.toLazyText $
    yearB
      <> TB.singleton '-'
      <> pad2 m
      <> TB.singleton '-'
      <> pad2 d
      <> TB.singleton 'T'
      <> pad2 hh
      <> TB.singleton ':'
      <> pad2 mm
      <> TB.singleton ':'
      <> pad2 ss
      <> fracB
      <> TB.singleton 'Z'
  where
    (y, m, d) = toGregorian day
    yearB
      | y < 0 = TB.singleton '-' <> padYear (negate y)
      | otherwise = padYear y
    padYear n
      | n < 10 = TB.fromString "000" <> TBi.decimal n
      | n < 100 = TB.fromString "00" <> TBi.decimal n
      | n < 1000 = TB.singleton '0' <> TBi.decimal n
      | otherwise = TBi.decimal n
    pad2 n
      | n < 10 = TB.singleton '0' <> TBi.decimal n
      | otherwise = TBi.decimal n
    picosTotal = diffTimeToPicoseconds dt
    (secsTotal, picos) = picosTotal `quotRem` 1000000000000
    (hh, mm, ss)
      | secsTotal >= 86400 = (23 :: Int, 59 :: Int, 60 :: Int)
      | otherwise =
          let s = fromIntegral secsTotal :: Int
              (h, r) = s `quotRem` 3600
              (mi, sc) = r `quotRem` 60
           in (h, mi, sc)
    fracB
      | picos == 0 = mempty
      | otherwise = TB.singleton '.' <> TB.fromString (stripTrailingZeros (pad12 picos))
    pad12 n =
      let s = show n
       in Prelude.replicate (12 - Prelude.length s) '0' <> s
    stripTrailingZeros = Prelude.reverse . Prelude.dropWhile (== '0') . Prelude.reverse

instance ToJSON UTCTime where
  toJSON = addSerializerFormat "date-time" $ contramap formatUTCTimeRFC3339 serializeText
  {-# INLINE toJSON #-}

instance forall a. (ToJSON a, Typeable a) => ToJSON (Ratio.Ratio a) where
  toJSON =
    serializeObject $
      divide divider (serializeField "num") (serializeField "denom")
    where
      divider :: Ratio.Ratio a -> (a, a)
      divider = (,) <$> Ratio.numerator <*> Ratio.denominator
      objName = T.pack $ tyName <> ".Ratio"
      tyName = (tyConModule <> const "." <> tyConName) $ typeRepTyCon $ typeRep (Proxy :: Proxy a)

instance (ToJSON a) => ToJSON (Semi.Min a) where
  toJSON = contramap Semi.getMin toJSON

instance (ToJSON a) => ToJSON (Semi.Max a) where
  toJSON = contramap Semi.getMax toJSON

instance (ToJSON a) => ToJSON (Semi.First a) where
  toJSON = contramap Semi.getFirst toJSON

instance (ToJSON a) => ToJSON (Semi.Last a) where
  toJSON = contramap Semi.getLast toJSON

instance (ToJSON a) => ToJSON (Semi.Dual a) where
  toJSON = contramap Semi.getDual toJSON

instance ToJSON Semi.All where
  toJSON = contramap Semi.getAll serializeBool

instance ToJSON Semi.Any where
  toJSON = contramap Semi.getAny serializeBool

instance (ToJSON a) => ToJSON (Semi.Sum a) where
  toJSON = contramap Semi.getSum toJSON

instance (ToJSON a) => ToJSON (Semi.Product a) where
  toJSON = contramap Semi.getProduct toJSON

-- | Types that can be serialized as a JSON object key ('Text').
--
-- Used by the @'ToJSON' ('Map.Map' k v)@ instance (and custom map-like
-- containers). Supports @GeneralizedNewtypeDeriving@ and @DerivingVia@.
class ToJSONKey a where
  toJSONKey :: a -> Text

integralToKey :: (Integral a) => a -> Text
integralToKey = LT.toStrict . TB.toLazyText . TBi.decimal
{-# INLINE integralToKey #-}

instance ToJSONKey Text where
  toJSONKey = id
  {-# INLINE toJSONKey #-}

instance ToJSONKey LT.Text where
  toJSONKey = LT.toStrict
  {-# INLINE toJSONKey #-}

instance ToJSONKey String where
  toJSONKey = pack
  {-# INLINE toJSONKey #-}

instance ToJSONKey Char where
  toJSONKey = T.singleton
  {-# INLINE toJSONKey #-}

instance ToJSONKey Bool where
  toJSONKey True = "true"
  toJSONKey False = "false"
  {-# INLINE toJSONKey #-}

instance ToJSONKey Integer where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey Int where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey I.Int8 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey I.Int16 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey I.Int32 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey I.Int64 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey Word where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey W.Word8 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey W.Word16 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey W.Word32 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey W.Word64 where
  toJSONKey = integralToKey
  {-# INLINE toJSONKey #-}

instance ToJSONKey UUID where
  toJSONKey = UUID.toText
  {-# INLINE toJSONKey #-}

instance ToJSONKey UTCTime where
  toJSONKey = formatUTCTimeRFC3339
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Identity a) where
  toJSONKey = toJSONKey . runIdentity
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Const a b) where
  toJSONKey = toJSONKey . getConst
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Monoid.Dual a) where
  toJSONKey = toJSONKey . Monoid.getDual
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Monoid.Sum a) where
  toJSONKey = toJSONKey . Monoid.getSum
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Monoid.Product a) where
  toJSONKey = toJSONKey . Monoid.getProduct
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Semi.Min a) where
  toJSONKey = toJSONKey . Semi.getMin
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Semi.Max a) where
  toJSONKey = toJSONKey . Semi.getMax
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Semi.First a) where
  toJSONKey = toJSONKey . Semi.getFirst
  {-# INLINE toJSONKey #-}

instance (ToJSONKey a) => ToJSONKey (Semi.Last a) where
  toJSONKey = toJSONKey . Semi.getLast
  {-# INLINE toJSONKey #-}

instance (ToJSONKey k, ToJSON a) => ToJSON (Map.Map k a) where
  toJSON = contramap (fmap (\(k, v) -> (toJSONKey k, v)) . Map.toList) $ serializeDictionary toJSON
  {-# INLINE toJSON #-}

instance (ToJSON a) => ToJSON (IntMap.IntMap a) where
  toJSON = contramap (fmap (\(k, v) -> (toJSONKey k, v)) . IntMap.toList) $ serializeDictionary toJSON
  {-# INLINE toJSON #-}

instance (ToJSON a) => ToJSON (NE.NonEmpty a) where
  toJSON = addSerializerMinItems 1 $ contramap NE.toList serializeArray
  {-# INLINE toJSON #-}

instance (ToJSON a) => ToJSON (Set.Set a) where
  toJSON = addSerializerUniqueItems $ contramap Set.toList serializeArray
  {-# INLINE toJSON #-}

data ToJSONOptions = ToJSONOptions
  { toJSONEncodeSums :: SumTypeEncoding,
    toJSONBaseName :: String,
    toJSONRenderEnum :: String -> String,
    toJSONOmitNothingFields :: Bool,
    toJSONFieldLabelModifier :: String -> String,
    toJSONConstructorTagModifier :: String -> String
  }

defaultToJSONOptions :: ToJSONOptions
defaultToJSONOptions =
  ToJSONOptions TagInField "" id True id id
{-# INLINE defaultToJSONOptions #-}

class SpecifiesToJSONOptions (a :: [Type]) where
  specifiedToJSONOptions :: ToJSONOptions

instance SpecifiesToJSONOptions '[] where
  specifiedToJSONOptions = defaultToJSONOptions
  {-# INLINE specifiedToJSONOptions #-}

instance
  (SpecifiesToJSONOptions xs) =>
  SpecifiesToJSONOptions (OmitNothingFields ': xs)
  where
  specifiedToJSONOptions = (specifiedToJSONOptions @xs) {toJSONOmitNothingFields = True}
  {-# INLINE specifiedToJSONOptions #-}

instance
  (SpecifiesToJSONOptions xs) =>
  SpecifiesToJSONOptions (KeepNothingFields ': xs)
  where
  specifiedToJSONOptions =
    (specifiedToJSONOptions @xs) {toJSONOmitNothingFields = False}
  {-# INLINE specifiedToJSONOptions #-}

instance
  (StringModifier mod, SpecifiesToJSONOptions xs) =>
  SpecifiesToJSONOptions (FieldLabelModifier mod ': xs)
  where
  specifiedToJSONOptions =
    let rest = specifiedToJSONOptions @xs
     in rest {toJSONFieldLabelModifier = toJSONFieldLabelModifier rest . modifyString (Proxy @mod)}
  {-# INLINE specifiedToJSONOptions #-}

instance
  (StringModifier mod, SpecifiesToJSONOptions xs) =>
  SpecifiesToJSONOptions (ConstructorTagModifier mod ': xs)
  where
  specifiedToJSONOptions =
    let rest = specifiedToJSONOptions @xs
     in rest {toJSONConstructorTagModifier = toJSONConstructorTagModifier rest . modifyString (Proxy @mod)}
  {-# INLINE specifiedToJSONOptions #-}

class GToJSON v where
  gToJSON :: (JSONSerializer s) => ToJSONOptions -> s (v a)

-- | Top-level metadata is ignored.
instance (ToJSON c) => GToJSON (K1 i c) where
  gToJSON _ = contramap (\(K1 a) -> a) toJSON
  {-# INLINE gToJSON #-}

-- | Datatype metadata: we name the overall datatype with the baseName
-- passed in the options, then serialize the inner information.
instance (GToJSON f, Datatype t) => GToJSON (D1 t f) where
  gToJSON opts = nameSerializer (T.pack $ toJSONBaseName opts) $ contramap (\(M1 a) -> a) $ gToJSON opts
  {-# INLINE gToJSON #-}

-- | Serialize out a no-argument constructor via a string value of its name.
-- This allows us to serialize out enum keys more easily.
--
-- This does not get a unique name as recursion cannot happen.
instance {-# OVERLAPS #-} (KnownSymbol name) => GToJSON (C1 (MetaCons name fixity 'False) U1) where
  gToJSON opts =
    serializeTextConstant (T.pack connNameS)
    where
      connNameS = toJSONConstructorTagModifier opts $ toJSONRenderEnum opts (symbolVal (Proxy :: Proxy name))
  {-# INLINE gToJSON #-}

instance {-# OVERLAPS #-} (KnownSymbol name) => GToJSON (PartOfSum (C1 (MetaCons name fixity 'False) U1)) where
  gToJSON = contramap getPartOfSum . gToJSON
  {-# INLINE gToJSON #-}

-- | IF we have a constructor with arguments, but not selectors, then
-- we serialize as a tuple.
instance {-# OVERLAPPABLE #-} (GToJSONTuple inner, Constructor (MetaCons n s 'False)) => GToJSON (C1 (MetaCons n s 'False) inner) where
  gToJSON opts =
    contramap (\(M1 a) -> a) $
      serializeTuple $ gToJSONTuple opts
  {-# INLINE gToJSON #-}

-- | If we have a constructor with arguments AND selectors (IE, a record), then
-- we serialize out a JSON object.
instance {-# OVERLAPPABLE #-} (GToJSONObject inner, Constructor (MetaCons n s 'True)) => GToJSON (C1 (MetaCons n s 'True) inner) where
  gToJSON opts =
    contramap (\(M1 a) -> a) $
      serializeObject $
        gToJSONObject opts
    where
      name = T.pack $ toJSONBaseName opts <> "." <> conName (undefined :: C1 (MetaCons n s 'True) inner a)
  {-# INLINE gToJSON #-}

-- | If we have a single-argument constructor with no selectors, we want to just parse it directly.
instance {-# OVERLAPS #-} (ToJSON i) => GToJSON (C1 (MetaCons n s 'False) (S1 (MetaSel 'Nothing su ss ds) (Rec0 i))) where
  gToJSON _ = contramap (\(M1 (M1 (K1 s))) -> s) toJSON
  {-# INLINE gToJSON #-}

-- | When rendering a sum type, and this is NOT an enum value, render via
-- the sum encoding option the user provided.
instance {-# OVERLAPPABLE #-} (Constructor t, GToJSON (C1 t f)) => GToJSON (PartOfSum (C1 t f)) where
  gToJSON opts = contramap getPartOfSum encoded
    where
      encoded = case toJSONEncodeSums opts of
        TagVal -> tagged
        TagInField -> field
      field =
        serializeObject $
          serializeFieldWith cn (gToJSON opts)
      tagged =
        serializeObject $
          contramap ((),) $
            divided
              (serializeFieldWith "key" $ serializeTextConstant cn)
              (serializeFieldWith "value" $ gToJSON opts)
      objName = T.pack (toJSONBaseName opts) <> "." <> cn <> ".Output"
      cn = T.pack $ toJSONConstructorTagModifier opts $ conName (undefined :: C1 t f a)
  {-# INLINE gToJSON #-}

sumToEither :: (l :+: r) a -> Either (l a) (r a)
sumToEither f = case f of
  L1 a -> Left a
  R1 a -> Right a
{-# INLINE sumToEither #-}

-- | If we can serialize out both sides of a sum-type, we can serialize out the sum type.
instance forall l r. (GToJSON (PartOfSum l), GToJSON (PartOfSum r)) => GToJSON (l :+: r) where
  gToJSON :: forall f a. (JSONSerializer f) => ToJSONOptions -> f ((l :+: r) a)
  gToJSON opts =
    select
      sumToEither
      (contramap MkPartOfSum $ gToJSON opts)
      (contramap MkPartOfSum $ gToJSON opts)
  {-# INLINE gToJSON #-}

instance (GToJSON (PartOfSum l), GToJSON (PartOfSum r)) => GToJSON (PartOfSum (l :+: r)) where
  gToJSON opts = contramap getPartOfSum (gToJSON opts)
  {-# INLINE gToJSON #-}

instance GToJSON V1 where
  gToJSON _ = giveUp (error "how the hell did you construct a void data type?")
  {-# INLINE gToJSON #-}

-- | Type class for generically converting to a JSON object.
-- We can do this if all the fields under a constructor are named.
class GToJSONObject v where
  gToJSONObject :: (JSONObjectSerializer f) => ToJSONOptions -> f (v a)

instance GToJSONObject U1 where
  gToJSONObject _ = conquer
  {-# INLINE gToJSONObject #-}

instance {-# OVERLAPPABLE #-} (GToJSON f, KnownSymbol selector) => GToJSONObject (S1 (MetaSel (Just selector) su ss ds) f) where
  gToJSONObject o =
    contramap (\(M1 a) -> a) $
      serializeFieldWith (T.pack $ toJSONFieldLabelModifier o $ symbolVal (Proxy :: Proxy selector)) (gToJSON o)
  {-# INLINE gToJSONObject #-}

instance {-# OVERLAPS #-} (ToJSON a, KnownSymbol selector) => GToJSONObject (S1 (MetaSel (Just selector) su ss ds) (Rec0 (Maybe a))) where
  gToJSONObject o = contramap map fieldWriter
    where
      fieldWriter
        | toJSONOmitNothingFields o = serializeJust name toJSON
        | otherwise = serializeFieldWith name toJSON
      map (M1 (K1 a)) = a
      name = T.pack $ toJSONFieldLabelModifier o $ symbolVal (Proxy :: Proxy selector)
  {-# INLINE gToJSONObject #-}

instance (GToJSONObject lhs, GToJSONObject rhs) => GToJSONObject (lhs :*: rhs) where
  gToJSONObject o = divide div (gToJSONObject o) (gToJSONObject o)
    where
      div (a :*: b) = (a, b)
  {-# INLINE gToJSONObject #-}

class GToJSONTuple v where
  gToJSONTuple :: (JSONTupleSerializer f) => ToJSONOptions -> f (v a)

instance (GToJSONTuple lhs, GToJSONTuple rhs) => GToJSONTuple (lhs :*: rhs) where
  gToJSONTuple o = divide div (gToJSONTuple o) (gToJSONTuple o)
    where
      div (a :*: b) = (a, b)
  {-# INLINE gToJSONTuple #-}

instance (GToJSON f) => GToJSONTuple (S1 (MetaSel Nothing su ss ds) f) where
  gToJSONTuple o =
    contramap (\(M1 a) -> a) $
      serializeItemWith (gToJSON o)
  {-# INLINE gToJSONTuple #-}
