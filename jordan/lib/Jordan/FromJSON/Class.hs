{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Parse JSON using finally-tagless style.
--
-- This provides JSON parsing as an abstract interface.
-- This interface provides a way to parse JSON that is *inspectable*
-- and has some nice properties: for example, we can use it to build a parser that
-- directly parses your data structure, without building some intermediate value type!
module Jordan.FromJSON.Class where

import Control.Applicative (Alternative (..))
import Data.Coerce
import Data.Functor (($>))
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import qualified Data.Int as I
import qualified Data.IntMap.Strict as IntMap
import Data.Kind (Type)
import Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Monoid as Monoid
import Data.Proxy (Proxy (..))
import qualified Data.Ratio as Ratio
import Data.Scientific (Scientific)
import qualified Data.Scientific as Sci
import qualified Data.Semigroup as Semigroup
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Read as TR
import Data.Time.Calendar (addDays, fromGregorianValid)
import Data.Time.Clock (UTCTime (..), picosecondsToDiffTime)
import Data.Typeable
import Data.UUID.Types (UUID)
import qualified Data.UUID.Types as UUID
import qualified Data.Word as W
import GHC.Generics
import GHC.TypeLits (KnownSymbol, symbolVal)
import Jordan.Generic.Options

-- | A class for parsing JSON objects.
class (Applicative f, Representational f) => JSONObjectParser f where
  -- | Parse an object field with a given label, using a parser.
  --
  -- Note: in order to enable the generation of better documentation, use 'parseField' instead if at all possible!
  parseFieldWith ::
    -- | Label of the field.
    -- Will be parsed into escaped text, if need be.
    T.Text ->
    -- | How to parse the field.
    -- Note the forall in this type signature: you cannot have this be specific to
    -- any particular implementation of parsing, to keep the parsing of a JSON abstract.
    (forall valueParser. JSONParser valueParser => valueParser a) ->
    f a

  parseDescribeFieldWith ::
    -- | Field key to parse
    T.Text ->
    -- | Description of the field
    T.Text ->
    -- | Parser for the field
    (forall valueParser. JSONParser valueParser => valueParser a) ->
    f a
  parseDescribeFieldWith field _ = parseFieldWith field
  parseField ::
    (FromJSON v) =>
    T.Text ->
    f v
  parseField t = parseFieldWith t fromJSON
  {-# INLINE parseField #-}
  parseDescribeField ::
    (FromJSON v) =>
    T.Text ->
    T.Text ->
    f v
  parseDescribeField key desc = parseDescribeFieldWith key desc fromJSON
  parseFieldWithDefault ::
    -- | Label of the field.
    T.Text ->
    -- | Parse the value from the field
    (forall valueParser. JSONParser valueParser => valueParser a) ->
    -- | Default value for the field
    a ->
    -- | Field in the object.
    f a
  parseDescribeFieldWithDefault ::
    -- | Label of the field
    T.Text ->
    -- | Description of the field
    T.Text ->
    -- | Parser for the field
    (forall valueParser. JSONParser valueParser => valueParser a) ->
    a ->
    f a
  parseDescribeFieldWithDefault field _ = parseFieldWithDefault field

-- | A class for parsing JSON arrays.
class (Applicative f, Representational f) => JSONTupleParser f where
  -- | Use a JSON parser to consume a single item of an array, then move onto the next one.
  --
  -- Note: you should prefer 'consumeItem' as it enables better documentation generation.
  consumeItemWith ::
    (forall valueParser. JSONParser valueParser => valueParser a) ->
    f a

  -- | Consume a single array item.
  consumeItem ::
    (FromJSON v) =>
    f v
  consumeItem = consumeItemWith fromJSON

-- | Abstract class representing various parsers.
--
-- All parsers must have a Monoid instance that represents choice with failure as the identity.
class (Functor f, forall a. Semigroup (f a), Representational f) => JSONParser f where
  parseObject ::
    -- | Instructions on how to parse the object.
    -- Note that the actual implementation is kept abstract: you can only use methods found in JSONObjectParser, or
    -- combinators of those methods.
    -- This ensures that we can generate the proper parser in all cases.
    (forall objectParser. JSONObjectParser objectParser => objectParser a) ->
    f a

  -- | Parse an object where you are okay if we parse strictly, IE, do not allow extra fields.
  -- This sometimes enables us to generate parsers that run faster.
  parseObjectStrict ::
    (forall objectParser. JSONObjectParser objectParser => objectParser a) ->
    f a
  parseObjectStrict = parseObject

  -- | Parse a dictionary of key-value pairs.
  parseDictionary ::
    (forall jsonParser. JSONParser jsonParser => jsonParser a) ->
    f [(T.Text, a)]

  -- | Parse a text field.
  parseText ::
    f T.Text

  parseTextConstant ::
    T.Text ->
    f ()
  parseTextConstant t = validateJSON (validated <$> parseText)
    where
      validated q
        | q == t = Right ()
        | otherwise = Left $ T.pack "Expected :" <> q

  -- | Use a tuple parser to parse an array.
  parseTuple ::
    (forall arrayParser. JSONTupleParser arrayParser => arrayParser o) ->
    f o

  parseArray ::
    (FromJSON a) =>
    f [a]
  parseArray = parseArrayWith fromJSON
  parseArrayWith ::
    (forall jsonParser. JSONParser jsonParser => jsonParser a) ->
    f [a]
  parseNumber ::
    f Scientific
  parseInteger ::
    f Integer
  parseInteger = round <$> parseNumber
  parseBoundedInteger ::
    (Integral a, Bounded a) =>
    f a
  parseBoundedInteger = validateJSON (check <$> parseNumber)
    where
      check s = case Sci.toBoundedInteger s of
        Just i -> Right i
        Nothing -> Left ("Integer out of bounds or non-integral: " <> T.pack (show s))
  {-# INLINE parseBoundedInteger #-}
  parseInt ::
    f Int
  parseInt = fromInteger <$> parseInteger
  parseDouble ::
    f Double
  parseDouble = addFormat "double" $ realToFrac <$> parseNumber
  parseFloat ::
    f Float
  parseFloat = addFormat "float" $ realToFrac <$> parseNumber
  parseNull ::
    f ()
  parseBool ::
    f Bool
  validateJSON ::
    f (Either T.Text a) ->
    f a

  -- | Give a parser a unique name.
  -- May be used for documentation.
  nameParser ::
    T.Text ->
    f a ->
    f a
  nameParser _ a = a

  -- | Add information about the format of a particular parser.
  addFormat ::
    T.Text ->
    f a ->
    f a
  addFormat _ a = a

  -- | Annotate an array parser as having unique items (used for documentation).
  addUniqueItems ::
    f a ->
    f a
  addUniqueItems = id
  {-# INLINE addUniqueItems #-}

  -- | Annotate an array parser with a minimum item count (used for documentation).
  addMinItems ::
    Integer ->
    f a ->
    f a
  addMinItems _ = id
  {-# INLINE addMinItems #-}

-- | A class to provide the canonical way to parse a JSON.
-- This class uses finally tagless tyle to keep the instructions for parsing abstract.
-- This allows us to automatically generate documentation, and to generate parsers that do not use intermediate structures.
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
-- deriving via (WithOptions '[KeepNothingFields] PersonFilter) instance (FromJSON PersonFilter)
-- @
--
-- === __Laws__
--
-- This instance is lawless, unless 'Jordan.ToJSON.Class.ToJSON' is also defined for this type.
-- In that case, the representation parsed by 'FromJSON' should match that of the representation serialized by
-- 'Jordan.ToJSON.Class.ToJSON'.
class FromJSON value where
  fromJSON :: (JSONParser f) => f value
  {-# INLINE fromJSON #-}
  default fromJSON :: (Generic value, GFromJSON (Rep value), Typeable value) => (JSONParser f => f value)
  fromJSON = to <$> gFromJSON @(Rep value) defaultOptions {fromJSONBaseName = bn}
    where
      bn = T.unpack $ fullyQualifyName $ typeRep (Proxy :: Proxy value)

instance (Generic a, GFromJSON (Rep a), Typeable a, SpecifiesFromJSONOptions options) => FromJSON (WithOptions options a) where
  fromJSON = WithOptions . to <$> gFromJSON @(Rep a) (specifiedFromJSONOptions @options) {fromJSONBaseName = bn}
    where
      bn = T.unpack $ fullyQualifyName $ typeRep (Proxy :: Proxy a)

instance FromJSON () where
  fromJSON = parseNull

instance {-# OVERLAPPABLE #-} (FromJSON a) => FromJSON [a] where
  fromJSON = parseArray

instance {-# OVERLAPPING #-} FromJSON String where
  fromJSON = T.unpack <$> parseText

instance (FromJSON a) => FromJSON (Maybe a) where
  fromJSON = (Just <$> fromJSON) <> (parseNull $> Nothing)

-- | Right-biased: will try to parse a 'Right' value first.
instance (FromJSON l, FromJSON r) => FromJSON (Either l r) where
  fromJSON = (Right <$> fromJSON) <> (Left <$> fromJSON)

instance (FromJSON Bool) where
  fromJSON = parseBool

instance FromJSON T.Text where
  fromJSON = parseText

instance FromJSON Int where
  fromJSON = parseInt
  {-# INLINE fromJSON #-}

instance FromJSON Float where
  fromJSON = parseFloat
  {-# INLINE fromJSON #-}

instance FromJSON Double where
  fromJSON = parseDouble
  {-# INLINE fromJSON #-}

instance FromJSON I.Int8 where
  fromJSON = parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON I.Int16 where
  fromJSON = parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON I.Int32 where
  fromJSON = addFormat "int32" parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON I.Int64 where
  fromJSON = addFormat "int64" parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON Word where
  fromJSON = parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON W.Word8 where
  fromJSON = parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON W.Word16 where
  fromJSON = parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON W.Word32 where
  fromJSON = parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON W.Word64 where
  fromJSON = parseBoundedInteger
  {-# INLINE fromJSON #-}

instance FromJSON Integer where
  fromJSON = parseInteger

instance FromJSON Scientific where
  fromJSON = parseNumber

instance (FromJSON a, FromJSON b) => FromJSON (a, b) where
  fromJSON = parseTuple $ (,) <$> consumeItem <*> consumeItem
  {-# INLINE fromJSON #-}

instance (FromJSON a, FromJSON b, FromJSON c) => FromJSON (a, b, c) where
  fromJSON = parseTuple $ (,,) <$> consumeItem <*> consumeItem <*> consumeItem
  {-# INLINE fromJSON #-}

instance (FromJSON a, FromJSON b, FromJSON c, FromJSON d) => FromJSON (a, b, c, d) where
  fromJSON = parseTuple $ (,,,) <$> consumeItem <*> consumeItem <*> consumeItem <*> consumeItem
  {-# INLINE fromJSON #-}

instance (FromJSON a, FromJSON b, FromJSON c, FromJSON d, FromJSON e) => FromJSON (a, b, c, d, e) where
  fromJSON = parseTuple $ (,,,,) <$> consumeItem <*> consumeItem <*> consumeItem <*> consumeItem <*> consumeItem
  {-# INLINE fromJSON #-}

parseUUIDText :: T.Text -> Either T.Text UUID
parseUUIDText t = case UUID.fromText t of
  Just u -> Right u
  Nothing -> Left ("Invalid UUID: " <> t)
{-# INLINE parseUUIDText #-}

instance FromJSON UUID where
  fromJSON = addFormat "uuid" $ validateJSON (parseUUIDText <$> parseText)
  {-# INLINE fromJSON #-}

parseUTCTimeRFC3339 :: T.Text -> Either T.Text UTCTime
parseUTCTimeRFC3339 input =
  case parseBody input of
    Just t -> Right t
    Nothing -> Left ("Invalid RFC 3339 UTCTime: " <> input)
  where
    parseBody s0 = do
      (year, s1) <- parseYear s0
      s2 <- T.stripPrefix "-" s1
      (month, s3) <- parseDigits 2 s2
      s4 <- T.stripPrefix "-" s3
      (dayNum, s5) <- parseDigits 2 s4
      day <- fromGregorianValid year month dayNum
      (sep, s6) <- T.uncons s5
      if sep == 'T' || sep == 't' then pure () else Nothing
      (hh, s7) <- parseDigits 2 s6
      s8 <- T.stripPrefix ":" s7
      (mm, s9) <- parseDigits 2 s8
      s10 <- T.stripPrefix ":" s9
      (ss, s11) <- parseDigits 2 s10
      if hh <= 23 && mm <= 59 && ss <= 60 then pure () else Nothing
      (picos, s12) <- case T.uncons s11 of
        Just ('.', fracRest) -> do
          let (fracDigits, afterFrac) = T.span isAsciiDigit fracRest
          if T.null fracDigits
            then Nothing
            else pure (parseFractionPicos fracDigits, afterFrac)
        _ -> pure (0, s11)
      tzMins <- parseTZ s12
      let localMins = hh * 60 + mm
          (dayDelta, utcMins) = divMod (localMins - tzMins) 1440
          utcDay = addDays (toInteger dayDelta) day
      if ss == 60 && utcMins /= 1439
        then Nothing
        else
          let secsTotal = toInteger (utcMins * 60 + ss)
              dt = picosecondsToDiffTime (secsTotal * 1000000000000 + picos)
           in pure (UTCTime utcDay dt)

    isAsciiDigit c = c >= '0' && c <= '9'

    parseYear t =
      let (neg, rest0) = case T.uncons t of
            Just ('-', r) -> (True, r)
            _ -> (False, t)
          (digits, rest) = T.span isAsciiDigit rest0
       in if T.length digits >= 4
            then
              let val = T.foldl' (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0 digits
               in Just (if neg then negate val else val, rest)
            else Nothing

    parseDigits n t
      | T.length prefix == n && T.all isAsciiDigit prefix =
          Just (T.foldl' (\acc c -> acc * 10 + (fromEnum c - fromEnum '0')) 0 prefix, rest)
      | otherwise = Nothing
      where
        (prefix, rest) = T.splitAt n t

    parseFractionPicos :: T.Text -> Integer
    parseFractionPicos ds =
      let top12 = T.take 12 ds
          len = T.length top12
          val = T.foldl' (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0 top12
       in val * (10 ^ (12 - len))

    parseTZ t = case T.uncons t of
      Just ('Z', rest) | T.null rest -> Just 0
      Just ('z', rest) | T.null rest -> Just 0
      Just (sign, rest)
        | sign == '+' || sign == '-' -> do
            (tzh, rest1) <- parseDigits 2 rest
            (tzm, rest2) <- case T.uncons rest1 of
              Nothing -> Just (0, rest1)
              Just (':', r) -> parseDigits 2 r
              _ -> parseDigits 2 rest1
            if T.null rest2 && tzh <= 23 && tzm <= 59
              then
                let total = tzh * 60 + tzm
                 in Just (if sign == '+' then total else negate total)
              else Nothing
      _ -> Nothing

instance FromJSON UTCTime where
  fromJSON = addFormat "date-time" $ validateJSON (parseUTCTimeRFC3339 <$> parseText)
  {-# INLINE fromJSON #-}

instance forall a. (Integral a, FromJSON a) => FromJSON (Ratio.Ratio a) where
  fromJSON =
    parseObject $
      (Ratio.%)
        <$> parseDescribeField "num" "numerator of the ratio"
        <*> parseDescribeField "denom" "denominator of the ratio"

instance FromJSON a => FromJSON (Monoid.Dual a) where
  fromJSON = Monoid.Dual <$> fromJSON

instance FromJSON Monoid.All where
  fromJSON = Monoid.All <$> parseBool

instance FromJSON Monoid.Any where
  fromJSON = Monoid.Any <$> parseBool

instance FromJSON a => FromJSON (Monoid.Sum a) where
  fromJSON = Monoid.Sum <$> fromJSON

instance FromJSON a => FromJSON (Monoid.Product a) where
  fromJSON = Monoid.Product <$> fromJSON

instance FromJSON a => FromJSON (Monoid.First a) where
  fromJSON = Monoid.First <$> ((parseNull $> Nothing) <> (Just <$> fromJSON))

instance FromJSON a => FromJSON (Monoid.Last a) where
  fromJSON = Monoid.Last <$> ((parseNull $> Nothing) <> (Just <$> fromJSON))

instance FromJSON (f a) => FromJSON (Monoid.Alt f a) where
  fromJSON = Monoid.Alt <$> fromJSON

instance FromJSON (f a) => FromJSON (Monoid.Ap f a) where
  fromJSON = Monoid.Ap <$> fromJSON

instance FromJSON a => FromJSON (Semigroup.Min a) where
  fromJSON = Semigroup.Min <$> fromJSON

instance FromJSON a => FromJSON (Semigroup.Max a) where
  fromJSON = Semigroup.Max <$> fromJSON

instance FromJSON a => FromJSON (Semigroup.First a) where
  fromJSON = Semigroup.First <$> fromJSON

instance FromJSON a => FromJSON (Semigroup.Last a) where
  fromJSON = Semigroup.Last <$> fromJSON

-- | Types that can be parsed from a JSON object key ('T.Text').
--
-- Used by the @'FromJSON' ('Map.Map' k v)@ instance (and custom map-like
-- containers). Supports @GeneralizedNewtypeDeriving@ and @DerivingVia@.
class FromJSONKey a where
  fromJSONKey :: T.Text -> Either T.Text a

parseBoundedSigned :: forall a. (Integral a, Bounded a) => T.Text -> Either T.Text a
parseBoundedSigned t =
  case TR.signed TR.decimal t of
    Right (i :: Integer, rest)
      | T.null rest && i >= toInteger (minBound @a) && i <= toInteger (maxBound @a) ->
          Right (fromInteger i)
      | T.null rest -> Left ("JSON key integer out of bounds: " <> t)
    _ -> Left ("Expected integer JSON key, got: " <> t)

parseBoundedUnsigned :: forall a. (Integral a, Bounded a) => T.Text -> Either T.Text a
parseBoundedUnsigned t =
  case TR.decimal t of
    Right (i :: Integer, rest)
      | T.null rest && i <= toInteger (maxBound @a) ->
          Right (fromInteger i)
      | T.null rest -> Left ("JSON key unsigned integer out of bounds: " <> t)
    _ -> Left ("Expected unsigned integer JSON key, got: " <> t)

instance FromJSONKey T.Text where
  fromJSONKey = Right
  {-# INLINE fromJSONKey #-}

instance FromJSONKey LT.Text where
  fromJSONKey = Right . LT.fromStrict
  {-# INLINE fromJSONKey #-}

instance FromJSONKey String where
  fromJSONKey = Right . T.unpack
  {-# INLINE fromJSONKey #-}

instance FromJSONKey Char where
  fromJSONKey t = case T.uncons t of
    Just (c, rest) | T.null rest -> Right c
    _ -> Left ("Expected single character JSON key, got: " <> t)

instance FromJSONKey Bool where
  fromJSONKey "true" = Right True
  fromJSONKey "false" = Right False
  fromJSONKey t = Left ("Expected \"true\" or \"false\" JSON key, got: " <> t)

instance FromJSONKey Integer where
  fromJSONKey t =
    case TR.signed TR.decimal t of
      Right (i, rest) | T.null rest -> Right i
      _ -> Left ("Expected integer JSON key, got: " <> t)

instance FromJSONKey Int where
  fromJSONKey = parseBoundedSigned

instance FromJSONKey I.Int8 where
  fromJSONKey = parseBoundedSigned

instance FromJSONKey I.Int16 where
  fromJSONKey = parseBoundedSigned

instance FromJSONKey I.Int32 where
  fromJSONKey = parseBoundedSigned

instance FromJSONKey I.Int64 where
  fromJSONKey = parseBoundedSigned

instance FromJSONKey Word where
  fromJSONKey = parseBoundedUnsigned

instance FromJSONKey W.Word8 where
  fromJSONKey = parseBoundedUnsigned

instance FromJSONKey W.Word16 where
  fromJSONKey = parseBoundedUnsigned

instance FromJSONKey W.Word32 where
  fromJSONKey = parseBoundedUnsigned

instance FromJSONKey W.Word64 where
  fromJSONKey = parseBoundedUnsigned

instance FromJSONKey UUID where
  fromJSONKey = parseUUIDText
  {-# INLINE fromJSONKey #-}

instance FromJSONKey UTCTime where
  fromJSONKey = parseUTCTimeRFC3339
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Identity a) where
  fromJSONKey = fmap Identity . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Const a b) where
  fromJSONKey = fmap Const . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Monoid.Dual a) where
  fromJSONKey = fmap Monoid.Dual . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Monoid.Sum a) where
  fromJSONKey = fmap Monoid.Sum . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Monoid.Product a) where
  fromJSONKey = fmap Monoid.Product . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Semigroup.Min a) where
  fromJSONKey = fmap Semigroup.Min . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Semigroup.Max a) where
  fromJSONKey = fmap Semigroup.Max . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Semigroup.First a) where
  fromJSONKey = fmap Semigroup.First . fromJSONKey
  {-# INLINE fromJSONKey #-}

instance (FromJSONKey a) => FromJSONKey (Semigroup.Last a) where
  fromJSONKey = fmap Semigroup.Last . fromJSONKey
  {-# INLINE fromJSONKey #-}

-- containers package
instance (FromJSON a, Ord a) => FromJSON (Set.Set a) where
  fromJSON = addUniqueItems (Set.fromList <$> parseArray)

instance (FromJSONKey k, Ord k, FromJSON a) => FromJSON (Map.Map k a) where
  fromJSON = validateJSON $ fmap parseEntries (parseDictionary fromJSON)
    where
      parseEntries = fmap Map.fromList . traverse (\(k, v) -> (\k' -> (k', v)) <$> fromJSONKey k)

instance (FromJSON a) => FromJSON (IntMap.IntMap a) where
  fromJSON = validateJSON $ fmap parseEntries (parseDictionary fromJSON)
    where
      parseEntries = fmap IntMap.fromList . traverse (\(k, v) -> (\k' -> (k', v)) <$> fromJSONKey k)

instance (FromJSON a) => FromJSON (NE.NonEmpty a) where
  fromJSON = addMinItems 1 $ validateJSON $ fmap toNonEmpty parseArray
    where
      toNonEmpty a = case NE.nonEmpty a of
        Nothing -> Left "Empty list"
        Just a -> pure a

data FromJSONOptions = FromJSONOptions
  { fromJSONEncodeSums :: SumTypeEncoding,
    fromJSONBaseName :: String,
    convertEnum :: String -> String,
    fromJSONOmitNothingFields :: Bool,
    fromJSONFieldLabelModifier :: String -> String,
    fromJSONConstructorTagModifier :: String -> String
  }
  deriving (Generic)

defaultOptions :: FromJSONOptions
defaultOptions = FromJSONOptions TagInField "" id True id id

class SpecifiesFromJSONOptions (a :: [Type]) where
  specifiedFromJSONOptions :: FromJSONOptions

instance SpecifiesFromJSONOptions '[] where
  specifiedFromJSONOptions = defaultOptions

instance
  (SpecifiesFromJSONOptions xs) =>
  SpecifiesFromJSONOptions (OmitNothingFields ': xs)
  where
  specifiedFromJSONOptions = (specifiedFromJSONOptions @xs) {fromJSONOmitNothingFields = True}

instance
  (SpecifiesFromJSONOptions xs) =>
  SpecifiesFromJSONOptions (KeepNothingFields ': xs)
  where
  specifiedFromJSONOptions =
    (specifiedFromJSONOptions @xs) {fromJSONOmitNothingFields = False}

instance
  (StringModifier mod, SpecifiesFromJSONOptions xs) =>
  SpecifiesFromJSONOptions (FieldLabelModifier mod ': xs)
  where
  specifiedFromJSONOptions =
    let rest = specifiedFromJSONOptions @xs
     in rest {fromJSONFieldLabelModifier = fromJSONFieldLabelModifier rest . modifyString (Proxy @mod)}

instance
  (StringModifier mod, SpecifiesFromJSONOptions xs) =>
  SpecifiesFromJSONOptions (ConstructorTagModifier mod ': xs)
  where
  specifiedFromJSONOptions =
    let rest = specifiedFromJSONOptions @xs
     in rest {fromJSONConstructorTagModifier = fromJSONConstructorTagModifier rest . modifyString (Proxy @mod)}

addName :: String -> FromJSONOptions -> FromJSONOptions
addName s d = d {fromJSONBaseName = fromJSONBaseName d <> s}

class GFromJSON v where
  gFromJSON :: (JSONParser f) => FromJSONOptions -> f (v a)

-- | Top-level metadata is ignored.
instance (FromJSON c) => GFromJSON (K1 i c) where
  gFromJSON _ = K1 <$> fromJSON

-- | Datatype metadata: we name the overall datatype with the baseName
-- provided in the options, then serialize the inner information.
instance (GFromJSON f, Datatype t) => GFromJSON (D1 t f) where
  gFromJSON opts = nameParser (T.pack (fromJSONBaseName opts)) $ M1 <$> gFromJSON opts

-- | If we have a constructor with arguments, and those arguments
-- do not have selectors (IE, this is not a record), then we should parse as a tuple.
instance
  {-# OVERLAPPABLE #-}
  (GFromJSONTuple inner, KnownSymbol n) =>
  GFromJSON (C1 (MetaCons n s 'False) inner)
  where
  gFromJSON opts = nameParser objName $ M1 <$> parseTuple (gFromJSONTuple opts)
    where
      objName = T.pack (fromJSONBaseName opts) <> "." <> conName
      conName = T.pack $ symbolVal (Proxy :: Proxy n)

-- | If we have a constructor with arguments, and those arguments
-- do have selectors (IE, this is a record), then we should parse as a record.
instance {-# OVERLAPS #-} forall c i n s. (GFromJSONObject i, KnownSymbol n) => GFromJSON (C1 (MetaCons n s 'True) i) where
  gFromJSON opts = M1 <$> nameParser (T.pack name) (parseObject $ gFromJSONObject opts)
    where
      name = fromJSONBaseName opts <> "." <> symbolVal (Proxy @n)

-- | Special-case: a one-argument constructor with no field selector gets its own parser, skipping the tuple entirely.
instance {-# OVERLAPS #-} (FromJSON inner, KnownSymbol n) => GFromJSON (C1 (MetaCons n s 'False) (S1 (MetaSel Nothing ss su dl) (Rec0 inner))) where
  gFromJSON opts =
    M1 . M1 . K1
      <$> fromJSON
    where
      connName = T.pack $ symbolVal $ Proxy @n

-- | When rendering a sum type, if we have a more complex value (IE, maybe
-- this is a constructor that takes arguments), we want to use whatever
-- sum encoding was provided in the options.
instance {-# OVERLAPPABLE #-} (GFromJSON (C1 t f), Constructor t) => GFromJSON (PartOfSum (C1 t f)) where
  gFromJSON opts = MkPartOfSum <$> encoded
    where
      encoded = case fromJSONEncodeSums opts of
        TagVal -> tagged
        TagInField -> field
      tagged =
        parseObject $
          parseFieldWith @_ @() "tag" (parseTextConstant name)
            *> parseFieldWith "val" (gFromJSON opts)
      field =
        parseObject $
          parseFieldWith name (gFromJSON opts)
      name = T.pack $ fromJSONConstructorTagModifier opts $ conName (undefined :: C1 t f a)
      objName = T.pack (fromJSONBaseName opts <> ".") <> name

instance {-# OVERLAPPABLE #-} (KnownSymbol connName) => GFromJSON (C1 (MetaCons connName dontCare 'False) U1) where
  gFromJSON opts = M1 U1 <$ parseTextConstant constName
    where
      constName = T.pack $ fromJSONConstructorTagModifier opts $ convertEnum opts (symbolVal $ Proxy @connName)

instance {-# OVERLAPS #-} (KnownSymbol connName) => GFromJSON (PartOfSum (C1 (MetaCons connName dontCare 'False) U1)) where
  gFromJSON opts = MkPartOfSum <$> gFromJSON opts

-- | If we can parse both sides of a sum-type, we can parse the entire sum type.
instance {-# OVERLAPS #-} (GFromJSON (PartOfSum l), GFromJSON (PartOfSum r)) => GFromJSON (l :+: r) where
  gFromJSON opts =
    (L1 . getPartOfSum <$> gFromJSON opts) <> (R1 . getPartOfSum <$> gFromJSON opts)

instance {-# OVERLAPS #-} (GFromJSON (PartOfSum l), GFromJSON (PartOfSum r)) => GFromJSON (PartOfSum (l :+: r)) where
  gFromJSON opts =
    MkPartOfSum
      <$> (L1 . getPartOfSum <$> gFromJSON opts) <> (R1 . getPartOfSum <$> gFromJSON opts)

-- | Class that helps us parse JSON objects.
class GFromJSONObject v where
  gFromJSONObject :: (JSONObjectParser f) => FromJSONOptions -> f (v a)

instance GFromJSONObject U1 where
  gFromJSONObject _ = pure U1

instance {-# OVERLAPPABLE #-} (FromJSON c, Selector t) => GFromJSONObject (S1 t (K1 v c)) where
  gFromJSONObject o =
    M1 . K1 <$> parseField (T.pack $ fromJSONFieldLabelModifier o $ selName v)
    where
      v :: M1 S t f a
      v = undefined

instance {-# OVERLAPS #-} (FromJSON c, Selector t) => GFromJSONObject (S1 t (K1 v (Maybe c))) where
  gFromJSONObject o =
    M1 . K1 <$> parse
    where
      parse
        | fromJSONOmitNothingFields o = parseFieldWithDefault field ((Just <$> fromJSON) <> (parseNull $> Nothing)) Nothing
        | otherwise = parseField field
      field = T.pack $ fromJSONFieldLabelModifier o $ selName v
      v :: M1 S t f a
      v = undefined

instance (GFromJSONObject lhs, GFromJSONObject rhs) => GFromJSONObject (lhs :*: rhs) where
  gFromJSONObject o = (:*:) <$> gFromJSONObject o <*> gFromJSONObject o

class GFromJSONTuple v where
  gFromJSONTuple :: (JSONTupleParser f) => FromJSONOptions -> f (v a)

instance (GFromJSONTuple lhs, GFromJSONTuple rhs) => GFromJSONTuple (lhs :*: rhs) where
  gFromJSONTuple o = (:*:) <$> gFromJSONTuple o <*> gFromJSONTuple o

instance (GFromJSON f) => GFromJSONTuple (S1 (MetaSel Nothing su ss ds) f) where
  gFromJSONTuple o = M1 <$> consumeItemWith (gFromJSON o)
