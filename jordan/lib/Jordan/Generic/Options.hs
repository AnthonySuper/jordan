{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Jordan.Generic.Options where

import Data.Char (isLower, isUpper, toLower, toUpper)
import Data.Coerce
import Data.Kind (Type)
import Data.List (stripPrefix)
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import qualified Data.Text as T
import Data.Type.Bool
import Data.Typeable (TypeRep, splitTyConApp, tyConModule, tyConName)
import GHC.Exts (Constraint)
import GHC.Generics
import GHC.TypeLits

type Representational (f :: Type -> Type) =
  (forall a b. (Coercible a b) => Coercible (f a) (f b) :: Constraint)

data SumTypeEncoding
  = TagVal
  | TagInField
  deriving (Show, Read, Eq, Ord, Bounded, Enum, Generic)

type family AllNullary cons where
  AllNullary (C1 ('MetaCons _ _ 'False) (S1 ('MetaSel 'Nothing _ _ _) U1)) = True
  AllNullary (a :+: b) = AllNullary a && AllNullary b
  AllNullary _ = False

newtype PartOfSum f a = MkPartOfSum {getPartOfSum :: f a}
  deriving (Show, Read, Eq, Ord, Generic)

-- | A newtype wrapper, designed to make it easier to derive ToJSON and FromJSON instances.
-- The API of abstract JSON serializing is awkward due to the somewhat bad ergonomics of the
-- 'Data.Functor.Contravariant.Divisible.Divisible' and (especially)
-- 'Data.Functor.Contravariant.Divisible.Decidable' typeclasses.
--
-- In general, using @ -XDerivingVia @, @ -XDeriveGeneric @, @ -XDataKinds @ and this wrapper will make your life much easier.
-- Unfortunately, due to a weird GHC quirk, you also need @ -XDerivingVia @.
--
-- That is, the following won't work, complaining about role errors:
--
-- @
--  data PersonFilter = PersonFilter { filterFirstName :: Maybe Text, filterLastName :: Maybe Text }
--    deriving (Show, Generic)
--    deriving (ToJSON, FromJSON) via (WithOptions '[KeepNothingFields] PersonFilter)
-- @
--
-- But this will:
--
-- @
--  data PersonFilter = PersonFilter { filterFirstName :: Maybe Text, filterLastName :: Maybe Text }
--    deriving (Show, Generic)
--
--  deriving via (WithOptions '[KeepNothingFields] PersonFilter) instance (ToJSON PersonFilter)
--  deriving via (WithOptions '[KeepNothingFields] PersonFilter) instance (FromJSON PersonFilter)
-- @
newtype WithOptions (options :: [Type]) a = WithOptions {getWithOptions :: a}
  deriving (Show, Eq, Ord)

-- | Newtype for use with GeneralizedNewtypeDeriving.
-- Will have us omit Nothing fields for parsing and serializing.
data OmitNothingFields = OmitNothingFields

-- | Keep nothing fields.
-- Will have us omit @ null @ when serializing Maybe types.
data KeepNothingFields = KeepNothingFields

-- | Type-level option specifying a 'StringModifier' for record field labels.
data FieldLabelModifier (mod :: Type)

-- | Type-level option specifying a 'StringModifier' for constructor tags and enum names.
data ConstructorTagModifier (mod :: Type)

-- | Typeclass for type-level string transformations usable with
-- 'FieldLabelModifier' and 'ConstructorTagModifier'.
class StringModifier (mod :: Type) where
  modifyString :: Proxy mod -> String -> String

-- | Convert camelCase or PascalCase to @snake_case@.
data SnakeCase

instance StringModifier SnakeCase where
  modifyString _ = camelTo2 '_'

-- | Convert camelCase or PascalCase to @kebab-case@.
data KebabCase

instance StringModifier KebabCase where
  modifyString _ = camelTo2 '-'

-- | Lowercase the first character of a name.
data LowerFirst

instance StringModifier LowerFirst where
  modifyString _ [] = []
  modifyString _ (c : cs) = toLower c : cs

-- | Uppercase the first character of a name.
data UpperFirst

instance StringModifier UpperFirst where
  modifyString _ [] = []
  modifyString _ (c : cs) = toUpper c : cs

-- | Lowercase all characters of a name.
data LowerCase

instance StringModifier LowerCase where
  modifyString _ = map toLower

-- | Uppercase all characters of a name.
data UpperCase

instance StringModifier UpperCase where
  modifyString _ = map toUpper

-- | Strip a literal prefix if present; otherwise leave the string unchanged.
data DropPrefix (prefix :: Symbol)

instance (KnownSymbol prefix) => StringModifier (DropPrefix prefix) where
  modifyString _ s = fromMaybe s (stripPrefix (symbolVal (Proxy @prefix)) s)

-- | Drop the first @n@ characters from a name.
data DropN (n :: Nat)

instance (KnownNat n) => StringModifier (DropN n) where
  modifyString _ = drop (fromIntegral (natVal (Proxy @n)))

-- | Apply the first modifier, then the second modifier.
data ComposeModifier (first :: Type) (second :: Type)

instance (StringModifier first, StringModifier second) => StringModifier (ComposeModifier first second) where
  modifyString _ = modifyString (Proxy @second) . modifyString (Proxy @first)

-- | Convert a camelCase or PascalCase identifier to a delimiter-separated
-- lowercase identifier (e.g., @camelTo2 '_' "myHTTPField" == "my_http_field"@).
camelTo2 :: Char -> String -> String
camelTo2 c = map toLower . go2 . go1
  where
    go1 "" = ""
    go1 (x : u : l : xs)
      | x /= c && isUpper u && isLower l = x : c : u : l : go1 xs
    go1 (x : xs) = x : go1 xs

    go2 "" = ""
    go2 (l : u : xs)
      | isLower l && isUpper u = l : c : u : go2 xs
    go2 (x : xs) = x : go2 xs

fullyQualifyName ::
  TypeRep ->
  Text
fullyQualifyName tr =
  case splitTyConApp tr of
    (tc, []) -> baseName tc
    (tc, args) -> baseName tc <> "(" <> T.intercalate "," (fullyQualifyName <$> args) <> ")"
  where
    baseName tc = T.pack (tyConModule tc <> "." <> tyConName tc)
