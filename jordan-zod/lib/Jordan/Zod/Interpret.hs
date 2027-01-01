{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Jordan.Zod.Interpret
  ( ZodBuilder (..),
    ZodObjectBuilder (..),
    ZodTupleBuilder (..),
    fromJSONSchema,
    toJSONSchema,
    buildZodSchema,
  )
where

import Data.Functor.Contravariant (Contravariant (..))
import Data.Functor.Contravariant.Divisible (Divisible (..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Jordan.FromJSON.Class
import Jordan.ToJSON.Class
import Jordan.Zod.AST

newtype BuilderM a = BuilderM
  { runBuilderM :: Map Text ZodExpr -> (a, Map Text ZodExpr)
  }

instance Functor BuilderM where
  fmap f (BuilderM g) = BuilderM $ \s ->
    let (a, s') = g s
     in (f a, s')

instance Applicative BuilderM where
  pure a = BuilderM $ \s -> (a, s)
  BuilderM ff <*> BuilderM fa = BuilderM $ \s ->
    let (f, s1) = ff s
        (a, s2) = fa s1
     in (f a, s2)

instance Monad BuilderM where
  BuilderM ma >>= k = BuilderM $ \s ->
    let (a, s1) = ma s
     in runBuilderM (k a) s1

getDefs :: BuilderM (Map Text ZodExpr)
getDefs = BuilderM $ \s -> (s, s)

insertDef :: Text -> ZodExpr -> BuilderM ()
insertDef k v = BuilderM $ \s -> ((), Map.insert k v s)

-- | A phantom-typed builder carrying an optional schema name and a lazy build action.
-- Keeping the name outside 'BuilderM' lets recursive schemas register a placeholder
-- before forcing their body, guaranteeing termination on cyclic types.
data NamedZod = NamedZod
  { nzName :: Maybe Text,
    _nzBuild :: BuilderM ZodExpr
  }

refOrInline :: NamedZod -> BuilderM ZodExpr
refOrInline (NamedZod Nothing build) = build
refOrInline (NamedZod (Just name) build) = do
  defs <- getDefs
  if Map.member name defs
    then pure (ZRef name)
    else do
      insertDef name ZNever
      expr <- build
      insertDef name expr
      pure (ZRef name)

newtype PhantomBuilder r a = PhantomBuilder (BuilderM r)

instance Functor (PhantomBuilder r) where
  fmap _ (PhantomBuilder m) = PhantomBuilder m

instance (Monoid r) => Applicative (PhantomBuilder r) where
  pure _ = PhantomBuilder (pure mempty)
  PhantomBuilder l <*> PhantomBuilder r = PhantomBuilder $ (<>) <$> l <*> r

instance Contravariant (PhantomBuilder r) where
  contramap _ (PhantomBuilder m) = PhantomBuilder m

instance (Monoid r) => Divisible (PhantomBuilder r) where
  divide _ (PhantomBuilder l) (PhantomBuilder r) = PhantomBuilder $ (<>) <$> l <*> r
  conquer = PhantomBuilder (pure mempty)

newtype ZodObjectBuilder a = ZodObjectBuilder
  { getZodObjectBuilder :: BuilderM (Map Text ZodField)
  }
  deriving (Functor, Applicative, Contravariant, Divisible) via (PhantomBuilder (Map Text ZodField))

instance JSONObjectParser ZodObjectBuilder where
  parseFieldWith key p = ZodObjectBuilder $ do
    expr <- refOrInline (getZodBuilder p)
    pure (Map.singleton key (ZodField expr False Nothing))
  parseDescribeFieldWith key desc p = ZodObjectBuilder $ do
    expr <- refOrInline (getZodBuilder p)
    pure (Map.singleton key (ZodField expr False (Just desc)))
  parseFieldWithDefault key p _ = ZodObjectBuilder $ do
    expr <- refOrInline (getZodBuilder p)
    pure (Map.singleton key (ZodField expr True Nothing))
  parseDescribeFieldWithDefault key desc p _ = ZodObjectBuilder $ do
    expr <- refOrInline (getZodBuilder p)
    pure (Map.singleton key (ZodField expr True (Just desc)))

instance JSONObjectSerializer ZodObjectBuilder where
  serializeFieldWith key s = ZodObjectBuilder $ do
    expr <- refOrInline (getZodBuilder s)
    pure (Map.singleton key (ZodField expr False Nothing))
  serializeDescribeFieldWith key desc s = ZodObjectBuilder $ do
    expr <- refOrInline (getZodBuilder s)
    pure (Map.singleton key (ZodField expr False (Just desc)))
  serializeJust key s = ZodObjectBuilder $ do
    expr <- refOrInline (getZodBuilder s)
    pure (Map.singleton key (ZodField expr True Nothing))

newtype ZodTupleBuilder a = ZodTupleBuilder
  { getZodTupleBuilder :: BuilderM [ZodExpr]
  }
  deriving (Functor, Applicative, Contravariant, Divisible) via (PhantomBuilder [ZodExpr])

instance JSONTupleParser ZodTupleBuilder where
  consumeItemWith p = ZodTupleBuilder $ do
    expr <- refOrInline (getZodBuilder p)
    pure [expr]

instance JSONTupleSerializer ZodTupleBuilder where
  serializeItemWith s = ZodTupleBuilder $ do
    expr <- refOrInline (getZodBuilder s)
    pure [expr]

newtype ZodBuilder a = ZodBuilder
  { getZodBuilder :: NamedZod
  }

instance Functor ZodBuilder where
  fmap _ (ZodBuilder nz) = ZodBuilder nz

instance Contravariant ZodBuilder where
  contramap _ (ZodBuilder nz) = ZodBuilder nz

instance Semigroup (ZodBuilder a) where
  ZodBuilder l <> ZodBuilder r = ZodBuilder $ NamedZod Nothing $ do
    le <- refOrInline l
    re <- refOrInline r
    pure (ZUnion [le, re])

instance Monoid (ZodBuilder a) where
  mempty = ZodBuilder (NamedZod Nothing (pure ZNever))

instance Selectable ZodBuilder where
  giveUp _ = mempty
  select _ (ZodBuilder l) (ZodBuilder r) = ZodBuilder l <> ZodBuilder r

unnamed :: ZodExpr -> ZodBuilder a
unnamed expr = ZodBuilder (NamedZod Nothing (pure expr))

mapExpr :: (ZodExpr -> ZodExpr) -> ZodBuilder a -> ZodBuilder a
mapExpr f (ZodBuilder (NamedZod name build)) = ZodBuilder (NamedZod name (f <$> build))

instance JSONParser ZodBuilder where
  parseObject obj = ZodBuilder $ NamedZod Nothing $ ZObject <$> getZodObjectBuilder obj
  parseDictionary inner = ZodBuilder $ NamedZod Nothing $ ZRecord <$> refOrInline (getZodBuilder inner)
  parseText = unnamed (ZString Nothing)
  parseTextConstant t = unnamed (ZLiteral t)
  parseTuple tup = ZodBuilder $ NamedZod Nothing $ ZTuple <$> getZodTupleBuilder tup
  parseArray = parseArrayWith fromJSON
  parseArrayWith inner = ZodBuilder $ NamedZod Nothing $ do
    e <- refOrInline (getZodBuilder inner)
    pure (ZArray e Nothing False)
  parseNumber = unnamed (ZNumber ZFloat)
  parseInteger = unnamed (ZNumber ZInt)
  parseBoundedInteger = unnamed (ZNumber ZInt)
  parseInt = unnamed (ZNumber ZInt)
  parseDouble = unnamed (ZNumber ZFloat)
  parseFloat = unnamed (ZNumber ZFloat)
  parseNull = unnamed ZNull
  parseBool = unnamed ZBool
  validateJSON (ZodBuilder nz) = ZodBuilder nz
  nameParser name (ZodBuilder (NamedZod _ build)) = ZodBuilder (NamedZod (Just name) build)
  addFormat fmt = mapExpr (applyFormat fmt)
  addUniqueItems = mapExpr applyUniqueItems
  addMinItems n = mapExpr (applyMinItems n)

instance JSONSerializer ZodBuilder where
  serializeObject obj = ZodBuilder $ NamedZod Nothing $ ZObject <$> getZodObjectBuilder obj
  serializeDictionary inner = ZodBuilder $ NamedZod Nothing $ ZRecord <$> refOrInline (getZodBuilder inner)
  serializeText = unnamed (ZString Nothing)
  serializeTextConstant t = unnamed (ZLiteral t)
  serializeNull = unnamed ZNull
  serializeNumber = unnamed (ZNumber ZFloat)
  serializeInt = unnamed (ZNumber ZInt)
  serializeInt8 = unnamed (ZNumber ZInt)
  serializeInt16 = unnamed (ZNumber ZInt)
  serializeInt32 = unnamed (ZNumber ZInt)
  serializeInt64 = unnamed (ZNumber ZInt)
  serializeWord = unnamed (ZNumber ZInt)
  serializeWord8 = unnamed (ZNumber ZInt)
  serializeWord16 = unnamed (ZNumber ZInt)
  serializeWord32 = unnamed (ZNumber ZInt)
  serializeWord64 = unnamed (ZNumber ZInt)
  serializeInteger = unnamed (ZNumber ZInt)
  serializeFloat = unnamed (ZNumber ZFloat)
  serializeDouble = unnamed (ZNumber ZFloat)
  serializeBool = unnamed ZBool
  serializeTuple tup = ZodBuilder $ NamedZod Nothing $ ZTuple <$> getZodTupleBuilder tup
  serializeArray :: forall a. (ToJSON a) => ZodBuilder [a]
  serializeArray = ZodBuilder $ NamedZod Nothing $ do
    e <- refOrInline (getZodBuilder (toJSON :: ZodBuilder a))
    pure (ZArray e Nothing False)
  nameSerializer name (ZodBuilder (NamedZod _ build)) = ZodBuilder (NamedZod (Just name) build)
  addSerializerFormat fmt = mapExpr (applyFormat fmt)
  addSerializerUniqueItems = mapExpr applyUniqueItems
  addSerializerMinItems n = mapExpr (applyMinItems n)

buildZodSchema :: ZodBuilder a -> ZodSchema
buildZodSchema (ZodBuilder nz) =
  let (rootExpr, defs) = runBuilderM (refOrInline nz) Map.empty
   in simplifySchema (ZodSchema (nzName nz) rootExpr defs)

fromJSONSchema :: forall a. (FromJSON a) => Proxy a -> ZodSchema
fromJSONSchema _ = buildZodSchema (fromJSON :: ZodBuilder a)

toJSONSchema :: forall a. (ToJSON a) => Proxy a -> ZodSchema
toJSONSchema _ = buildZodSchema (toJSON :: ZodBuilder a)
