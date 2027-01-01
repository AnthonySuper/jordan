{-# LANGUAGE OverloadedStrings #-}

module Jordan.Zod.AST
  ( ZodNumberKind (..),
    ZodStringFormat (..),
    ZodField (..),
    ZodExpr (..),
    ZodSchema (..),
    ZodDecl (..),
    ZodModule (..),
    parseStringFormat,
    applyFormat,
    applyMinItems,
    applyUniqueItems,
    mkNullable,
    simplifyExpr,
    simplifySchema,
    exprRefs,
  )
where

import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

data ZodNumberKind
  = ZFloat
  | ZInt
  deriving (Show, Eq, Ord)

data ZodStringFormat
  = ZFmtUUID
  | ZFmtDateTime
  | ZFmtDate
  | ZFmtEmail
  | ZFmtURL
  | ZFmtCustom Text
  deriving (Show, Eq, Ord)

data ZodField = ZodField
  { fieldSchema :: ZodExpr,
    fieldOptional :: Bool,
    fieldDescription :: Maybe Text
  }
  deriving (Show, Eq, Ord)

data ZodExpr
  = ZString (Maybe ZodStringFormat)
  | ZNumber ZodNumberKind
  | ZBool
  | ZNull
  | ZNever
  | ZLiteral Text
  | ZEnum [Text]
  | ZArray ZodExpr (Maybe Integer) Bool
  | ZTuple [ZodExpr]
  | ZRecord ZodExpr
  | ZObject (Map Text ZodField)
  | ZNullable ZodExpr
  | ZUnion [ZodExpr]
  | ZDiscriminatedUnion Text [ZodExpr]
  | ZRef Text
  | ZLazy Text
  deriving (Show, Eq, Ord)

data ZodSchema = ZodSchema
  { zodRootName :: Maybe Text,
    zodRootExpr :: ZodExpr,
    zodDefs :: Map Text ZodExpr
  }
  deriving (Show, Eq)

data ZodDecl = ZodDecl
  { declRawName :: Text,
    declSchemaName :: Text,
    declTypeName :: Text,
    declExpr :: ZodExpr,
    declRecursive :: Bool
  }
  deriving (Show, Eq)

newtype ZodModule = ZodModule
  { modDecls :: [ZodDecl]
  }
  deriving (Show, Eq)

parseStringFormat :: Text -> ZodStringFormat
parseStringFormat t = case T.toLower t of
  "uuid" -> ZFmtUUID
  "date-time" -> ZFmtDateTime
  "date" -> ZFmtDate
  "email" -> ZFmtEmail
  "uri" -> ZFmtURL
  "url" -> ZFmtURL
  _ -> ZFmtCustom t

applyFormat :: Text -> ZodExpr -> ZodExpr
applyFormat fmt expr = case expr of
  ZString _ -> ZString (Just (parseStringFormat fmt))
  other -> other

applyMinItems :: Integer -> ZodExpr -> ZodExpr
applyMinItems n expr = case expr of
  ZArray inner prev uniq -> ZArray inner (Just (maybe n (max n) prev)) uniq
  other -> other

applyUniqueItems :: ZodExpr -> ZodExpr
applyUniqueItems expr = case expr of
  ZArray inner mMin _ -> ZArray inner mMin True
  other -> other

mkNullable :: ZodExpr -> ZodExpr
mkNullable ZNull = ZNull
mkNullable (ZNullable inner) = ZNullable inner
mkNullable inner = ZNullable inner

-- | Collect all named schema references occurring anywhere inside an expression.
exprRefs :: ZodExpr -> Set Text
exprRefs = go
  where
    go (ZRef n) = Set.singleton n
    go (ZLazy n) = Set.singleton n
    go (ZArray e _ _) = go e
    go (ZTuple es) = foldMap go es
    go (ZRecord e) = go e
    go (ZObject fs) = foldMap (go . fieldSchema) fs
    go (ZNullable e) = go e
    go (ZUnion es) = foldMap go es
    go (ZDiscriminatedUnion _ es) = foldMap go es
    go _ = Set.empty

simplifySchema :: ZodSchema -> ZodSchema
simplifySchema (ZodSchema rName rExpr defs) =
  let defs1 = Map.map (simplifyExpr defs) defs
      defs2 = Map.map (simplifyExpr defs1) defs1
      rExpr' = simplifyExpr defs2 rExpr
   in ZodSchema rName rExpr' defs2

simplifyExpr :: Map Text ZodExpr -> ZodExpr -> ZodExpr
simplifyExpr defs = go
  where
    go (ZArray e m u) = ZArray (go e) m u
    go (ZTuple es) = ZTuple (map go es)
    go (ZRecord e) = ZRecord (go e)
    go (ZObject fs) = ZObject (Map.map (\f -> f {fieldSchema = go (fieldSchema f)}) fs)
    go (ZNullable e) = mkNullable (go e)
    go (ZDiscriminatedUnion k es) = ZDiscriminatedUnion k (map go es)
    go (ZUnion es) = simplifyUnion defs (map go es)
    go other = other

simplifyUnion :: Map Text ZodExpr -> [ZodExpr] -> ZodExpr
simplifyUnion defs rawBranches =
  let flat = nubOrdPreserving (concatMap flatten rawBranches)
   in case flat of
        [] -> ZNever
        [x] -> x
        xs
          | ZNull `elem` xs ->
              let nonNull = filter (/= ZNull) xs
               in case nonNull of
                    [] -> ZNull
                    ys -> mkNullable (simplifyUnion defs ys)
          | Just lits <- extractAllStringLiterals xs ->
              case nubOrdPreserving lits of
                [] -> ZNever
                [s] -> ZLiteral s
                ss -> ZEnum ss
          | Just (discKey, discArms) <- detectDiscriminatedUnion defs xs ->
              ZDiscriminatedUnion discKey discArms
          | otherwise -> ZUnion xs
  where
    flatten ZNever = []
    flatten (ZUnion ys) = concatMap flatten ys
    flatten y = [y]

extractAllStringLiterals :: [ZodExpr] -> Maybe [Text]
extractAllStringLiterals = fmap concat . traverse go
  where
    go (ZLiteral s) = Just [s]
    go (ZEnum ss) = Just ss
    go _ = Nothing

-- | Detect whether every branch of a union is a tagged object (or a nested
-- discriminated union) sharing a required string-literal discriminator field
-- with unique tag values across all arms.
detectDiscriminatedUnion :: Map Text ZodExpr -> [ZodExpr] -> Maybe (Text, [ZodExpr])
detectDiscriminatedUnion defs branches = do
  branchCands <- traverse (branchCandidates defs Set.empty) branches
  case branchCands of
    [] -> Nothing
    firstCands : restCands ->
      listToMaybe
        [ (propName, allArms)
        | (propName, firstPairs) <- firstCands,
          Just restPairs <- [traverse (lookup propName) restCands],
          let allPairs = firstPairs <> concat restPairs,
          length allPairs >= 2,
          hasUniqueTags (map fst allPairs),
          let allArms = map snd allPairs
        ]
  where
    hasUniqueTags tags = Set.size (Set.fromList tags) == length tags

-- | For a single union branch, return candidate @(discriminatorKey, [(tagValue, objectArmExpr)])@ pairs.
branchCandidates ::
  Map Text ZodExpr ->
  Set Text ->
  ZodExpr ->
  Maybe [(Text, [(Text, ZodExpr)])]
branchCandidates defs visited branch = case branch of
  ZObject fields ->
    Just (objectDiscriminators fields branch)
  ZDiscriminatedUnion key arms -> do
    armCands <- traverse (branchCandidates defs visited) arms
    pairs <- traverse (lookup key) armCands
    Just [(key, concat pairs)]
  ZRef name
    | Set.member name visited -> Nothing
    | otherwise -> do
        target <- Map.lookup name defs
        let visited' = Set.insert name visited
        case target of
          ZObject fields -> Just (objectDiscriminators fields (ZRef name))
          ZDiscriminatedUnion key arms -> do
            armCands <- traverse (branchCandidates defs visited') arms
            pairs <- traverse (lookup key) armCands
            Just [(key, concat pairs)]
          ZUnion subArms -> do
            (key, expanded) <- detectDiscriminatedUnion defs subArms
            armCands <- traverse (branchCandidates defs visited') expanded
            pairs <- traverse (lookup key) armCands
            Just [(key, concat pairs)]
          _ -> Nothing
  _ -> Nothing

objectDiscriminators :: Map Text ZodField -> ZodExpr -> [(Text, [(Text, ZodExpr)])]
objectDiscriminators fields armExpr =
  [ (k, [(tagVal, armExpr)])
  | (k, ZodField (ZLiteral tagVal) False _) <- Map.toList fields
  ]

nubOrdPreserving :: (Ord a) => [a] -> [a]
nubOrdPreserving = snd . foldl' step (Set.empty, [])
  where
    step (seen, acc) x
      | Set.member x seen = (seen, acc)
      | otherwise = (Set.insert x seen, acc <> [x])
