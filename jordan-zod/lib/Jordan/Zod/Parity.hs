{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Jordan.Zod.Parity
  ( ParityOptions (..),
    defaultParityOptions,
    strictParityOptions,
    PathStep (..),
    DiffPath,
    DiffKind (..),
    SchemaDiff (..),
    checkSchemas,
    checkSchemaParity,
    checkSchemaParityWith,
    bidirectionalZod,
    bidirectionalZodWith,
    renderBidirectional,
    renderBidirectionalWith,
    renderSchemaDiff,
    renderSchemaDiffs,
  )
where

import Data.List (foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Jordan.FromJSON.Class (FromJSON)
import Jordan.ToJSON.Class (ToJSON)
import Jordan.Zod.AST
import Jordan.Zod.Interpret (fromJSONSchema, toJSONSchema)
import Jordan.Zod.Render (renderZodSchema)

-- | Controls how 'checkSchemaParityWith' treats known asymmetries between
-- 'FromJSON' and 'ToJSON'.
newtype ParityOptions = ParityOptions
  { -- | When 'True', an optional field that 'FromJSON' accepts as @T | null@
    -- (Jordan's default @OmitNothingFields@ behavior) matches an optional field
    -- that 'ToJSON' serializes as @T@ (omitting @Nothing@). The reverse
    -- direction ('ToJSON' emitting @null@ when 'FromJSON' rejects it) is always
    -- flagged as a mismatch.
    parityAllowOptionalNull :: Bool
  }
  deriving (Show, Eq)

defaultParityOptions :: ParityOptions
defaultParityOptions = ParityOptions {parityAllowOptionalNull = True}

strictParityOptions :: ParityOptions
strictParityOptions = ParityOptions {parityAllowOptionalNull = False}

data PathStep
  = PathField Text
  | PathArrayItem
  | PathTupleItem Int
  | PathRecordValue
  | PathNullable
  | PathUnionArm Int
  deriving (Show, Eq, Ord)

type DiffPath = [PathStep]

data DiffKind
  = MissingInToJSON Text ZodField
  | MissingInFromJSON Text ZodField
  | FieldOptionalityMismatch
      { mismatchField :: Text,
        fromOptional :: Bool,
        toOptional :: Bool
      }
  | TypeMismatch
      { fromExpr :: ZodExpr,
        toExpr :: ZodExpr
      }
  | FormatMismatch
      { fromFormat :: Maybe ZodStringFormat,
        toFormat :: Maybe ZodStringFormat
      }
  | ArrayConstraintMismatch
      { fromMinItems :: Maybe Integer,
        toMinItems :: Maybe Integer,
        fromUniqueItems :: Bool,
        toUniqueItems :: Bool
      }
  | TupleLengthMismatch
      { fromLength :: Int,
        toLength :: Int
      }
  | EnumValuesMismatch
      { onlyInFrom :: Set Text,
        onlyInTo :: Set Text
      }
  | UnionBranchesMismatch
      { fromOnlyBranches :: [ZodExpr],
        toOnlyBranches :: [ZodExpr]
      }
  deriving (Show, Eq)

data SchemaDiff = SchemaDiff
  { diffPath :: DiffPath,
    diffKind :: DiffKind
  }
  deriving (Show, Eq)

data CmpEnv = CmpEnv
  { cmpOpts :: ParityOptions,
    cmpFromDefs :: Map Text ZodExpr,
    cmpToDefs :: Map Text ZodExpr
  }

data Visited = Visited
  { visPairs :: Set (Text, Text),
    visLeft :: Set Text,
    visRight :: Set Text
  }

emptyVisited :: Visited
emptyVisited = Visited Set.empty Set.empty Set.empty

-- | Check structural parity between a 'FromJSON' schema and a 'ToJSON' schema
-- (modulo @validateJSON@). On success returns the simplified 'FromJSON' schema.
checkSchemas :: ParityOptions -> ZodSchema -> ZodSchema -> Either [SchemaDiff] ZodSchema
checkSchemas opts fromS toS =
  let env = CmpEnv opts (zodDefs fromS) (zodDefs toS)
      diffs = compareExprs env emptyVisited [] (zodRootExpr fromS) (zodRootExpr toS)
   in if null diffs
        then Right fromS
        else Left diffs

checkSchemaParity :: forall a. (FromJSON a, ToJSON a) => Proxy a -> Either [SchemaDiff] ZodSchema
checkSchemaParity = checkSchemaParityWith defaultParityOptions

checkSchemaParityWith :: forall a. (FromJSON a, ToJSON a) => ParityOptions -> Proxy a -> Either [SchemaDiff] ZodSchema
checkSchemaParityWith opts p = checkSchemas opts (fromJSONSchema p) (toJSONSchema p)

-- | Verify that @FromJSON a@ and @ToJSON a@ describe the same wire schema and
-- return the resulting 'ZodSchema'.
bidirectionalZod :: forall a. (FromJSON a, ToJSON a) => Proxy a -> Either [SchemaDiff] ZodSchema
bidirectionalZod = checkSchemaParity

bidirectionalZodWith :: forall a. (FromJSON a, ToJSON a) => ParityOptions -> Proxy a -> Either [SchemaDiff] ZodSchema
bidirectionalZodWith = checkSchemaParityWith

renderBidirectional :: forall a. (FromJSON a, ToJSON a) => Proxy a -> Either [SchemaDiff] Text
renderBidirectional = fmap renderZodSchema . bidirectionalZod

renderBidirectionalWith :: forall a. (FromJSON a, ToJSON a) => ParityOptions -> Proxy a -> Either [SchemaDiff] Text
renderBidirectionalWith opts = fmap renderZodSchema . bidirectionalZodWith opts

compareExprs :: CmpEnv -> Visited -> DiffPath -> ZodExpr -> ZodExpr -> [SchemaDiff]
compareExprs env vis path lhs rhs = case (lhs, rhs) of
  (ZLazy fn, r) -> compareExprs env vis path (ZRef fn) r
  (l, ZLazy tn) -> compareExprs env vis path l (ZRef tn)
  (ZRef fn, ZRef tn)
    | Set.member (fn, tn) (visPairs vis) -> []
    | otherwise ->
        case (Map.lookup fn (cmpFromDefs env), Map.lookup tn (cmpToDefs env)) of
          (Just fe, Just te) ->
            let vis' = vis {visPairs = Set.insert (fn, tn) (visPairs vis)}
             in compareExprs env vis' path fe te
          _ -> [SchemaDiff path (TypeMismatch lhs rhs)]
  (ZRef fn, r)
    | Set.member fn (visLeft vis) -> [SchemaDiff path (TypeMismatch lhs rhs)]
    | otherwise ->
        case Map.lookup fn (cmpFromDefs env) of
          Just fe ->
            let vis' = vis {visLeft = Set.insert fn (visLeft vis)}
             in compareExprs env vis' path fe r
          Nothing -> [SchemaDiff path (TypeMismatch lhs rhs)]
  (l, ZRef tn)
    | Set.member tn (visRight vis) -> [SchemaDiff path (TypeMismatch lhs rhs)]
    | otherwise ->
        case Map.lookup tn (cmpToDefs env) of
          Just te ->
            let vis' = vis {visRight = Set.insert tn (visRight vis)}
             in compareExprs env vis' path l te
          Nothing -> [SchemaDiff path (TypeMismatch lhs rhs)]
  (ZString fFmt, ZString tFmt)
    | fFmt == tFmt -> []
    | otherwise -> [SchemaDiff path (FormatMismatch fFmt tFmt)]
  (ZNumber fk, ZNumber tk)
    | fk == tk -> []
    | otherwise -> [SchemaDiff path (TypeMismatch lhs rhs)]
  (ZBool, ZBool) -> []
  (ZNull, ZNull) -> []
  (ZNever, ZNever) -> []
  (ZLiteral f, ZLiteral t)
    | f == t -> []
    | otherwise -> [SchemaDiff path (TypeMismatch lhs rhs)]
  (ZEnum fs, ZEnum ts) ->
    compareEnumSets path (Set.fromList fs) (Set.fromList ts)
  (ZLiteral f, ZEnum ts) ->
    compareEnumSets path (Set.singleton f) (Set.fromList ts)
  (ZEnum fs, ZLiteral t) ->
    compareEnumSets path (Set.fromList fs) (Set.singleton t)
  (ZArray fe fMin fUniq, ZArray te tMin tUniq) ->
    let constraintDiff =
          [ SchemaDiff path (ArrayConstraintMismatch fMin tMin fUniq tUniq)
          | fMin /= tMin || fUniq /= tUniq
          ]
     in constraintDiff <> compareExprs env vis (path <> [PathArrayItem]) fe te
  (ZTuple fs, ZTuple ts)
    | length fs /= length ts -> [SchemaDiff path (TupleLengthMismatch (length fs) (length ts))]
    | otherwise ->
        concat
          [ compareExprs env vis (path <> [PathTupleItem i]) f t
          | (i, (f, t)) <- zip [0 :: Int ..] (zip fs ts)
          ]
  (ZRecord fe, ZRecord te) ->
    compareExprs env vis (path <> [PathRecordValue]) fe te
  (ZObject fFields, ZObject tFields) ->
    compareObjects env vis path fFields tFields
  (ZNullable fe, ZNullable te) ->
    compareExprs env vis (path <> [PathNullable]) fe te
  (ZUnion fs, ZUnion ts) ->
    compareUnionArms env vis path fs ts
  (ZDiscriminatedUnion _ fs, ZDiscriminatedUnion _ ts) ->
    compareUnionArms env vis path fs ts
  (ZDiscriminatedUnion _ fs, ZUnion ts) ->
    compareUnionArms env vis path fs ts
  (ZUnion fs, ZDiscriminatedUnion _ ts) ->
    compareUnionArms env vis path fs ts
  _ -> [SchemaDiff path (TypeMismatch lhs rhs)]

compareEnumSets :: DiffPath -> Set Text -> Set Text -> [SchemaDiff]
compareEnumSets path fSet tSet
  | fSet == tSet = []
  | otherwise =
      [ SchemaDiff
          path
          ( EnumValuesMismatch
              { onlyInFrom = Set.difference fSet tSet,
                onlyInTo = Set.difference tSet fSet
              }
          )
      ]

compareObjects ::
  CmpEnv ->
  Visited ->
  DiffPath ->
  Map Text ZodField ->
  Map Text ZodField ->
  [SchemaDiff]
compareObjects env vis path fFields tFields =
  let allKeys = Set.toAscList (Set.union (Map.keysSet fFields) (Map.keysSet tFields))
   in concatMap checkKey allKeys
  where
    checkKey k = case (Map.lookup k fFields, Map.lookup k tFields) of
      (Just ff, Nothing) -> [SchemaDiff path (MissingInToJSON k ff)]
      (Nothing, Just tf) -> [SchemaDiff path (MissingInFromJSON k tf)]
      (Just ff, Just tf) ->
        let optDiff =
              [ SchemaDiff path (FieldOptionalityMismatch k (fieldOptional ff) (fieldOptional tf))
              | fieldOptional ff /= fieldOptional tf
              ]
            fieldPath = path <> [PathField k]
            exprDiffs = case (fieldOptional ff, fieldOptional tf, fieldSchema ff, fieldSchema tf) of
              (True, True, ZNullable fInner, tExpr)
                | parityAllowOptionalNull (cmpOpts env) && not (isNullable tExpr) ->
                    compareExprs env vis fieldPath fInner tExpr
              _ -> compareExprs env vis fieldPath (fieldSchema ff) (fieldSchema tf)
         in optDiff <> exprDiffs
      (Nothing, Nothing) -> []

    isNullable (ZNullable _) = True
    isNullable _ = False

-- | Compare two unions up to branch reordering and structural equivalence of arms.
compareUnionArms :: CmpEnv -> Visited -> DiffPath -> [ZodExpr] -> [ZodExpr] -> [SchemaDiff]
compareUnionArms env vis path fArms tArms =
  let (unmatchedF, remainingT) = foldl' matchOne ([], tArms) fArms
   in if null unmatchedF && null remainingT
        then []
        else [SchemaDiff path (UnionBranchesMismatch (reverse unmatchedF) remainingT)]
  where
    matchOne (unmatched, availT) f =
      case pickMatch f availT of
        Just availT' -> (unmatched, availT')
        Nothing -> (f : unmatched, availT)

    pickMatch _ [] = Nothing
    pickMatch f (t : ts)
      | null (compareExprs env vis path f t) = Just ts
      | otherwise = (t :) <$> pickMatch f ts

renderSchemaDiffs :: [SchemaDiff] -> Text
renderSchemaDiffs = T.intercalate "\n" . map renderSchemaDiff

renderSchemaDiff :: SchemaDiff -> Text
renderSchemaDiff (SchemaDiff path kind) =
  let loc = if null path then "<root>" else T.intercalate "." (map renderStep path)
   in loc <> ": " <> renderKind kind
  where
    renderStep (PathField k) = k
    renderStep PathArrayItem = "[]"
    renderStep (PathTupleItem i) = "[" <> T.pack (show i) <> "]"
    renderStep PathRecordValue = "<record>"
    renderStep PathNullable = "<nullable>"
    renderStep (PathUnionArm i) = "<arm " <> T.pack (show i) <> ">"

    renderKind (MissingInToJSON k _) =
      "field \"" <> k <> "\" is parsed by FromJSON but missing in ToJSON"
    renderKind (MissingInFromJSON k _) =
      "field \"" <> k <> "\" is serialized by ToJSON but missing in FromJSON"
    renderKind (FieldOptionalityMismatch k fOpt tOpt) =
      "field \""
        <> k
        <> "\" optionality mismatch (FromJSON optional="
        <> T.pack (show fOpt)
        <> ", ToJSON optional="
        <> T.pack (show tOpt)
        <> ")"
    renderKind (TypeMismatch f t) =
      "type mismatch (FromJSON: " <> T.pack (show f) <> ", ToJSON: " <> T.pack (show t) <> ")"
    renderKind (FormatMismatch f t) =
      "string format mismatch (FromJSON: " <> T.pack (show f) <> ", ToJSON: " <> T.pack (show t) <> ")"
    renderKind (ArrayConstraintMismatch fMin tMin fUniq tUniq) =
      "array constraint mismatch (FromJSON min="
        <> T.pack (show fMin)
        <> " unique="
        <> T.pack (show fUniq)
        <> ", ToJSON min="
        <> T.pack (show tMin)
        <> " unique="
        <> T.pack (show tUniq)
        <> ")"
    renderKind (TupleLengthMismatch fl tl) =
      "tuple length mismatch (FromJSON: " <> T.pack (show fl) <> ", ToJSON: " <> T.pack (show tl) <> ")"
    renderKind (EnumValuesMismatch onlyF onlyT) =
      "enum mismatch (only in FromJSON: "
        <> T.pack (show (Set.toList onlyF))
        <> ", only in ToJSON: "
        <> T.pack (show (Set.toList onlyT))
        <> ")"
    renderKind (UnionBranchesMismatch onlyF onlyT) =
      "union branches mismatch (unmatched FromJSON: "
        <> T.pack (show onlyF)
        <> ", unmatched ToJSON: "
        <> T.pack (show onlyT)
        <> ")"
