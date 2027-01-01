{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Zod v4 AST and pure translator from 'Jordan.Schema.JordanSchema'.
module Jordan.Zod.AST
  ( ZodNumberKind (..),
    ZodStringFormat (..),
    ZodField (..),
    ZodExpr (..),
    ZodSchema (..),
    ZodBundle (..),
    ZodDecl (..),
    ZodModule (..),
    fromJordanSchema,
    translateTypeDef,
    zodExprRefs,
    zodSchema,
    zodNamedSchema,
  )
where

import Data.List (nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Jordan.Schema
  ( DiscriminatorInfo (..),
    JordanSchema (..),
    SchemaField (..),
    TypeDefinition (..),
    collapseStringEnum,
    inferDiscriminator,
    splitNullable,
  )

data ZodNumberKind
  = ZFloat
  | ZInt
  | ZInt32
  deriving (Show, Eq, Ord, Generic)

data ZodStringFormat
  = ZUUID
  | ZDateTime
  | ZDate
  | ZTime
  | ZEmail
  | ZUrl
  | ZIPv4
  | ZIPv6
  deriving (Show, Eq, Ord, Generic)

data ZodField = ZodField
  { zFieldExpr :: ZodExpr,
    zFieldOptional :: Bool,
    zFieldDescription :: Maybe Text
  }
  deriving (Show, Eq, Ord, Generic)

data ZodExpr
  = ZString (Maybe ZodStringFormat)
  | ZNumber ZodNumberKind
  | ZBoolean
  | ZNull
  | ZNever
  | ZLiteral Text
  | ZEnum [Text]
  | ZArray
      { zArrayItem :: ZodExpr,
        zArrayMinItems :: Maybe Integer,
        zArrayUniqueItems :: Bool
      }
  | ZTuple [ZodExpr]
  | ZRecord ZodExpr
  | ZObject (Map Text ZodField)
  | ZUnion [ZodExpr]
  | ZDiscriminatedUnion Text [ZodExpr]
  | ZNullable ZodExpr
  | ZRef Text
  deriving (Show, Eq, Ord, Generic)

data ZodSchema = ZodSchema
  { zodSchemaName :: Maybe Text,
    zodSchemaRoot :: ZodExpr,
    zodSchemaDefs :: Map Text ZodExpr
  }
  deriving (Show, Eq, Ord, Generic)

data ZodBundle = ZodBundle
  { zodBundleRoots :: Set Text,
    zodBundleUnnamedRoots :: [ZodExpr],
    zodBundleDefs :: Map Text ZodExpr
  }
  deriving (Show, Eq, Ord, Generic)

instance Semigroup ZodBundle where
  ZodBundle r1 u1 d1 <> ZodBundle r2 u2 d2 =
    ZodBundle (Set.union r1 r2) (u1 <> u2) (Map.union d1 d2)

instance Monoid ZodBundle where
  mempty = ZodBundle Set.empty [] Map.empty

zodSchema :: ZodSchema -> ZodBundle
zodSchema (ZodSchema mName rootExpr defs) = case mName of
  Just n ->
    let defs' = if Map.member n defs then defs else Map.insert n rootExpr defs
     in ZodBundle (Set.singleton n) [] defs'
  Nothing ->
    ZodBundle Set.empty [rootExpr] defs

zodNamedSchema :: Text -> ZodSchema -> ZodBundle
zodNamedSchema name (ZodSchema mOrigName rootExpr defs)
  | mOrigName == Just name && Map.member name defs =
      ZodBundle (Set.singleton name) [] defs
  | not (Map.member name defs) =
      ZodBundle (Set.singleton name) [] (Map.insert name rootExpr defs)
  | otherwise =
      let depKey = pickFresh (name <> "_dep") defs
          renamedDefs =
            Map.map (renameZodRef name depKey) $
              case Map.lookup name defs of
                Nothing -> defs
                Just depExpr -> Map.insert depKey depExpr (Map.delete name defs)
          renamedRoot = renameZodRef name depKey rootExpr
       in ZodBundle (Set.singleton name) [] (Map.insert name renamedRoot renamedDefs)
  where
    pickFresh base m
      | not (Map.member base m) = base
      | otherwise = go (2 :: Int)
      where
        go i =
          let cand = base <> T.pack (show i)
           in if Map.member cand m then go (i + 1) else cand

renameZodRef :: Text -> Text -> ZodExpr -> ZodExpr
renameZodRef old new = go
  where
    go = \case
      ZString fmt -> ZString fmt
      ZNumber k -> ZNumber k
      ZBoolean -> ZBoolean
      ZNull -> ZNull
      ZNever -> ZNever
      ZLiteral t -> ZLiteral t
      ZEnum ls -> ZEnum ls
      ZArray item minI uniq -> ZArray (go item) minI uniq
      ZTuple items -> ZTuple (map go items)
      ZRecord v -> ZRecord (go v)
      ZObject fields -> ZObject (Map.map (\f -> f {zFieldExpr = go (zFieldExpr f)}) fields)
      ZUnion bs -> ZUnion (map go bs)
      ZDiscriminatedUnion p bs -> ZDiscriminatedUnion p (map go bs)
      ZNullable inner -> ZNullable (go inner)
      ZRef r -> ZRef (if r == old then new else r)

data ZodDecl = ZodDecl
  { zodDeclRawName :: Text,
    zodDeclTypeName :: Text,
    zodDeclSchemaName :: Text,
    zodDeclExpr :: ZodExpr,
    zodDeclIsNamed :: Bool,
    zodDeclCyclicPeers :: Set Text,
    zodDeclDeclaredBefore :: Set Text
  }
  deriving (Show, Eq, Ord, Generic)

newtype ZodModule = ZodModule
  { zodModuleDecls :: [ZodDecl]
  }
  deriving (Show, Eq, Ord, Generic)

-- | Translate a 'JordanSchema' into a 'ZodSchema'.
fromJordanSchema :: JordanSchema -> ZodSchema
fromJordanSchema (JordanSchema mName root defs) =
  ZodSchema
    { zodSchemaName = mName,
      zodSchemaRoot = translateTypeDef defs root,
      zodSchemaDefs = Map.map (translateTypeDef defs) defs
    }

-- | Translate a single 'TypeDefinition' using the schema's definition map for
-- discriminator inference.
translateTypeDef :: Map Text TypeDefinition -> TypeDefinition -> ZodExpr
translateTypeDef defs = go
  where
    go = \case
      JordanString -> ZString Nothing
      JordanNum -> ZNumber ZFloat
      JordanInt -> ZNumber ZInt
      JordanBool -> ZBoolean
      JordanNull -> ZNull
      JordanEmpty -> ZNever
      JordanLiteral t -> ZLiteral t
      JordanRef r -> ZRef r
      JordanDictionary v -> ZRecord (go v)
      JordanArray item minI uniq -> ZArray (go item) minI uniq
      JordanTuple items -> ZTuple (map go items)
      JordanObject fields ->
        ZObject $
          Map.map
            (\(SchemaField ty req desc) -> ZodField (go ty) (not req) desc)
            fields
      JordanFormatted fmt inner -> translateFormatted fmt inner
      JordanOneOf branches -> translateOneOf branches

    translateFormatted fmt inner = case (fmt, inner) of
      ("uuid", JordanString) -> ZString (Just ZUUID)
      ("date-time", JordanString) -> ZString (Just ZDateTime)
      ("date", JordanString) -> ZString (Just ZDate)
      ("time", JordanString) -> ZString (Just ZTime)
      ("email", JordanString) -> ZString (Just ZEmail)
      ("uri", JordanString) -> ZString (Just ZUrl)
      ("url", JordanString) -> ZString (Just ZUrl)
      ("ipv4", JordanString) -> ZString (Just ZIPv4)
      ("ipv6", JordanString) -> ZString (Just ZIPv6)
      ("int32", JordanInt) -> ZNumber ZInt32
      ("int64", JordanInt) -> ZNumber ZInt
      ("float", JordanNum) -> ZNumber ZFloat
      ("double", JordanNum) -> ZNumber ZFloat
      (_, rest) -> go rest

    translateOneOf rawBranches =
      let flat = filter (/= JordanEmpty) (flattenOneOf rawBranches)
          (isNull, nonNull) = splitNullable flat
          wrapNull expr = if isNull then ZNullable expr else expr
       in case nonNull of
            [] -> ZNever
            [single] -> wrapNull (go single)
            many ->
              wrapNull $
                case collapseStringEnum many of
                  Just [singleLit] -> ZLiteral singleLit
                  Just lits -> ZEnum lits
                  Nothing ->
                    case inferDiscriminator defs many of
                      Just (DiscriminatorInfo prop mapping) ->
                        ZDiscriminatedUnion prop (map ZRef (nub (map snd mapping)))
                      Nothing -> ZUnion (nub (map go many))

    flattenOneOf = concatMap $ \case
      JordanOneOf xs -> flattenOneOf xs
      x -> [x]

-- | All raw reference names directly occurring in a 'ZodExpr'.
zodExprRefs :: ZodExpr -> Set Text
zodExprRefs = \case
  ZString _ -> Set.empty
  ZNumber _ -> Set.empty
  ZBoolean -> Set.empty
  ZNull -> Set.empty
  ZNever -> Set.empty
  ZLiteral _ -> Set.empty
  ZEnum _ -> Set.empty
  ZArray item _ _ -> zodExprRefs item
  ZTuple items -> Set.unions (map zodExprRefs items)
  ZRecord v -> zodExprRefs v
  ZObject fields -> Set.unions (map (zodExprRefs . zFieldExpr) (Map.elems fields))
  ZUnion bs -> Set.unions (map zodExprRefs bs)
  ZDiscriminatedUnion _ bs -> Set.unions (map zodExprRefs bs)
  ZNullable inner -> zodExprRefs inner
  ZRef r -> Set.singleton r
