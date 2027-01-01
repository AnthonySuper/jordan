{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Core schema intermediate representation for Jordan.
--
-- Interprets both 'JSONParser' and 'JSONSerializer' into a single
-- dependency-light AST ('Schema' / 'TypeDefinition') that downstream emitters
-- (such as @jordan-zod@ and @jordan-openapi@) can walk directly, and provides
-- shared schema analysis (discriminator inference, enum collapsing, nullable
-- detection, SCC/cycle detection, and 'checkSchemaParity').
module Jordan.Schema
  ( -- * Schema IR
    SchemaField (..),
    TypeDefinition (..),
    JordanSchema (..),

    -- * Building Schemas from Jordan Instances
    SchemaBuilder,
    ObjectSchemaBuilder,
    TupleSchemaBuilder,
    buildSchema,
    fromJSONSchema,
    toJSONSchema,

    -- * Schema Analysis Helpers
    DiscriminatorInfo (..),
    inferDiscriminator,
    collapseStringEnum,
    splitNullable,
    directRefs,
    reachableDefs,
    schemaSCCs,
    recursiveDefNames,

    -- * Structural Parity Checking
    ParityOptions (..),
    defaultParityOptions,
    strictParityOptions,
    PathStep (..),
    DiffPath,
    DiffKind (..),
    SchemaDiff (..),
    checkSchemas,
    checkSchemasWith,
    checkSchemaParity,
    checkSchemaParityWith,
    renderSchemaDiff,
    renderSchemaDiffs,
  )
where

import Data.Functor.Contravariant (Contravariant (..))
import Data.Functor.Contravariant.Divisible (Divisible (..))
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (foldl', nub)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Jordan.FromJSON.Class
  ( FromJSON (..),
    JSONObjectParser (..),
    JSONParser (..),
    JSONTupleParser (..),
  )
import Jordan.ToJSON.Class
  ( JSONObjectSerializer (..),
    JSONSerializer (..),
    JSONTupleSerializer (..),
    Selectable (..),
    ToJSON (..),
  )

-- | A single property on a JSON object schema.
data SchemaField = SchemaField
  { fieldType :: TypeDefinition,
    fieldRequired :: Bool,
    fieldDescription :: Maybe Text
  }
  deriving (Show, Eq, Ord, Generic)

-- | Initial-algebra representation of Jordan's 'JSONParser' and
-- 'JSONSerializer' schema operations.
data TypeDefinition
  = JordanString
  | JordanNum
  | JordanInt
  | JordanBool
  | JordanNull
  | JordanLiteral Text
  | JordanObject (Map Text SchemaField)
  | JordanDictionary TypeDefinition
  | JordanArray
      { arrayItem :: TypeDefinition,
        arrayMinItems :: Maybe Integer,
        arrayUniqueItems :: Bool
      }
  | JordanTuple [TypeDefinition]
  | JordanOneOf [TypeDefinition]
  | JordanEmpty
  | JordanRef Text
  | JordanFormatted Text TypeDefinition
  deriving (Show, Eq, Ord, Generic)

-- | A top-level schema together with its optional name and all named
-- definitions discovered while interpreting it.
data JordanSchema = JordanSchema
  { schemaName :: Maybe Text,
    schemaRoot :: TypeDefinition,
    schemaDefs :: Map Text TypeDefinition
  }
  deriving (Show, Eq, Ord, Generic)

-- ---------------------------------------------------------------------------
-- Builder state & interpreter instances
-- ---------------------------------------------------------------------------

data BuildState = BuildState
  { bsSeen :: Set Text,
    bsDefs :: Map Text TypeDefinition
  }

emptyBuildState :: BuildState
emptyBuildState = BuildState Set.empty Map.empty

newtype SchemaBuilder a = SchemaBuilder
  { runSchemaBuilder :: BuildState -> ((Maybe Text, TypeDefinition), BuildState)
  }

instance Functor SchemaBuilder where
  fmap _ (SchemaBuilder f) = SchemaBuilder f

instance Contravariant SchemaBuilder where
  contramap _ (SchemaBuilder f) = SchemaBuilder f

pureUnnamed :: TypeDefinition -> SchemaBuilder a
pureUnnamed td = SchemaBuilder (\st -> ((Nothing, td), st))

-- | Evaluate a child builder and collapse named results into a 'JordanRef'.
evalAsRef :: SchemaBuilder a -> BuildState -> (TypeDefinition, BuildState)
evalAsRef (SchemaBuilder f) st =
  let ((mName, td), st') = f st
   in case mName of
        Just n -> (JordanRef n, st')
        Nothing -> (td, st')

combineTypeDefs :: TypeDefinition -> TypeDefinition -> TypeDefinition
combineTypeDefs JordanEmpty r = r
combineTypeDefs l JordanEmpty = l
combineTypeDefs (JordanOneOf ls) (JordanOneOf rs) = JordanOneOf (ls <> rs)
combineTypeDefs (JordanOneOf ls) r = JordanOneOf (ls <> [r])
combineTypeDefs l (JordanOneOf rs) = JordanOneOf (l : rs)
combineTypeDefs l r = JordanOneOf [l, r]

instance Semigroup (SchemaBuilder a) where
  l <> r = SchemaBuilder $ \st ->
    let (lRef, st1) = evalAsRef l st
        (rRef, st2) = evalAsRef r st1
     in ((Nothing, combineTypeDefs lRef rRef), st2)

instance Monoid (SchemaBuilder a) where
  mempty = pureUnnamed JordanEmpty

instance Selectable SchemaBuilder where
  giveUp _ = mempty
  select _ (SchemaBuilder l) (SchemaBuilder r) = SchemaBuilder l <> SchemaBuilder r

withNamed :: Text -> SchemaBuilder a -> SchemaBuilder a
withNamed name (SchemaBuilder body) = SchemaBuilder $ \st ->
  if Set.member name (bsSeen st)
    then ((Just name, JordanRef name), st)
    else
      let st1 = st {bsSeen = Set.insert name (bsSeen st)}
          ((_, td), st2) = body st1
          st3 = st2 {bsDefs = Map.insert name td (bsDefs st2)}
       in ((Just name, td), st3)

mapNode :: (TypeDefinition -> TypeDefinition) -> SchemaBuilder a -> SchemaBuilder a
mapNode f (SchemaBuilder body) = SchemaBuilder $ \st ->
  let ((mName, td), st') = body st
      td' = f td
      st'' = case mName of
        Just n -> st' {bsDefs = Map.adjust f n (bsDefs st')}
        Nothing -> st'
   in ((mName, td'), st'')

setUniqueItems :: TypeDefinition -> TypeDefinition
setUniqueItems (JordanArray item minI _) = JordanArray item minI True
setUniqueItems (JordanFormatted fmt inner) = JordanFormatted fmt (setUniqueItems inner)
setUniqueItems other = other

setMinItems :: Integer -> TypeDefinition -> TypeDefinition
setMinItems n (JordanArray item _ uniq) = JordanArray item (Just n) uniq
setMinItems n (JordanFormatted fmt inner) = JordanFormatted fmt (setMinItems n inner)
setMinItems _ other = other

newtype ObjectSchemaBuilder a = ObjectSchemaBuilder
  { runObjectSchemaBuilder :: BuildState -> (Map Text SchemaField, BuildState)
  }

instance Functor ObjectSchemaBuilder where
  fmap _ (ObjectSchemaBuilder f) = ObjectSchemaBuilder f

instance Applicative ObjectSchemaBuilder where
  pure _ = ObjectSchemaBuilder (\st -> (Map.empty, st))
  ObjectSchemaBuilder fl <*> ObjectSchemaBuilder fr = ObjectSchemaBuilder $ \st ->
    let (ml, st1) = fl st
        (mr, st2) = fr st1
     in (Map.union ml mr, st2)

instance Contravariant ObjectSchemaBuilder where
  contramap _ (ObjectSchemaBuilder f) = ObjectSchemaBuilder f

instance Divisible ObjectSchemaBuilder where
  divide _ (ObjectSchemaBuilder fl) (ObjectSchemaBuilder fr) = ObjectSchemaBuilder $ \st ->
    let (ml, st1) = fl st
        (mr, st2) = fr st1
     in (Map.union ml mr, st2)
  conquer = ObjectSchemaBuilder (\st -> (Map.empty, st))

singleField :: Text -> Bool -> Maybe Text -> SchemaBuilder b -> ObjectSchemaBuilder a
singleField key req desc valBuilder = ObjectSchemaBuilder $ \st ->
  let (valRef, st') = evalAsRef valBuilder st
   in (Map.singleton key (SchemaField valRef req desc), st')

instance JSONObjectParser ObjectSchemaBuilder where
  parseFieldWith key p = singleField key True Nothing p
  parseDescribeFieldWith key desc p = singleField key True (Just desc) p
  parseFieldWithDefault key p _ = singleField key False Nothing p
  parseDescribeFieldWithDefault key desc p _ = singleField key False (Just desc) p

instance JSONObjectSerializer ObjectSchemaBuilder where
  serializeFieldWith key s = singleField key True Nothing s
  serializeDescribeFieldWith key desc s = singleField key True (Just desc) s
  serializeJust key s = singleField key False Nothing s

newtype TupleSchemaBuilder a = TupleSchemaBuilder
  { runTupleSchemaBuilder :: BuildState -> ([TypeDefinition], BuildState)
  }

instance Functor TupleSchemaBuilder where
  fmap _ (TupleSchemaBuilder f) = TupleSchemaBuilder f

instance Applicative TupleSchemaBuilder where
  pure _ = TupleSchemaBuilder (\st -> ([], st))
  TupleSchemaBuilder fl <*> TupleSchemaBuilder fr = TupleSchemaBuilder $ \st ->
    let (ls, st1) = fl st
        (rs, st2) = fr st1
     in (ls <> rs, st2)

instance Contravariant TupleSchemaBuilder where
  contramap _ (TupleSchemaBuilder f) = TupleSchemaBuilder f

instance Divisible TupleSchemaBuilder where
  divide _ (TupleSchemaBuilder fl) (TupleSchemaBuilder fr) = TupleSchemaBuilder $ \st ->
    let (ls, st1) = fl st
        (rs, st2) = fr st1
     in (ls <> rs, st2)
  conquer = TupleSchemaBuilder (\st -> ([], st))

instance JSONTupleParser TupleSchemaBuilder where
  consumeItemWith p = TupleSchemaBuilder $ \st ->
    let (ref, st') = evalAsRef p st
     in ([ref], st')

instance JSONTupleSerializer TupleSchemaBuilder where
  serializeItemWith s = TupleSchemaBuilder $ \st ->
    let (ref, st') = evalAsRef s st
     in ([ref], st')

instance JSONParser SchemaBuilder where
  parseObject obj = SchemaBuilder $ \st ->
    let (fields, st') = runObjectSchemaBuilder obj st
     in ((Nothing, JordanObject fields), st')
  parseDictionary inner = SchemaBuilder $ \st ->
    let (itemRef, st') = evalAsRef inner st
     in ((Nothing, JordanDictionary itemRef), st')
  parseText = pureUnnamed JordanString
  parseTextConstant t = pureUnnamed (JordanLiteral t)
  parseTuple tup = SchemaBuilder $ \st ->
    let (items, st') = runTupleSchemaBuilder tup st
     in ((Nothing, JordanTuple items), st')
  parseArrayWith item = SchemaBuilder $ \st ->
    let (itemRef, st') = evalAsRef item st
     in ((Nothing, JordanArray itemRef Nothing False), st')
  parseNumber = pureUnnamed JordanNum
  parseInteger = pureUnnamed JordanInt
  parseBoundedInteger = pureUnnamed JordanInt
  parseNull = pureUnnamed JordanNull
  parseBool = pureUnnamed JordanBool
  validateJSON (SchemaBuilder f) = SchemaBuilder f
  nameParser = withNamed
  addFormat fmt = mapNode (JordanFormatted fmt)
  addUniqueItems = mapNode setUniqueItems
  addMinItems n = mapNode (setMinItems n)

instance JSONSerializer SchemaBuilder where
  serializeObject obj = SchemaBuilder $ \st ->
    let (fields, st') = runObjectSchemaBuilder obj st
     in ((Nothing, JordanObject fields), st')
  serializeDictionary inner = SchemaBuilder $ \st ->
    let (itemRef, st') = evalAsRef inner st
     in ((Nothing, JordanDictionary itemRef), st')
  serializeText = pureUnnamed JordanString
  serializeTextConstant t = pureUnnamed (JordanLiteral t)
  serializeNull = pureUnnamed JordanNull
  serializeNumber = pureUnnamed JordanNum
  serializeInt = pureUnnamed JordanInt
  serializeInteger = pureUnnamed JordanInt
  serializeFloat = pureUnnamed (JordanFormatted "float" JordanNum)
  serializeDouble = pureUnnamed (JordanFormatted "double" JordanNum)
  serializeBool = pureUnnamed JordanBool
  serializeTuple tup = SchemaBuilder $ \st ->
    let (items, st') = runTupleSchemaBuilder tup st
     in ((Nothing, JordanTuple items), st')
  serializeArray :: forall a. (ToJSON a) => SchemaBuilder [a]
  serializeArray = SchemaBuilder $ \st ->
    let (itemRef, st') = evalAsRef (toJSON :: SchemaBuilder a) st
     in ((Nothing, JordanArray itemRef Nothing False), st')
  nameSerializer = withNamed
  addSerializerFormat fmt = mapNode (JordanFormatted fmt)
  addSerializerUniqueItems = mapNode setUniqueItems
  addSerializerMinItems n = mapNode (setMinItems n)

-- | Run a 'SchemaBuilder' to produce a 'JordanSchema'.
buildSchema :: SchemaBuilder a -> JordanSchema
buildSchema (SchemaBuilder f) =
  let ((mName, root), st) = f emptyBuildState
   in JordanSchema mName root (bsDefs st)

-- | Extract the 'JordanSchema' implied by a type's 'FromJSON' instance.
fromJSONSchema :: forall a. (FromJSON a) => Proxy a -> JordanSchema
fromJSONSchema _ = buildSchema (fromJSON :: SchemaBuilder a)

-- | Extract the 'JordanSchema' implied by a type's 'ToJSON' instance.
toJSONSchema :: forall a. (ToJSON a) => Proxy a -> JordanSchema
toJSONSchema _ = buildSchema (toJSON :: SchemaBuilder a)

-- ---------------------------------------------------------------------------
-- Shared schema analysis helpers
-- ---------------------------------------------------------------------------

-- | Inferred discriminator metadata for a tagged union whose branches are
-- named object schemas (or nested discriminated unions).
data DiscriminatorInfo = DiscriminatorInfo
  { discriminatorProperty :: Text,
    -- | @(tagValue, refName)@ pairs in branch order.
    discriminatorMapping :: [(Text, Text)]
  }
  deriving (Show, Eq, Ord, Generic)

-- | Infer a discriminator property across a list of 'JordanOneOf' branches.
--
-- Succeeds when there are at least two branches, every branch is a 'JordanRef',
-- and there is a shared required single-value string literal property whose tag
-- values are distinct across all branches (recursively flattening nested
-- discriminated unions).
inferDiscriminator :: Map Text TypeDefinition -> [TypeDefinition] -> Maybe DiscriminatorInfo
inferDiscriminator defs = inferDiscriminatorWith Set.empty defs

inferDiscriminatorWith ::
  Set Text ->
  Map Text TypeDefinition ->
  [TypeDefinition] ->
  Maybe DiscriminatorInfo
inferDiscriminatorWith seen defs branches = case branches of
  (_ : _ : _) -> do
    refNames <- traverse extractRef branches
    branchCands <- traverse (branchDiscriminatorCandidates seen defs) refNames
    case branchCands of
      [] -> Nothing
      firstCands : restCands ->
        listToMaybe
          [ DiscriminatorInfo propName allMappings
          | (propName, firstMappings) <- firstCands,
            Just restMappings <- [traverse (lookup propName) restCands],
            let allMappings = firstMappings <> concat restMappings,
            hasUniqueKeys allMappings
          ]
  _ -> Nothing
  where
    extractRef (JordanRef name) = Just name
    extractRef _ = Nothing

    hasUniqueKeys pairs =
      let keys = map fst pairs
       in Set.size (Set.fromList keys) == length keys

branchDiscriminatorCandidates ::
  Set Text ->
  Map Text TypeDefinition ->
  Text ->
  Maybe [(Text, [(Text, Text)])]
branchDiscriminatorCandidates seen defs refName
  | Set.member refName seen = Nothing
  | otherwise = do
      td <- Map.lookup refName defs
      let seen' = Set.insert refName seen
      case unwrapFormats td of
        JordanObject fields ->
          let cands =
                [ (propName, [(tagVal, refName)])
                | (propName, SchemaField fTy req _) <- Map.toAscList fields,
                  req,
                  Just tagVal <- [singleLiteral fTy]
                ]
           in Just cands
        JordanOneOf subBranches -> do
          DiscriminatorInfo propName mapping <- inferDiscriminatorWith seen' defs subBranches
          if null mapping
            then Nothing
            else Just [(propName, mapping)]
        _ -> Nothing
  where
    singleLiteral td = case unwrapFormats td of
      JordanLiteral t -> Just t
      JordanOneOf [inner] -> singleLiteral inner
      _ -> Nothing

unwrapFormats :: TypeDefinition -> TypeDefinition
unwrapFormats (JordanFormatted _ inner) = unwrapFormats inner
unwrapFormats td = td

-- | Collapse a non-empty list of 'JordanLiteral' branches into their string
-- values (deduplicated, preserving order of first appearance).
collapseStringEnum :: [TypeDefinition] -> Maybe [Text]
collapseStringEnum [] = Nothing
collapseStringEnum branches = nub <$> traverse extractLit branches
  where
    extractLit (JordanLiteral t) = Just t
    extractLit _ = Nothing

-- | Partition a 'JordanOneOf' branch list into @(isNullable, nonNullBranches)@.
--
-- Returns @(True, nonNull)@ when 'JordanNull' appears alongside at least one
-- non-null branch; otherwise @(False, branches)@.
splitNullable :: [TypeDefinition] -> (Bool, [TypeDefinition])
splitNullable branches =
  let nonNull = filter (/= JordanNull) branches
      hasNull = length nonNull < length branches
   in if hasNull && not (null nonNull)
        then (True, nonNull)
        else (False, branches)

-- | All 'JordanRef' names directly referenced inside a 'TypeDefinition'.
directRefs :: TypeDefinition -> Set Text
directRefs = \case
  JordanString -> Set.empty
  JordanNum -> Set.empty
  JordanInt -> Set.empty
  JordanBool -> Set.empty
  JordanNull -> Set.empty
  JordanLiteral _ -> Set.empty
  JordanObject fields ->
    Set.unions (map (directRefs . fieldType) (Map.elems fields))
  JordanDictionary v -> directRefs v
  JordanArray item _ _ -> directRefs item
  JordanTuple items -> Set.unions (map directRefs items)
  JordanOneOf branches -> Set.unions (map directRefs branches)
  JordanEmpty -> Set.empty
  JordanRef name -> Set.singleton name
  JordanFormatted _ inner -> directRefs inner

-- | Restrict 'schemaDefs' to definitions reachable from the schema's root.
reachableDefs :: JordanSchema -> Map Text TypeDefinition
reachableDefs (JordanSchema mName root defs) =
  let seeds = Set.toList (directRefs root) <> maybe [] pure mName
      visited = go Set.empty seeds
   in Map.restrictKeys defs visited
  where
    go seen [] = seen
    go seen (n : ns)
      | Set.member n seen = go seen ns
      | otherwise =
          let seen' = Set.insert n seen
              next = maybe [] (Set.toList . directRefs) (Map.lookup n defs)
           in go seen' (next <> ns)

-- | Strongly connected components of a definition map, ordered bottom-up
-- (dependencies appear before dependents).
schemaSCCs :: Map Text TypeDefinition -> [SCC Text]
schemaSCCs defs =
  stronglyConnComp
    [ (name, name, Set.toList (directRefs td))
    | (name, td) <- Map.toAscList defs
    ]

-- | Names of definitions participating in any reference cycle (either
-- self-recursive or mutually recursive).
recursiveDefNames :: Map Text TypeDefinition -> Set Text
recursiveDefNames defs =
  foldl' step Set.empty (schemaSCCs defs)
  where
    step acc (AcyclicSCC _) = acc
    step acc (CyclicSCC names) = Set.union acc (Set.fromList names)

-- ---------------------------------------------------------------------------
-- Structural parity checking (FromJSON vs ToJSON)
-- ---------------------------------------------------------------------------

-- | Controls how 'checkSchemasWith' / 'checkSchemaParityWith' treats known
-- asymmetries between 'FromJSON' and 'ToJSON'.
newtype ParityOptions = ParityOptions
  { -- | When 'True', an optional field that 'FromJSON' accepts as @T | null@
    -- (Jordan's default @OmitNothingFields@ behavior) matches an optional field
    -- that 'ToJSON' serializes as @T@ (omitting @Nothing@). The reverse
    -- direction ('ToJSON' emitting @null@ when 'FromJSON' rejects it) is always
    -- flagged as a mismatch.
    parityAllowOptionalNull :: Bool
  }
  deriving (Show, Eq, Ord, Generic)

defaultParityOptions :: ParityOptions
defaultParityOptions = ParityOptions {parityAllowOptionalNull = True}

strictParityOptions :: ParityOptions
strictParityOptions = ParityOptions {parityAllowOptionalNull = False}

data PathStep
  = StepField Text
  | StepArrayItem
  | StepDictValue
  | StepTupleIndex Int
  | StepOneOfBranch Int
  | StepRef Text
  | StepFormat Text
  deriving (Show, Eq, Ord, Generic)

type DiffPath = [PathStep]

data DiffKind
  = KindMismatch TypeDefinition TypeDefinition
  | MissingFromField Text
  | MissingToField Text
  | FieldRequiredMismatch Text Bool Bool
  | FormatMismatch (Maybe Text) (Maybe Text)
  | MinItemsMismatch (Maybe Integer) (Maybe Integer)
  | UniqueItemsMismatch Bool Bool
  | TupleLengthMismatch Int Int
  | UnmatchedFromBranch TypeDefinition
  | UnmatchedToBranch TypeDefinition
  | MissingDefinition Text
  deriving (Show, Eq, Ord, Generic)

data SchemaDiff = SchemaDiff
  { diffPath :: DiffPath,
    diffKind :: DiffKind
  }
  deriving (Show, Eq, Ord, Generic)

-- | Verify that a type's 'FromJSON' and 'ToJSON' instances describe the same
-- wire schema (using 'defaultParityOptions'), handling recursive schemas safely.
checkSchemaParity :: (FromJSON a, ToJSON a) => Proxy a -> Either [SchemaDiff] JordanSchema
checkSchemaParity = checkSchemaParityWith defaultParityOptions

-- | Like 'checkSchemaParity', with explicit 'ParityOptions'.
checkSchemaParityWith :: (FromJSON a, ToJSON a) => ParityOptions -> Proxy a -> Either [SchemaDiff] JordanSchema
checkSchemaParityWith opts p = checkSchemasWith opts (fromJSONSchema p) (toJSONSchema p)

-- | Compare two 'JordanSchema' values structurally using 'defaultParityOptions'.
-- Returns @Right fromSchema@ when they match, or @Left diffs@ listing every
-- structural discrepancy.
checkSchemas :: JordanSchema -> JordanSchema -> Either [SchemaDiff] JordanSchema
checkSchemas = checkSchemasWith defaultParityOptions

-- | Like 'checkSchemas', with explicit 'ParityOptions'.
checkSchemasWith :: ParityOptions -> JordanSchema -> JordanSchema -> Either [SchemaDiff] JordanSchema
checkSchemasWith opts fromS toS =
  let initSeen = case (schemaName fromS, schemaName toS) of
        (Just n1, Just n2)
          | schemaRoot fromS /= JordanRef n1 && schemaRoot toS /= JordanRef n2 ->
              Set.singleton (JordanRef n1, JordanRef n2)
        _ -> Set.empty
   in case compareNodes opts (schemaDefs fromS) (schemaDefs toS) initSeen [] (schemaRoot fromS) (schemaRoot toS) of
        [] -> Right fromS
        diffs -> Left diffs

compareNodes ::
  ParityOptions ->
  Map Text TypeDefinition ->
  Map Text TypeDefinition ->
  Set (TypeDefinition, TypeDefinition) ->
  DiffPath ->
  TypeDefinition ->
  TypeDefinition ->
  [SchemaDiff]
compareNodes opts fromDefs toDefs seen path lhs rhs =
  case (lhs, rhs) of
    (JordanRef r1, JordanRef r2)
      | Set.member (lhs, rhs) seen -> []
      | otherwise ->
          case (Map.lookup r1 fromDefs, Map.lookup r2 toDefs) of
            (Just d1, Just d2) ->
              compareNodes
                opts
                fromDefs
                toDefs
                (Set.insert (lhs, rhs) seen)
                (path <> [StepRef r1])
                d1
                d2
            (Nothing, _) -> [SchemaDiff path (MissingDefinition r1)]
            (_, Nothing) -> [SchemaDiff path (MissingDefinition r2)]
    (JordanRef r1, _)
      | Set.member (lhs, rhs) seen -> []
      | otherwise ->
          case Map.lookup r1 fromDefs of
            Just d1 ->
              compareNodes
                opts
                fromDefs
                toDefs
                (Set.insert (lhs, rhs) seen)
                (path <> [StepRef r1])
                d1
                rhs
            Nothing -> [SchemaDiff path (MissingDefinition r1)]
    (_, JordanRef r2)
      | Set.member (lhs, rhs) seen -> []
      | otherwise ->
          case Map.lookup r2 toDefs of
            Just d2 ->
              compareNodes
                opts
                fromDefs
                toDefs
                (Set.insert (lhs, rhs) seen)
                (path <> [StepRef r2])
                lhs
                d2
            Nothing -> [SchemaDiff path (MissingDefinition r2)]
    (JordanFormatted f1 inner1, JordanFormatted f2 inner2) ->
      let fmtDiff = [SchemaDiff path (FormatMismatch (Just f1) (Just f2)) | f1 /= f2]
       in fmtDiff <> compareNodes opts fromDefs toDefs seen (path <> [StepFormat f1]) inner1 inner2
    (JordanFormatted f1 inner1, other) ->
      SchemaDiff path (FormatMismatch (Just f1) Nothing)
        : compareNodes opts fromDefs toDefs seen (path <> [StepFormat f1]) inner1 other
    (other, JordanFormatted f2 inner2) ->
      SchemaDiff path (FormatMismatch Nothing (Just f2))
        : compareNodes opts fromDefs toDefs seen (path <> [StepFormat f2]) other inner2
    (JordanString, JordanString) -> []
    (JordanNum, JordanNum) -> []
    (JordanInt, JordanInt) -> []
    (JordanBool, JordanBool) -> []
    (JordanNull, JordanNull) -> []
    (JordanEmpty, JordanEmpty) -> []
    (JordanLiteral t1, JordanLiteral t2)
      | t1 == t2 -> []
      | otherwise -> [SchemaDiff path (KindMismatch lhs rhs)]
    (JordanObject m1, JordanObject m2) ->
      compareObjects opts fromDefs toDefs seen path m1 m2
    (JordanDictionary v1, JordanDictionary v2) ->
      compareNodes opts fromDefs toDefs seen (path <> [StepDictValue]) v1 v2
    (JordanArray i1 min1 u1, JordanArray i2 min2 u2) ->
      let minDiff = [SchemaDiff path (MinItemsMismatch min1 min2) | min1 /= min2]
          uniqDiff = [SchemaDiff path (UniqueItemsMismatch u1 u2) | u1 /= u2]
          itemDiffs = compareNodes opts fromDefs toDefs seen (path <> [StepArrayItem]) i1 i2
       in minDiff <> uniqDiff <> itemDiffs
    (JordanTuple xs, JordanTuple ys) ->
      let lenDiff = [SchemaDiff path (TupleLengthMismatch (length xs) (length ys)) | length xs /= length ys]
          itemDiffs =
            concat
              [ compareNodes opts fromDefs toDefs seen (path <> [StepTupleIndex idx]) x y
              | (idx, x, y) <- zip3 [0 ..] xs ys
              ]
       in lenDiff <> itemDiffs
    (JordanOneOf xs, JordanOneOf ys) ->
      compareOneOf opts fromDefs toDefs seen path (flattenOneOf xs) (flattenOneOf ys)
    (JordanOneOf xs, other) ->
      case flattenOneOf xs of
        [x] -> compareNodes opts fromDefs toDefs seen path x other
        flat -> compareOneOf opts fromDefs toDefs seen path flat [other]
    (other, JordanOneOf ys) ->
      case flattenOneOf ys of
        [y] -> compareNodes opts fromDefs toDefs seen path other y
        flat -> compareOneOf opts fromDefs toDefs seen path [other] flat
    _ -> [SchemaDiff path (KindMismatch lhs rhs)]

flattenOneOf :: [TypeDefinition] -> [TypeDefinition]
flattenOneOf = concatMap go
  where
    go JordanEmpty = []
    go (JordanOneOf xs) = concatMap go xs
    go x = [x]

compareObjects ::
  ParityOptions ->
  Map Text TypeDefinition ->
  Map Text TypeDefinition ->
  Set (TypeDefinition, TypeDefinition) ->
  DiffPath ->
  Map Text SchemaField ->
  Map Text SchemaField ->
  [SchemaDiff]
compareObjects opts fromDefs toDefs seen path m1 m2 =
  concatMap checkKey (Set.toAscList (Set.union (Map.keysSet m1) (Map.keysSet m2)))
  where
    checkKey k = case (Map.lookup k m1, Map.lookup k m2) of
      (Just _, Nothing) -> [SchemaDiff path (MissingToField k)]
      (Nothing, Just _) -> [SchemaDiff path (MissingFromField k)]
      (Just f1, Just f2) ->
        let reqDiff =
              [ SchemaDiff (path <> [StepField k]) (FieldRequiredMismatch k (fieldRequired f1) (fieldRequired f2))
              | fieldRequired f1 /= fieldRequired f2
              ]
            effectiveFromTy =
              if parityAllowOptionalNull opts && not (fieldRequired f1) && not (fieldRequired f2) && not (isNullable (fieldType f2))
                then stripOptionalNull (fieldType f1)
                else fieldType f1
            tyDiffs =
              compareNodes
                opts
                fromDefs
                toDefs
                seen
                (path <> [StepField k])
                effectiveFromTy
                (fieldType f2)
         in reqDiff <> tyDiffs
      (Nothing, Nothing) -> []

    isNullable (JordanOneOf bs) = fst (splitNullable (flattenOneOf bs))
    isNullable _ = False

    stripOptionalNull (JordanOneOf bs) =
      case splitNullable (flattenOneOf bs) of
        (True, [single]) -> single
        (True, many) -> JordanOneOf many
        _ -> JordanOneOf bs
    stripOptionalNull td = td

compareOneOf ::
  ParityOptions ->
  Map Text TypeDefinition ->
  Map Text TypeDefinition ->
  Set (TypeDefinition, TypeDefinition) ->
  DiffPath ->
  [TypeDefinition] ->
  [TypeDefinition] ->
  [SchemaDiff]
compareOneOf opts fromDefs toDefs seen path xs ys =
  let (unmatchedFrom, remainingTo) = matchBranches xs ys
   in [SchemaDiff (path <> [StepOneOfBranch idx]) (UnmatchedFromBranch x) | (idx, x) <- zip [0 ..] unmatchedFrom]
        <> [SchemaDiff (path <> [StepOneOfBranch idx]) (UnmatchedToBranch y) | (idx, y) <- zip [0 ..] remainingTo]
  where
    branchesEqual a b =
      null (compareNodes opts fromDefs toDefs seen path a b)

    -- Maximum bipartite matching via augmenting paths so union parity is
    -- independent of branch order even when parityAllowOptionalNull makes
    -- branch compatibility asymmetric.
    matchBranches lhsList rhsList =
      let lhsIndexed = zip [(0 :: Int) ..] lhsList
          rhsIndexed = zip [(0 :: Int) ..] rhsList
          adj =
            Map.fromList
              [ (i, [j | (j, y) <- rhsIndexed, branchesEqual x y])
              | (i, x) <- lhsIndexed
              ]
          finalRightToLeft =
            foldl'
              (\m (i, _) -> maybe m id (snd (augment adj i Set.empty m)))
              Map.empty
              lhsIndexed
          matchedLeft = Set.fromList (Map.elems finalRightToLeft)
          matchedRight = Map.keysSet finalRightToLeft
          unmatchedL = [x | (i, x) <- lhsIndexed, not (Set.member i matchedLeft)]
          unmatchedR = [y | (j, y) <- rhsIndexed, not (Set.member j matchedRight)]
       in (unmatchedL, unmatchedR)

    augment ::
      Map Int [Int] ->
      Int ->
      Set Int ->
      Map Int Int ->
      (Set Int, Maybe (Map Int Int))
    augment adj u visited rightToLeft =
      go visited (Map.findWithDefault [] u adj)
      where
        go vis [] = (vis, Nothing)
        go vis (v : vs)
          | Set.member v vis = go vis vs
          | otherwise =
              let vis' = Set.insert v vis
               in case Map.lookup v rightToLeft of
                    Nothing -> (vis', Just (Map.insert v u rightToLeft))
                    Just u' ->
                      case augment adj u' vis' rightToLeft of
                        (vis'', Just rtl') -> (vis'', Just (Map.insert v u rtl'))
                        (vis'', Nothing) -> go vis'' vs

renderSchemaDiff :: SchemaDiff -> Text
renderSchemaDiff (SchemaDiff path kind) =
  let prefix = if null path then "<root>" else T.intercalate "." (map renderStep path)
   in prefix <> ": " <> renderKind kind
  where
    renderStep = \case
      StepField k -> k
      StepArrayItem -> "[]"
      StepDictValue -> "{}"
      StepTupleIndex i -> "[" <> T.pack (show i) <> "]"
      StepOneOfBranch i -> "|" <> T.pack (show i)
      StepRef r -> "$" <> r
      StepFormat f -> "@" <> f

    renderKind = \case
      KindMismatch a b -> "schema mismatch: FromJSON=" <> T.pack (show a) <> ", ToJSON=" <> T.pack (show b)
      MissingFromField k -> "field " <> T.pack (show k) <> " present in ToJSON but missing from FromJSON"
      MissingToField k -> "field " <> T.pack (show k) <> " present in FromJSON but missing from ToJSON"
      FieldRequiredMismatch k r1 r2 ->
        "field " <> T.pack (show k) <> " required mismatch: FromJSON=" <> T.pack (show r1) <> ", ToJSON=" <> T.pack (show r2)
      FormatMismatch f1 f2 ->
        "format mismatch: FromJSON=" <> T.pack (show f1) <> ", ToJSON=" <> T.pack (show f2)
      MinItemsMismatch m1 m2 ->
        "minItems mismatch: FromJSON=" <> T.pack (show m1) <> ", ToJSON=" <> T.pack (show m2)
      UniqueItemsMismatch u1 u2 ->
        "uniqueItems mismatch: FromJSON=" <> T.pack (show u1) <> ", ToJSON=" <> T.pack (show u2)
      TupleLengthMismatch n1 n2 ->
        "tuple length mismatch: FromJSON=" <> T.pack (show n1) <> ", ToJSON=" <> T.pack (show n2)
      UnmatchedFromBranch b -> "unmatched FromJSON union branch: " <> T.pack (show b)
      UnmatchedToBranch b -> "unmatched ToJSON union branch: " <> T.pack (show b)
      MissingDefinition n -> "missing schema definition: " <> n

renderSchemaDiffs :: [SchemaDiff] -> Text
renderSchemaDiffs = T.intercalate "\n" . map renderSchemaDiff
