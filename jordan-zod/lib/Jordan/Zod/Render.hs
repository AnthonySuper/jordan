{-# LANGUAGE OverloadedStrings #-}

module Jordan.Zod.Render
  ( RenderOptions (..),
    defaultRenderOptions,
    buildZodModule,
    buildZodModuleWith,
    renderZodModule,
    renderZodModuleWith,
    renderZodSchema,
    renderZodSchemaWith,
    renderZodExpr,
    renderFromJSON,
    renderToJSON,
  )
where

import Data.Char (isAlpha, isAlphaNum)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (foldl', partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Jordan.FromJSON.Class (FromJSON)
import Jordan.ToJSON.Class (ToJSON)
import Jordan.Zod.AST
import Jordan.Zod.Interpret (fromJSONSchema, toJSONSchema)

data RenderOptions = RenderOptions
  { renderImportLine :: Bool,
    renderTypeAliases :: Bool,
    renderRootFallbackName :: Text,
    renderSchemaSuffix :: Text
  }
  deriving (Show, Eq)

defaultRenderOptions :: RenderOptions
defaultRenderOptions =
  RenderOptions
    { renderImportLine = True,
      renderTypeAliases = True,
      renderRootFallbackName = "Root",
      renderSchemaSuffix = "Schema"
    }

buildZodModule :: ZodSchema -> ZodModule
buildZodModule = buildZodModuleWith defaultRenderOptions

buildZodModuleWith :: RenderOptions -> ZodSchema -> ZodModule
buildZodModuleWith opts schema =
  let (rootName, allDefs) = ensureRootDef (renderRootFallbackName opts) schema
      reachable = reachableDefs rootName allDefs
      orderedNames = topoOrderDefs reachable
      nameMap = assignTypeNames orderedNames
      decls = buildDecls opts reachable nameMap orderedNames
   in ZodModule decls

ensureRootDef :: Text -> ZodSchema -> (Text, Map Text ZodExpr)
ensureRootDef fallback (ZodSchema mName rootExpr defs) = case mName of
  Just n | Map.member n defs -> (n, defs)
  Just n -> (n, Map.insert n rootExpr defs)
  Nothing -> (fallback, Map.insert fallback rootExpr defs)

reachableDefs :: Text -> Map Text ZodExpr -> Map Text ZodExpr
reachableDefs root defs =
  let visited = go Set.empty [root]
   in Map.restrictKeys defs visited
  where
    go seen [] = seen
    go seen (n : ns)
      | Set.member n seen = go seen ns
      | otherwise =
          let seen' = Set.insert n seen
              next = maybe [] (Set.toList . exprRefs) (Map.lookup n defs)
           in go seen' (next <> ns)

-- | Order definitions so dependencies come before dependents. Within a strongly
-- connected cycle, place ZObject declarations first so Zod v4 object getters can
-- break the cycle cleanly without needing z.lazy on non-object peers.
topoOrderDefs :: Map Text ZodExpr -> [Text]
topoOrderDefs defs =
  let nodes =
        [ (name, name, Set.toList (exprRefs expr))
        | (name, expr) <- Map.toAscList defs
        ]
      sccs = stronglyConnComp nodes
   in concatMap orderSCC sccs
  where
    orderSCC (AcyclicSCC n) = [n]
    orderSCC (CyclicSCC ns) =
      let (objs, nonObjs) = partition isObj ns
       in objs <> nonObjs
    isObj n = case Map.lookup n defs of
      Just (ZObject _) -> True
      _ -> False

-- | Map raw Jordan schema names to clean, collision-free TypeScript type names.
assignTypeNames :: [Text] -> Map Text Text
assignTypeNames rawNames =
  let shortNames = map (\r -> (r, sanitizeIdent (lastSegment r))) rawNames
      counts = foldl' (\m (_, s) -> Map.insertWith (+) s (1 :: Int) m) Map.empty shortNames
      step (used, acc) (raw, short) =
        let base =
              if Map.findWithDefault 0 short counts > 1
                then sanitizeIdent (T.replace "." "_" raw)
                else short
            unique = pickUnique used base
         in (Set.insert unique used, Map.insert raw unique acc)
   in snd (foldl' step (Set.empty, Map.empty) shortNames)
  where
    lastSegment t = case T.splitOn "." t of
      [] -> t
      xs -> last xs
    pickUnique used base
      | not (Set.member base used) = base
      | otherwise = go (2 :: Int)
      where
        go i =
          let cand = base <> T.pack (show i)
           in if Set.member cand used then go (i + 1) else cand

sanitizeIdent :: Text -> Text
sanitizeIdent t =
  let cleaned = T.map (\c -> if isAlphaNum c || c == '_' then c else '_') t
   in case T.uncons cleaned of
        Nothing -> "Schema"
        Just (c, _)
          | isAlpha c || c == '_' -> cleaned
          | otherwise -> "_" <> cleaned

buildDecls :: RenderOptions -> Map Text ZodExpr -> Map Text Text -> [Text] -> [ZodDecl]
buildDecls opts defs nameMap ordered =
  [ buildOne i rawName
  | (i, rawName) <- zip [0 :: Int ..] ordered
  ]
  where
    buildOne i rawName =
      let forwardOrSelf = Set.fromList (drop i ordered)
          rawExpr = Map.findWithDefault ZNever rawName defs
          (rewritten, usedLazy) = rewriteNonObjectCycles forwardOrSelf rawExpr
          typeName = Map.findWithDefault (sanitizeIdent rawName) rawName nameMap
          schemaName = typeName <> renderSchemaSuffix opts
       in ZodDecl
            { declRawName = rawName,
              declSchemaName = schemaName,
              declTypeName = typeName,
              declExpr = rewritten,
              declRecursive = usedLazy
            }

-- | Inside a ZObject field, references to forwardOrSelf are broken with a Zod v4
-- getter at render time. Outside a ZObject field (e.g., direct recursive array,
-- tuple, record, or union), insert ZLazy to break the cycle.
rewriteNonObjectCycles :: Set Text -> ZodExpr -> (ZodExpr, Bool)
rewriteNonObjectCycles forwardOrSelf = go False
  where
    go inGetter expr = case expr of
      ZRef n
        | not inGetter && Set.member n forwardOrSelf -> (ZLazy n, True)
        | otherwise -> (ZRef n, False)
      ZLazy n -> (ZLazy n, True)
      ZObject fields ->
        let step (ZodField fExpr fOpt fDesc) =
              let needsGetter = not (Set.disjoint (exprRefs fExpr) forwardOrSelf)
                  (fExpr', used) = go (inGetter || needsGetter) fExpr
               in (ZodField fExpr' fOpt fDesc, used)
            mapped = Map.map step fields
            fields' = Map.map fst mapped
            anyLazy = any snd (Map.elems mapped)
         in (ZObject fields', anyLazy)
      ZArray inner mMin uniq ->
        let (inner', u) = go inGetter inner
         in (ZArray inner' mMin uniq, u)
      ZTuple items ->
        let res = map (go inGetter) items
         in (ZTuple (map fst res), any snd res)
      ZRecord inner ->
        let (inner', u) = go inGetter inner
         in (ZRecord inner', u)
      ZNullable inner ->
        let (inner', u) = go inGetter inner
         in (ZNullable inner', u)
      ZUnion arms ->
        let res = map (go inGetter) arms
         in (ZUnion (map fst res), any snd res)
      ZDiscriminatedUnion k arms ->
        let res = map (go inGetter) arms
            arms' = map fst res
            anyLazy = any snd res
         in if any isLazyExpr arms'
              then (ZUnion arms', anyLazy)
              else (ZDiscriminatedUnion k arms', anyLazy)
      other -> (other, False)

    isLazyExpr (ZLazy _) = True
    isLazyExpr _ = False

renderZodSchema :: ZodSchema -> Text
renderZodSchema = renderZodSchemaWith defaultRenderOptions

renderZodSchemaWith :: RenderOptions -> ZodSchema -> Text
renderZodSchemaWith opts = renderZodModuleWith opts . buildZodModuleWith opts

renderFromJSON :: (FromJSON a) => Proxy a -> Text
renderFromJSON = renderZodSchema . fromJSONSchema

renderToJSON :: (ToJSON a) => Proxy a -> Text
renderToJSON = renderZodSchema . toJSONSchema

renderZodModule :: ZodModule -> Text
renderZodModule = renderZodModuleWith defaultRenderOptions

renderZodModuleWith :: RenderOptions -> ZodModule -> Text
renderZodModuleWith opts (ZodModule decls) =
  let schemaNames = Map.fromList [(declRawName d, declSchemaName d) | d <- decls]
      typeNames = Map.fromList [(declRawName d, declTypeName d) | d <- decls]
      orderedRaw = map declRawName decls
      header = ["import { z } from \"zod\";" | renderImportLine opts]
      blocks =
        [ renderDecl opts schemaNames typeNames (Set.fromList (drop i orderedRaw)) d
        | (i, d) <- zip [0 :: Int ..] decls
        ]
   in T.intercalate "\n\n" (header <> blocks) <> "\n"

renderDecl ::
  RenderOptions ->
  Map Text Text ->
  Map Text Text ->
  Set Text ->
  ZodDecl ->
  Text
renderDecl opts schemaNames typeNames forwardOrSelf d
  | declRecursive d =
      let tsType = renderTsType typeNames (declExpr d)
          body = renderExprAt 0 schemaNames forwardOrSelf (declExpr d)
          typeDecl = "export type " <> declTypeName d <> " = " <> tsType <> ";"
          constDecl =
            "export const "
              <> declSchemaName d
              <> ": z.ZodType<"
              <> declTypeName d
              <> "> = "
              <> body
              <> ";"
       in T.intercalate "\n" [typeDecl, constDecl]
  | otherwise =
      let body = renderExprAt 0 schemaNames forwardOrSelf (declExpr d)
          constDecl = "export const " <> declSchemaName d <> " = " <> body <> ";"
          typeDecl =
            [ "export type "
                <> declTypeName d
                <> " = z.infer<typeof "
                <> declSchemaName d
                <> ">;"
            | renderTypeAliases opts
            ]
       in T.intercalate "\n" (constDecl : typeDecl)

renderZodExpr :: Map Text Text -> ZodExpr -> Text
renderZodExpr schemaNames = renderExprAt 0 schemaNames Set.empty

renderExprAt :: Int -> Map Text Text -> Set Text -> ZodExpr -> Text
renderExprAt indent schemaNames forwardOrSelf = go indent
  where
    sp n = T.replicate n " "
    go _ (ZString Nothing) = "z.string()"
    go _ (ZString (Just fmt)) = case fmt of
      ZFmtUUID -> "z.uuid()"
      ZFmtDateTime -> "z.iso.datetime({ offset: true })"
      ZFmtDate -> "z.iso.date()"
      ZFmtEmail -> "z.email()"
      ZFmtURL -> "z.url()"
      ZFmtCustom _ -> "z.string()"
    go _ (ZNumber ZFloat) = "z.number()"
    go _ (ZNumber ZInt) = "z.int()"
    go _ ZBool = "z.boolean()"
    go _ ZNull = "z.null()"
    go _ ZNever = "z.never()"
    go _ (ZLiteral s) = "z.literal(" <> quoteJS s <> ")"
    go _ (ZEnum ss) = "z.enum([" <> T.intercalate ", " (map quoteJS ss) <> "])"
    go n (ZArray inner mMin _) =
      let base = "z.array(" <> go n inner <> ")"
       in case mMin of
            Just k | k > 0 -> base <> ".min(" <> T.pack (show k) <> ")"
            _ -> base
    go n (ZTuple items) =
      "z.tuple([" <> T.intercalate ", " (map (go n) items) <> "])"
    go n (ZRecord inner) =
      "z.record(z.string(), " <> go n inner <> ")"
    go n (ZObject fields)
      | Map.null fields = "z.object({})"
      | otherwise =
          let entries = map (renderField (n + 2)) (Map.toAscList fields)
           in "z.object({\n" <> T.intercalate "\n" entries <> "\n" <> sp n <> "})"
    go n (ZNullable inner) = go n inner <> ".nullable()"
    go n (ZUnion arms) =
      "z.union([" <> T.intercalate ", " (map (go n) arms) <> "])"
    go n (ZDiscriminatedUnion key arms) =
      "z.discriminatedUnion("
        <> quoteJS key
        <> ", ["
        <> T.intercalate ", " (map (go n) arms)
        <> "])"
    go _ (ZRef raw) = Map.findWithDefault raw raw schemaNames
    go _ (ZLazy raw) = "z.lazy(() => " <> Map.findWithDefault raw raw schemaNames <> ")"

    renderField n (key, ZodField fExpr fOpt fDesc) =
      let needsGetter = not (Set.disjoint (exprRefs fExpr) forwardOrSelf)
          propKey = formatPropKey key
          -- Inside a getter, nested refs are already deferred, so clear forwardOrSelf for children.
          innerIndent = if needsGetter then n + 2 else n
          renderedBase =
            if needsGetter
              then renderExprAt innerIndent schemaNames Set.empty fExpr
              else go n fExpr
          withOpt = if fOpt then renderedBase <> ".optional()" else renderedBase
          withDesc = case fDesc of
            Just d -> withOpt <> ".describe(" <> quoteJS d <> ")"
            Nothing -> withOpt
       in if needsGetter
            then
              sp n
                <> "get "
                <> propKey
                <> "() {\n"
                <> sp (n + 2)
                <> "return "
                <> withDesc
                <> ";\n"
                <> sp n
                <> "},"
            else sp n <> propKey <> ": " <> withDesc <> ","

-- | Render a TypeScript type expression for recursive non-object declarations that
-- require an explicit @z.ZodType<T>@ annotation.
renderTsType :: Map Text Text -> ZodExpr -> Text
renderTsType typeNames = go
  where
    go (ZString _) = "string"
    go (ZNumber _) = "number"
    go ZBool = "boolean"
    go ZNull = "null"
    go ZNever = "never"
    go (ZLiteral s) = quoteJS s
    go (ZEnum ss) = T.intercalate " | " (map quoteJS ss)
    go (ZArray inner _ _) = wrapAtomic (go inner) <> "[]"
    go (ZTuple items) = "[" <> T.intercalate ", " (map go items) <> "]"
    go (ZRecord inner) = "Record<string, " <> go inner <> ">"
    go (ZObject fields)
      | Map.null fields = "{}"
      | otherwise =
          "{ "
            <> T.intercalate "; " [formatPropKey k <> (if fieldOptional f then "?: " else ": ") <> go (fieldSchema f) | (k, f) <- Map.toAscList fields]
            <> " }"
    go (ZNullable inner) = go inner <> " | null"
    go (ZUnion arms) = T.intercalate " | " (map go arms)
    go (ZDiscriminatedUnion _ arms) = T.intercalate " | " (map go arms)
    go (ZRef raw) = Map.findWithDefault raw raw typeNames
    go (ZLazy raw) = Map.findWithDefault raw raw typeNames

    wrapAtomic t
      | T.isInfixOf " | " t = "(" <> t <> ")"
      | otherwise = t

formatPropKey :: Text -> Text
formatPropKey k
  | isValidJsIdent k = k
  | otherwise = quoteJS k

isValidJsIdent :: Text -> Bool
isValidJsIdent t = case T.uncons t of
  Nothing -> False
  Just (c, rest) ->
    (isAlpha c || c == '_' || c == '$')
      && T.all (\ch -> isAlphaNum ch || ch == '_' || ch == '$') rest

quoteJS :: Text -> Text
quoteJS t = "\"" <> T.concatMap escapeChar t <> "\""
  where
    escapeChar '"' = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c = T.singleton c
