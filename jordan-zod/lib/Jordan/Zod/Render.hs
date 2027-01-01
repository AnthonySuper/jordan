{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Renders 'ZodSchema' / 'ZodBundle' / 'ZodModule' into idiomatic Zod v4 TypeScript.
module Jordan.Zod.Render
  ( ZodUuidStyle (..),
    RenderOptions (..),
    defaultRenderOptions,
    buildZodModule,
    buildZodModuleWith,
    buildZodBundle,
    buildZodBundleWith,
    renderZodModule,
    renderZodModuleWith,
    renderZodSchema,
    renderZodSchemaWith,
    renderZodBundle,
    renderZodBundleWith,
    writeZodBundle,
    writeZodBundleWith,
    renderZodExpr,
    renderZodExprWith,
  )
where

import Data.Char (isAlpha, isAlphaNum, isDigit)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (foldl', partition)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Generics (Generic)
import Jordan.Zod.AST

data ZodUuidStyle
  = ZodUuid
  | ZodGuid
  deriving (Show, Eq, Ord, Generic)

data RenderOptions = RenderOptions
  { renderImportLine :: Bool,
    renderTypeAliases :: Bool,
    renderRootFallbackName :: Text,
    renderSchemaSuffix :: Text,
    renderBrandNamedPrimitives :: Bool,
    renderUuidStyle :: ZodUuidStyle
  }
  deriving (Show, Eq)

defaultRenderOptions :: RenderOptions
defaultRenderOptions =
  RenderOptions
    { renderImportLine = True,
      renderTypeAliases = True,
      renderRootFallbackName = "Root",
      renderSchemaSuffix = "Schema",
      renderBrandNamedPrimitives = False,
      renderUuidStyle = ZodUuid
    }

buildZodModule :: ZodSchema -> ZodModule
buildZodModule = buildZodModuleWith defaultRenderOptions

buildZodModuleWith :: RenderOptions -> ZodSchema -> ZodModule
buildZodModuleWith opts = buildZodBundleWith opts . zodSchema

buildZodBundle :: ZodBundle -> ZodModule
buildZodBundle = buildZodBundleWith defaultRenderOptions

buildZodBundleWith :: RenderOptions -> ZodBundle -> ZodModule
buildZodBundleWith opts bundle =
  let (roots, syntheticRoots, allDefs) = ensureBundleDefs (renderRootFallbackName opts) bundle
      reachable = reachableZodDefsMulti roots allDefs
      sccs = zodSCCs reachable
      orderedNames = concatMap (orderSCC reachable) sccs
      cyclicPeerMap = buildCyclicPeerMap sccs
      nameMap = assignTypeNames orderedNames
      decls = buildDecls opts syntheticRoots reachable cyclicPeerMap nameMap orderedNames
   in ZodModule decls

ensureBundleDefs :: Text -> ZodBundle -> (Set Text, Set Text, Map Text ZodExpr)
ensureBundleDefs fallback (ZodBundle namedRoots unnamedRoots defs) =
  foldl' addUnnamed (namedRoots, Set.empty, defs) unnamedRoots
  where
    addUnnamed (rootsAcc, synthAcc, defsAcc) expr =
      let fresh = pickFresh fallback defsAcc
       in (Set.insert fresh rootsAcc, Set.insert fresh synthAcc, Map.insert fresh expr defsAcc)

    pickFresh base m
      | not (Map.member base m) = base
      | otherwise = go (2 :: Int)
      where
        go i =
          let cand = base <> T.pack (show i)
           in if Map.member cand m then go (i + 1) else cand

reachableZodDefsMulti :: Set Text -> Map Text ZodExpr -> Map Text ZodExpr
reachableZodDefsMulti roots defs =
  let visited = go Set.empty (Set.toList roots)
   in Map.restrictKeys defs visited
  where
    go seen [] = seen
    go seen (n : ns)
      | Set.member n seen = go seen ns
      | otherwise =
          let seen' = Set.insert n seen
              next = maybe [] (Set.toList . zodExprRefs) (Map.lookup n defs)
           in go seen' (next <> ns)

zodSCCs :: Map Text ZodExpr -> [SCC Text]
zodSCCs defs =
  stronglyConnComp
    [ (name, name, Set.toList (zodExprRefs expr))
    | (name, expr) <- Map.toAscList defs
    ]

-- | Within a cyclic SCC, emit object schemas first so Zod v4 getter syntax
-- breaks cycles cleanly without requiring z.lazy on non-object peers.
orderSCC :: Map Text ZodExpr -> SCC Text -> [Text]
orderSCC _ (AcyclicSCC n) = [n]
orderSCC defs (CyclicSCC ns) =
  let (objs, nonObjs) = partition isObj ns
   in objs <> nonObjs
  where
    isObj n = case Map.lookup n defs of
      Just (ZObject _) -> True
      _ -> False

buildCyclicPeerMap :: [SCC Text] -> Map Text (Set Text)
buildCyclicPeerMap = foldl' step Map.empty
  where
    step acc (AcyclicSCC _) = acc
    step acc (CyclicSCC ns) =
      let peerSet = Set.fromList ns
       in foldl' (\m n -> Map.insert n peerSet m) acc ns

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
    lastSegment t =
      let seg = T.takeWhileEnd (/= '.') t
       in if T.null seg then t else seg
    pickUnique used base
      | not (Set.member base used) = base
      | otherwise = go (2 :: Int)
      where
        go i =
          let cand = base <> T.pack (show i)
           in if Set.member cand used then go (i + 1) else cand

sanitizeIdent :: Text -> Text
sanitizeIdent raw =
  let cleaned = T.map (\c -> if isAlphaNum c || c == '_' then c else '_') raw
      collapsed = T.dropAround (== '_') cleaned
   in case T.uncons collapsed of
        Nothing -> "SchemaType"
        Just (c, _)
          | isDigit c -> "_" <> collapsed
          | isTsReserved collapsed -> collapsed <> "Type"
          | otherwise -> collapsed

isTsReserved :: Text -> Bool
isTsReserved =
  (`Set.member` reserved)
  where
    reserved =
      Set.fromList
        [ "break", "case", "catch", "class", "const", "continue", "debugger",
          "default", "delete", "do", "else", "enum", "export", "extends",
          "false", "finally", "for", "function", "if", "import", "in",
          "instanceof", "new", "null", "return", "super", "switch", "this",
          "throw", "true", "try", "typeof", "var", "void", "while", "with",
          "yield", "let", "static", "implements", "interface", "package",
          "private", "protected", "public", "type", "unknown", "never",
          "any", "string", "number", "boolean", "object", "symbol", "bigint"
        ]

buildDecls ::
  RenderOptions ->
  Set Text ->
  Map Text ZodExpr ->
  Map Text (Set Text) ->
  Map Text Text ->
  [Text] ->
  [ZodDecl]
buildDecls opts syntheticRoots defs cyclicPeerMap nameMap = go Set.empty
  where
    go _ [] = []
    go declared (raw : rest) =
      let typeName = fromMaybe (sanitizeIdent raw) (Map.lookup raw nameMap)
          schemaIdent = typeName <> renderSchemaSuffix opts
          expr = fromMaybe ZNever (Map.lookup raw defs)
          peers = Map.findWithDefault Set.empty raw cyclicPeerMap
          decl =
            ZodDecl
              { zodDeclRawName = raw,
                zodDeclTypeName = typeName,
                zodDeclSchemaName = schemaIdent,
                zodDeclExpr = expr,
                zodDeclIsNamed = not (Set.member raw syntheticRoots),
                zodDeclCyclicPeers = peers,
                zodDeclDeclaredBefore = declared
              }
       in decl : go (Set.insert raw declared) rest

renderZodSchema :: ZodSchema -> Text
renderZodSchema = renderZodSchemaWith defaultRenderOptions

renderZodSchemaWith :: RenderOptions -> ZodSchema -> Text
renderZodSchemaWith opts = renderZodModuleWith opts . buildZodModuleWith opts

renderZodBundle :: ZodBundle -> Text
renderZodBundle = renderZodBundleWith defaultRenderOptions

renderZodBundleWith :: RenderOptions -> ZodBundle -> Text
renderZodBundleWith opts = renderZodModuleWith opts . buildZodBundleWith opts

writeZodBundle :: FilePath -> ZodBundle -> IO ()
writeZodBundle = writeZodBundleWith defaultRenderOptions

writeZodBundleWith :: RenderOptions -> FilePath -> ZodBundle -> IO ()
writeZodBundleWith opts path bundle =
  TIO.writeFile path (renderZodBundleWith opts bundle)

renderZodModule :: ZodModule -> Text
renderZodModule = renderZodModuleWith defaultRenderOptions

renderZodModuleWith :: RenderOptions -> ZodModule -> Text
renderZodModuleWith opts (ZodModule decls) =
  let schemaNameMap =
        Map.fromList [(zodDeclRawName d, zodDeclSchemaName d) | d <- decls]
      importSection = ["import { z } from \"zod\";" | renderImportLine opts]
      declSections = map (renderDecl opts schemaNameMap) decls
      sections = importSection <> declSections
   in if null sections
        then ""
        else T.intercalate "\n\n" sections <> "\n"

renderDecl :: RenderOptions -> Map Text Text -> ZodDecl -> Text
renderDecl opts schemaNameMap decl =
  let rawBody =
        renderExprWith
          opts
          0
          schemaNameMap
          (zodDeclCyclicPeers decl)
          (zodDeclDeclaredBefore decl)
          False
          (zodDeclExpr decl)
      body =
        if renderBrandNamedPrimitives opts && zodDeclIsNamed decl && isPrimitiveExpr (zodDeclExpr decl)
          then rawBody <> ".brand<" <> quoteTS (zodDeclTypeName decl) <> ">()"
          else rawBody
      constLine = "export const " <> zodDeclSchemaName decl <> " = " <> body <> ";"
      typeLine =
        "export type "
          <> zodDeclTypeName decl
          <> " = z.infer<typeof "
          <> zodDeclSchemaName decl
          <> ">;"
   in if renderTypeAliases opts
        then constLine <> "\n" <> typeLine
        else constLine

isPrimitiveExpr :: ZodExpr -> Bool
isPrimitiveExpr = \case
  ZString _ -> True
  ZNumber _ -> True
  ZBoolean -> True
  _ -> False

-- | Render a standalone 'ZodExpr' without module declarations.
renderZodExpr :: ZodExpr -> Text
renderZodExpr = renderZodExprWith defaultRenderOptions

-- | Render a standalone 'ZodExpr' with explicit 'RenderOptions'.
renderZodExprWith :: RenderOptions -> ZodExpr -> Text
renderZodExprWith opts = renderExprWith opts 0 Map.empty Set.empty Set.empty False

renderExprWith ::
  RenderOptions ->
  Int ->
  Map Text Text ->
  Set Text ->
  Set Text ->
  Bool ->
  ZodExpr ->
  Text
renderExprWith opts indent schemaNameMap cyclicPeers declaredBefore inGetter = go
  where
    ind n = T.replicate (n * 2) " "

    go = \case
      ZString Nothing -> "z.string()"
      ZString (Just fmt) -> case fmt of
        ZUUID -> case renderUuidStyle opts of
          ZodUuid -> "z.uuid()"
          ZodGuid -> "z.guid()"
        ZDateTime -> "z.iso.datetime({ offset: true })"
        ZDate -> "z.iso.date()"
        ZTime -> "z.iso.time()"
        ZEmail -> "z.email()"
        ZUrl -> "z.url()"
        ZIPv4 -> "z.ipv4()"
        ZIPv6 -> "z.ipv6()"
      ZNumber ZFloat -> "z.number()"
      ZNumber ZInt -> "z.int()"
      ZNumber ZInt32 -> "z.int32()"
      ZBoolean -> "z.boolean()"
      ZNull -> "z.null()"
      ZNever -> "z.never()"
      ZLiteral t -> "z.literal(" <> quoteTS t <> ")"
      ZEnum lits ->
        "z.enum([" <> T.intercalate ", " (map quoteTS lits) <> "])"
      ZArray item minI uniq ->
        let base = "z.array(" <> go item <> ")"
            withMin = case minI of
              Nothing -> base
              Just n -> base <> ".min(" <> T.pack (show n) <> ")"
         in if uniq
              then withMin <> ".refine((items) => new Set(items).size === items.length, { message: \"Array items must be unique\" })"
              else withMin
      ZTuple items ->
        "z.tuple([" <> T.intercalate ", " (map go items) <> "])"
      ZRecord val ->
        "z.record(z.string(), " <> go val <> ")"
      ZNullable inner ->
        go inner <> ".nullable()"
      ZUnion branches ->
        "z.union([" <> T.intercalate ", " (map go branches) <> "])"
      ZDiscriminatedUnion prop branches ->
        "z.discriminatedUnion("
          <> quoteTS prop
          <> ", ["
          <> T.intercalate ", " (map go branches)
          <> "])"
      ZRef raw ->
        let target = fromMaybe (sanitizeIdent raw <> "Schema") (Map.lookup raw schemaNameMap)
            needsLazy = not inGetter && not (Set.member raw declaredBefore) && Set.member raw cyclicPeers
         in if needsLazy
              then "z.lazy(() => " <> target <> ")"
              else target
      ZObject fields
        | Map.null fields -> "z.object({})"
        | otherwise ->
            let renderedFields =
                  [ renderField (indent + 1) k f
                  | (k, f) <- Map.toAscList fields
                  ]
             in "z.object({\n"
                  <> T.intercalate "\n" renderedFields
                  <> "\n"
                  <> ind indent
                  <> "})"

    renderField fieldIndent key (ZodField expr isOpt mDesc) =
      let usesGetter =
            not (Set.null cyclicPeers)
              && not (Set.disjoint (zodExprRefs expr) cyclicPeers)
          innerExpr =
            renderExprWith
              opts
              (if usesGetter then fieldIndent + 1 else fieldIndent)
              schemaNameMap
              cyclicPeers
              declaredBefore
              (inGetter || usesGetter)
              expr
          withOpt = if isOpt then innerExpr <> ".optional()" else innerExpr
          withDesc = case mDesc of
            Nothing -> withOpt
            Just d -> withOpt <> ".describe(" <> quoteTS d <> ")"
          propKey = formatPropKey key
       in if usesGetter
            then
              ind fieldIndent
                <> "get "
                <> propKey
                <> "() {\n"
                <> ind (fieldIndent + 1)
                <> "return "
                <> withDesc
                <> ";\n"
                <> ind fieldIndent
                <> "},"
            else
              ind fieldIndent <> propKey <> ": " <> withDesc <> ","

formatPropKey :: Text -> Text
formatPropKey k
  | isValidJsIdent k = k
  | otherwise = quoteTS k

isValidJsIdent :: Text -> Bool
isValidJsIdent t = case T.uncons t of
  Nothing -> False
  Just (c, rest) ->
    (isAlpha c || c == '_' || c == '$')
      && T.all (\ch -> isAlphaNum ch || ch == '_' || ch == '$') rest

quoteTS :: Text -> Text
quoteTS t = "\"" <> T.concatMap escapeChar t <> "\""
  where
    escapeChar = \case
      '\\' -> "\\\\"
      '"' -> "\\\""
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      c -> T.singleton c
