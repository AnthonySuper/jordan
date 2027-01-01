{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Pure Zod v4 TypeScript schema emitter built atop 'Jordan.Schema'.
module Jordan.Zod
  ( -- * Zod AST
    ZodNumberKind (..),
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

    -- * Multi-Root Bundles
    zodSchema,
    zodNamedSchema,
    zodFromJSON,
    zodToJSON,
    zodNamedFromJSON,
    zodNamedToJSON,
    ZodBundleResult (..),
    zodBundleOk,
    zodBidirectional,
    zodBidirectionalWith,
    zodNamedBidirectional,
    zodNamedBidirectionalWith,
    buildZodBundle,
    buildZodBundleWith,
    renderZodBundle,
    renderZodBundleWith,
    writeZodBundle,
    writeZodBundleWith,
    renderZodBundleResult,
    renderZodBundleResultWith,
    writeZodBundleResult,
    writeZodBundleResultWith,

    -- * Directional Generators
    fromJSONZod,
    toJSONZod,
    renderFromJSON,
    renderToJSON,

    -- * Parity-Checked Bidirectional Generators
    bidirectionalZod,
    bidirectionalZodWith,
    renderBidirectional,
    renderBidirectionalWith,

    -- * Rendering Options & Helpers
    ZodUuidStyle (..),
    RenderOptions (..),
    defaultRenderOptions,
    buildZodModule,
    buildZodModuleWith,
    renderZodModule,
    renderZodModuleWith,
    renderZodSchema,
    renderZodSchemaWith,
    renderZodExpr,
    renderZodExprWith,

    -- * Re-exports from Jordan.Schema for Parity Checking
    ParityOptions (..),
    defaultParityOptions,
    strictParityOptions,
    SchemaDiff (..),
    DiffKind (..),
    PathStep (..),
    DiffPath,
    renderSchemaDiff,
    renderSchemaDiffs,
  )
where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Generics (Generic)
import Jordan.FromJSON.Class (FromJSON)
import Jordan.Schema
  ( DiffKind (..),
    DiffPath,
    ParityOptions (..),
    PathStep (..),
    SchemaDiff (..),
    checkSchemaParity,
    checkSchemaParityWith,
    defaultParityOptions,
    fromJSONSchema,
    renderSchemaDiff,
    renderSchemaDiffs,
    strictParityOptions,
    toJSONSchema,
  )
import Jordan.ToJSON.Class (ToJSON)
import Jordan.Zod.AST
import Jordan.Zod.Render

-- | Derive a 'ZodSchema' from a type's 'FromJSON' instance.
fromJSONZod :: (FromJSON a) => Proxy a -> ZodSchema
fromJSONZod = fromJordanSchema . fromJSONSchema

-- | Derive a 'ZodSchema' from a type's 'ToJSON' instance.
toJSONZod :: (ToJSON a) => Proxy a -> ZodSchema
toJSONZod = fromJordanSchema . toJSONSchema

-- | Render a type's 'FromJSON' schema directly to Zod v4 TypeScript.
renderFromJSON :: (FromJSON a) => Proxy a -> Text
renderFromJSON = renderZodSchema . fromJSONZod

-- | Render a type's 'ToJSON' schema directly to Zod v4 TypeScript.
renderToJSON :: (ToJSON a) => Proxy a -> Text
renderToJSON = renderZodSchema . toJSONZod

-- | Verify 'FromJSON' / 'ToJSON' parity using 'defaultParityOptions' and return
-- the resulting 'ZodSchema'.
bidirectionalZod :: (FromJSON a, ToJSON a) => Proxy a -> Either [SchemaDiff] ZodSchema
bidirectionalZod = fmap fromJordanSchema . checkSchemaParity

-- | Like 'bidirectionalZod', with explicit 'ParityOptions'.
bidirectionalZodWith :: (FromJSON a, ToJSON a) => ParityOptions -> Proxy a -> Either [SchemaDiff] ZodSchema
bidirectionalZodWith opts = fmap fromJordanSchema . checkSchemaParityWith opts

-- | Verify 'FromJSON' / 'ToJSON' parity and render directly to Zod v4 TypeScript.
renderBidirectional :: (FromJSON a, ToJSON a) => Proxy a -> Either [SchemaDiff] Text
renderBidirectional = fmap renderZodSchema . bidirectionalZod

-- | Like 'renderBidirectional', with explicit 'ParityOptions' and 'RenderOptions'.
renderBidirectionalWith ::
  (FromJSON a, ToJSON a) =>
  ParityOptions ->
  RenderOptions ->
  Proxy a ->
  Either [SchemaDiff] Text
renderBidirectionalWith pOpts rOpts =
  fmap (renderZodSchemaWith rOpts) . bidirectionalZodWith pOpts

-- | Accumulating parity result for composing multiple bidirectional schemas
-- into a single 'ZodBundle'. Unlike 'Either', '(<>)''s 'Semigroup' instance
-- collects all 'SchemaDiff's across failing schemas rather than short-circuiting.
newtype ZodBundleResult = ZodBundleResult
  { unZodBundleResult :: Either [SchemaDiff] ZodBundle
  }
  deriving (Show, Eq, Generic)

instance Semigroup ZodBundleResult where
  ZodBundleResult (Right a) <> ZodBundleResult (Right b) = ZodBundleResult (Right (a <> b))
  ZodBundleResult (Left e1) <> ZodBundleResult (Left e2) = ZodBundleResult (Left (e1 <> e2))
  ZodBundleResult (Left e) <> ZodBundleResult (Right _) = ZodBundleResult (Left e)
  ZodBundleResult (Right _) <> ZodBundleResult (Left e) = ZodBundleResult (Left e)

instance Monoid ZodBundleResult where
  mempty = ZodBundleResult (Right mempty)

zodBundleOk :: ZodBundle -> ZodBundleResult
zodBundleOk = ZodBundleResult . Right

zodFromJSON :: (FromJSON a) => Proxy a -> ZodBundle
zodFromJSON = zodSchema . fromJSONZod

zodToJSON :: (ToJSON a) => Proxy a -> ZodBundle
zodToJSON = zodSchema . toJSONZod

zodNamedFromJSON :: (FromJSON a) => Text -> Proxy a -> ZodBundle
zodNamedFromJSON name = zodNamedSchema name . fromJSONZod

zodNamedToJSON :: (ToJSON a) => Text -> Proxy a -> ZodBundle
zodNamedToJSON name = zodNamedSchema name . toJSONZod

zodBidirectional :: (FromJSON a, ToJSON a) => Proxy a -> ZodBundleResult
zodBidirectional = ZodBundleResult . fmap zodSchema . bidirectionalZod

zodBidirectionalWith :: (FromJSON a, ToJSON a) => ParityOptions -> Proxy a -> ZodBundleResult
zodBidirectionalWith opts = ZodBundleResult . fmap zodSchema . bidirectionalZodWith opts

zodNamedBidirectional :: (FromJSON a, ToJSON a) => Text -> Proxy a -> ZodBundleResult
zodNamedBidirectional name = ZodBundleResult . fmap (zodNamedSchema name) . bidirectionalZod

zodNamedBidirectionalWith :: (FromJSON a, ToJSON a) => ParityOptions -> Text -> Proxy a -> ZodBundleResult
zodNamedBidirectionalWith opts name = ZodBundleResult . fmap (zodNamedSchema name) . bidirectionalZodWith opts

renderZodBundleResult :: ZodBundleResult -> Either [SchemaDiff] Text
renderZodBundleResult = renderZodBundleResultWith defaultRenderOptions

renderZodBundleResultWith :: RenderOptions -> ZodBundleResult -> Either [SchemaDiff] Text
renderZodBundleResultWith opts = fmap (renderZodBundleWith opts) . unZodBundleResult

writeZodBundleResult :: FilePath -> ZodBundleResult -> IO (Either [SchemaDiff] ())
writeZodBundleResult = writeZodBundleResultWith defaultRenderOptions

writeZodBundleResultWith :: RenderOptions -> FilePath -> ZodBundleResult -> IO (Either [SchemaDiff] ())
writeZodBundleResultWith opts path (ZodBundleResult res) = case res of
  Left errs -> pure (Left errs)
  Right bundle -> Right <$> writeZodBundleWith opts path bundle
