{-# LANGUAGE ScopedTypeVariables #-}

-- | Pure Zod v4 TypeScript schema emitter built atop 'Jordan.Schema'.
module Jordan.Zod
  ( -- * Zod AST
    ZodNumberKind (..),
    ZodStringFormat (..),
    ZodField (..),
    ZodExpr (..),
    ZodSchema (..),
    ZodDecl (..),
    ZodModule (..),
    fromJordanSchema,
    translateTypeDef,
    zodExprRefs,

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
    RenderOptions (..),
    defaultRenderOptions,
    buildZodModule,
    buildZodModuleWith,
    renderZodModule,
    renderZodModuleWith,
    renderZodSchema,
    renderZodSchemaWith,
    renderZodExpr,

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
