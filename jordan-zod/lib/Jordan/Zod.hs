module Jordan.Zod
  ( -- * Zod AST
    ZodNumberKind (..),
    ZodStringFormat (..),
    ZodField (..),
    ZodExpr (..),
    ZodSchema (..),
    ZodDecl (..),
    ZodModule (..),
    simplifyExpr,
    simplifySchema,

    -- * Interpreting FromJSON and ToJSON
    fromJSONSchema,
    toJSONSchema,
    buildZodSchema,

    -- * Rendering TypeScript & Zod
    RenderOptions (..),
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

    -- * Structural Parity Checking
    ParityOptions (..),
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

import Jordan.Zod.AST
import Jordan.Zod.Interpret
import Jordan.Zod.Parity
import Jordan.Zod.Render
