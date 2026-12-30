{-# LANGUAGE CPP #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Provides orphan instances for Jordan servant combinators that allow the generation of documentation.
module Jordan.Servant.OpenApi where

import Control.Lens
import qualified Data.Aeson as Aeson
import Data.OpenApi.Declare
import Data.OpenApi.Internal
import Data.OpenApi.Lens
import Data.OpenApi.Operation
import Data.OpenApi.ParamSchema
import Data.OpenApi.Schema
import qualified Data.OpenApi.Schema.Validation as OpenApiVal
import Data.Proxy (Proxy (..))
import qualified Data.Text as T
import Data.Typeable
import GHC.TypeLits
import Jordan
import Jordan.OpenAPI
import Jordan.Servant
import Jordan.Servant.Query (parseDeepQuery)
import Jordan.Types.JSONError
import Network.HTTP.Media
import Servant.API
import Servant.API.ContentTypes
import Servant.API.Modifiers
import Servant.OpenApi.Internal
#if MIN_VERSION_servant(0,20,2)
import Servant.API.QueryString (DeepQuery)
#endif

instance (ToJSON a, Typeable a) => ToSchema (ViaJordan a) where
  declareNamedSchema (Proxy :: Proxy (ViaJordan a)) = getToNamed (Proxy :: Proxy a)

-- | Validate that a value serialized with Jordan's 'ToJSON' conforms to its
-- Jordan-generated OpenAPI schema.
validateJordanToJSON :: forall a. (ToJSON a) => a -> [OpenApiVal.ValidationError]
validateJordanToJSON val =
  let (defs, named) = runDeclare (getToNamed (Proxy @a)) mempty
   in case Aeson.eitherDecode (toJSONViaBuilder val) of
        Left err -> ["Jordan ToJSON produced invalid JSON: " <> err]
        Right jsonVal -> OpenApiVal.validateJSON defs (_namedSchemaSchema named) jsonVal

instance forall a sub baseKey mods. (HasOpenApi sub, FromJSON a, KnownSymbol baseKey, SBoolI (FoldRequired mods)) => HasOpenApi (JordanQuery' baseKey mods a :> sub) where
  toOpenApi _ =
    toOpenApi (Proxy :: Proxy sub)
      & addParam parameter
      & setResponseWith (<>) 400 queryErrorResponse
      & components . schemas %~ (<> defs)
    where
      (defs, ref) = runDeclare (getFromRef (Proxy @a)) mempty
      parameter :: Param
      parameter =
        mempty
          & name .~ T.pack (symbolVal $ Proxy @baseKey)
          & in_ .~ ParamQuery
          & style ?~ StyleDeepObject
          & explode ?~ True
          & allowReserved ?~ False
          & schema ?~ ref
          & required ?~ isRequired
      queryErrorResponse =
        pure $
          mempty & content . at ("application" // "vnd.jordan.query-error+json") . non mempty . schema ?~ Inline s
      s :: Schema
      s = toParamSchema (Proxy :: Proxy String)
      isRequired = case sbool @(FoldRequired mods) of
        STrue -> True
        SFalse -> False

#if MIN_VERSION_servant(0,20,2)
instance forall a sub baseKey. (HasOpenApi sub, FromJSON a, KnownSymbol baseKey) => HasOpenApi (DeepQuery baseKey (ViaJordan a) :> sub) where
  toOpenApi _ =
    toOpenApi (Proxy :: Proxy sub)
      & addParam parameter
      & components . schemas %~ (<> defs)
    where
      (defs, ref) = runDeclare (getFromRef (Proxy @a)) mempty
      isRequired = case parseDeepQuery @a [] of
        Left _ -> True
        Right _ -> False
      parameter :: Param
      parameter =
        mempty
          & name .~ T.pack (symbolVal $ Proxy @baseKey)
          & in_ .~ ParamQuery
          & style ?~ StyleDeepObject
          & explode ?~ True
          & allowReserved ?~ False
          & schema ?~ ref
          & required ?~ isRequired
#endif

errorResponse :: Declare (Definitions Schema) Response
errorResponse = do
  ref <- getToRef (Proxy :: Proxy JSONError)
  pure $ mempty & content . at ("application" // "vnd.jordan.body-error+json") . non mempty . schema ?~ ref

instance forall a sub. (HasOpenApi sub, FromJSON a) => HasOpenApi (ReportingRequestBody a :> sub) where
  toOpenApi _ =
    toOpenApi (Proxy :: Proxy sub)
      & addRequestBody reqBody
      & addErrorResponse
      & components . schemas %~ (<> defs)
    where
      (defs, ref) = runDeclare (getFromRef (Proxy :: Proxy a)) mempty
      reqBody :: RequestBody =
        mempty
          { _requestBodyContent = [("application" // "json", mediaType)],
            _requestBodyRequired = Just True
          }
      mediaType :: MediaTypeObject =
        mempty
          { _mediaTypeObjectSchema = Just ref
          }
      addErrorResponse = setResponseWith (<>) 400 errorResponse
