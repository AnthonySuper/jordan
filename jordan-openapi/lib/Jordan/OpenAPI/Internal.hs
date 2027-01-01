{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Internal module that translates 'Jordan.Schema.JordanSchema' into OpenAPI 3 schemas.
module Jordan.OpenAPI.Internal
  ( getFromNamed,
    getFromRef,
    getToNamed,
    getToRef,
    jordanSchemaToNamed,
    jordanSchemaToRef,
    typeDefToSchema,
    typeDefToReferenced,
    encodeRefName,
  )
where

import Control.Monad (forM_, unless)
import qualified Data.Aeson.Types as Aeson
#if MIN_VERSION_openapi3(3,2,5)
import qualified Data.HashMap.Strict.InsOrd.Compat as InsOrd
#else
import qualified Data.HashMap.Strict.InsOrd as InsOrd
#endif
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.OpenApi.Declare (Declare, declare, looks)
import Data.OpenApi.Internal
  ( AdditionalProperties (..),
    Definitions,
    Discriminator (..),
    NamedSchema (..),
    OpenApiItems (..),
    OpenApiType (..),
    Reference (..),
    Referenced (..),
    Schema (..),
  )
import Data.OpenApi.Optics ()
import Data.Proxy (Proxy (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Jordan.FromJSON.Class (FromJSON)
import Jordan.Schema
  ( DiscriminatorInfo (..),
    JordanSchema (..),
    SchemaField (..),
    TypeDefinition (..),
    collapseStringEnum,
    fromJSONSchema,
    inferDiscriminator,
    toJSONSchema,
  )
import Jordan.ToJSON.Class (ToJSON)
import Network.HTTP.Types.URI (urlEncode)
import Optics.Operators ((.~), (?~), (^.))
import Optics.Optic ((&))

encodeRefName :: Text -> Text
encodeRefName = decodeUtf8 . urlEncode False . encodeUtf8

addDescription :: Text -> Referenced Schema -> Referenced Schema
addDescription text = \case
  Ref ref ->
    Inline $
      mempty
        & (#_schemaDescription ?~ text)
          . (#_schemaOneOf ?~ [Ref ref])
  Inline sc -> Inline $ case sc ^. #_schemaDescription of
    Nothing -> (#_schemaDescription ?~ text) sc
    Just _ ->
      mempty
        & (#_schemaDescription ?~ text)
          . (#_schemaOneOf ?~ [Inline sc])

emptyOpenApiSchema :: Schema
emptyOpenApiSchema =
  let strSchema = (#_schemaType ?~ OpenApiString) mempty
      boolSchema = (#_schemaType ?~ OpenApiBoolean) mempty
   in (#_schemaAllOf ?~ [Inline strSchema, Inline boolSchema]) mempty

-- | Translate a 'TypeDefinition' into a 'Referenced Schema'.
typeDefToReferenced :: Map Text TypeDefinition -> TypeDefinition -> Referenced Schema
typeDefToReferenced defs = \case
  JordanRef name -> Ref (Reference (encodeRefName name))
  other -> Inline (typeDefToSchema defs other)

-- | Translate a 'TypeDefinition' into an OpenAPI 3 'Schema'.
typeDefToSchema :: Map Text TypeDefinition -> TypeDefinition -> Schema
typeDefToSchema defs = go
  where
    go = \case
      JordanString -> (#_schemaType ?~ OpenApiString) mempty
      JordanNum -> (#_schemaType ?~ OpenApiNumber) mempty
      JordanInt -> (#_schemaType ?~ OpenApiInteger) mempty
      JordanBool -> (#_schemaType ?~ OpenApiBoolean) mempty
      JordanNull -> (#_schemaType ?~ OpenApiNull) mempty
      JordanEmpty -> emptyOpenApiSchema
      JordanLiteral t ->
        mempty
          & (#_schemaType ?~ OpenApiString)
            . (#_schemaEnum ?~ [Aeson.String t])
      JordanRef name ->
        case Map.lookup name defs of
          Just target -> go target
          Nothing -> (#_schemaOneOf ?~ [Ref (Reference (encodeRefName name))]) mempty
      JordanFormatted fmt inner ->
        (#_schemaFormat ?~ fmt) (go inner)
      JordanDictionary valTy ->
        mempty
          & (#_schemaType ?~ OpenApiObject)
            . (#_schemaAdditionalProperties ?~ AdditionalPropertiesSchema (typeDefToReferenced defs valTy))
      JordanArray item minI uniq ->
        let base =
              mempty
                & (#_schemaType ?~ OpenApiArray)
                  . (#_schemaItems ?~ OpenApiItemsObject (typeDefToReferenced defs item))
            withMin = maybe id (\n -> #_schemaMinItems ?~ n) minI base
         in if uniq then (#_schemaUniqueItems ?~ True) withMin else withMin
      JordanTuple items ->
        mempty
          & (#_schemaType ?~ OpenApiArray)
            . (#_schemaItems ?~ OpenApiItemsArray (map (typeDefToReferenced defs) items))
      JordanObject fields ->
        let props =
              InsOrd.fromList
                [ (k, maybe id addDescription (fieldDescription f) (typeDefToReferenced defs (fieldType f)))
                | (k, f) <- Map.toAscList fields
                ]
            reqs = [k | (k, f) <- Map.toAscList fields, fieldRequired f]
         in mempty
              & (#_schemaType ?~ OpenApiObject)
                . (#_schemaProperties .~ props)
                . (#_schemaRequired .~ reqs)
      JordanOneOf rawBranches ->
        let flat = flattenOneOf rawBranches
         in case flat of
              [] -> emptyOpenApiSchema
              [single] -> go single
              many ->
                case collapseStringEnum many of
                  Just lits ->
                    mempty
                      & (#_schemaType ?~ OpenApiString)
                        . (#_schemaEnum ?~ map Aeson.String lits)
                  Nothing ->
                    let base = (#_schemaOneOf ?~ map (typeDefToReferenced defs) many) mempty
                     in case inferDiscriminator defs many of
                          Just (DiscriminatorInfo prop mapping) ->
                            let disc =
                                  Discriminator
                                    prop
                                    ( InsOrd.fromList
                                        [ (tag, "#/components/schemas/" <> encodeRefName refName)
                                        | (tag, refName) <- mapping
                                        ]
                                    )
                             in (#_schemaDiscriminator ?~ disc) base
                          Nothing -> base

    flattenOneOf = concatMap $ \case
      JordanEmpty -> []
      JordanOneOf xs -> flattenOneOf xs
      x -> [x]

orderedRefs :: TypeDefinition -> [Text]
orderedRefs = \case
  JordanRef r -> [r]
  JordanFormatted _ inner -> orderedRefs inner
  JordanDictionary v -> orderedRefs v
  JordanArray item _ _ -> orderedRefs item
  JordanTuple items -> concatMap orderedRefs items
  JordanObject fields -> concatMap (orderedRefs . fieldType) (Map.elems fields)
  JordanOneOf bs -> concatMap orderedRefs bs
  _ -> []

collectReachable :: [Text] -> Map Text TypeDefinition -> [(Text, TypeDefinition)]
collectReachable roots defs = snd (go Set.empty roots)
  where
    go seen [] = (seen, [])
    go seen (n : ns)
      | Set.member n seen = go seen ns
      | otherwise =
          case Map.lookup n defs of
            Nothing -> go (Set.insert n seen) ns
            Just td ->
              let seen1 = Set.insert n seen
                  (seen2, children) = go seen1 (orderedRefs td)
                  (seen3, rest) = go seen2 ns
               in (seen3, (n, td) : children <> rest)

declareDefs :: Map Text TypeDefinition -> [(Text, TypeDefinition)] -> Declare (Definitions Schema) ()
declareDefs allDefs toDeclare =
  forM_ toDeclare $ \(rawName, td) -> do
    let encName = encodeRefName rawName
    known <- looks (InsOrd.member encName)
    unless known $
      declare (InsOrd.singleton encName (typeDefToSchema allDefs td))

-- | Translate a 'JordanSchema' into a 'NamedSchema' in the OpenAPI 'Declare' monad.
-- Declares all referenced definitions (including the root if it is referenced recursively).
jordanSchemaToNamed :: JordanSchema -> Declare (Definitions Schema) NamedSchema
jordanSchemaToNamed (JordanSchema mName root defs) = do
  let needed = collectReachable (orderedRefs root) defs
  declareDefs defs needed
  pure $ NamedSchema (fmap encodeRefName mName) (typeDefToSchema defs root)

-- | Translate a 'JordanSchema' into a 'Referenced Schema' in the OpenAPI 'Declare' monad.
jordanSchemaToRef :: JordanSchema -> Declare (Definitions Schema) (Referenced Schema)
jordanSchemaToRef js@(JordanSchema mName root defs) = case mName of
  Just rawName -> do
    let encName = encodeRefName rawName
        allDefs = Map.insertWith (\_ old -> old) rawName root defs
        needed = collectReachable [rawName] allDefs
    declareDefs allDefs needed
    pure $ Ref (Reference encName)
  Nothing -> Inline . (^. #_namedSchemaSchema) <$> jordanSchemaToNamed js

-- | Get documentation for a type that implements 'Jordan.FromJSON.Class.FromJSON', in the @Declare@ environment.
--
-- This will be inline documentation, i.e., it will be named but not stored in the schema definitions.
getFromNamed :: forall a. (FromJSON a) => Proxy a -> Declare (Definitions Schema) NamedSchema
getFromNamed = jordanSchemaToNamed . fromJSONSchema

-- | Get documentation for a type that implements 'Jordan.FromJSON.Class.FromJSON'.
--
-- This will store the type in the schemas key of the schema definitions, and give back a reference to it.
getFromRef :: forall a. (FromJSON a) => Proxy a -> Declare (Definitions Schema) (Referenced Schema)
getFromRef = jordanSchemaToRef . fromJSONSchema

-- | Get documentation for a type that implements 'Jordan.ToJSON.Class.ToJSON', in the @Declare@ environment.
--
-- This will be inline documentation, i.e., it will be named but not stored in the schema definitions.
getToNamed :: forall a. (ToJSON a) => Proxy a -> Declare (Definitions Schema) NamedSchema
getToNamed = jordanSchemaToNamed . toJSONSchema

-- | Get documentation for a type that implements 'Jordan.ToJSON.Class.ToJSON'.
--
-- This will store the type in the schemas key of the schema definitions, then give back a reference to it.
getToRef :: forall a. (ToJSON a) => Proxy a -> Declare (Definitions Schema) (Referenced Schema)
getToRef = jordanSchemaToRef . toJSONSchema
