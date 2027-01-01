{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Control.Exception (bracket)
import Data.Int (Int32, Int64)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Jordan.Schema (JordanSchema (..), TypeDefinition (..))
import Jordan.Zod
import Jordan.Zod.SpecDefs
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import Test.Hspec

main :: IO ()
main = hspec $ do
  describe "primitives, formats, and collections" $ do
    it "emits Zod v4 primitives and format helpers" $ do
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @Text))) `shouldBe` "z.string()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @Bool))) `shouldBe` "z.boolean()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @()))) `shouldBe` "z.null()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @Scientific))) `shouldBe` "z.number()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @Int))) `shouldBe` "z.int()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @Int32))) `shouldBe` "z.int32()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @Int64))) `shouldBe` "z.int()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @Double))) `shouldBe` "z.number()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @UUID))) `shouldBe` "z.uuid()"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @UTCTime))) `shouldBe` "z.iso.datetime({ offset: true })"

    it "emits arrays, NonEmpty .min(1), Set uniqueness refine, tuples, and records" $ do
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @[Int]))) `shouldBe` "z.array(z.int())"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @(NonEmpty Text)))) `shouldBe` "z.array(z.string()).min(1)"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @(Set Int))))
        `shouldSatisfy` T.isInfixOf "new Set(items).size === items.length"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @(Int, Text, Bool))))
        `shouldBe` "z.tuple([z.int(), z.string(), z.boolean()])"
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @(Map.Map Text Double))))
        `shouldBe` "z.record(z.string(), z.number())"

    it "emits .nullable() for Maybe in both FromJSON and ToJSON" $ do
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @(Maybe Text)))) `shouldBe` "z.string().nullable()"
      renderZodExpr (zodSchemaRoot (toJSONZod (Proxy @(Maybe Text)))) `shouldBe` "z.string().nullable()"

  describe "enums, objects, and discriminated unions" $ do
    it "emits z.enum([...]) for string-literal unions" $ do
      let rendered = renderFromJSON (Proxy @Status)
      rendered `shouldSatisfy` T.isInfixOf "import { z } from \"zod\";"
      rendered `shouldSatisfy` T.isInfixOf "export const StatusSchema = z.enum([\"pending\", \"in_progress\", \"done\"]);"
      rendered `shouldSatisfy` T.isInfixOf "export type Status = z.infer<typeof StatusSchema>;"

    it "emits object properties in deterministic alphabetical order with descriptions and quoted keys" $ do
      let rendered = renderFromJSON (Proxy @Profile)
          idxAliases = fst (T.breakOn "aliases:" rendered)
          idxBig = fst (T.breakOn "big:" rendered)
          idxCreated = fst (T.breakOn "created_at:" rendered)
          idxId = fst (T.breakOn "id:" rendered)
          idxMeta = fst (T.breakOn "meta:" rendered)
          idxNick = fst (T.breakOn "nickname:" rendered)
          idxScore = fst (T.breakOn "score:" rendered)
          idxTags = fst (T.breakOn "tags:" rendered)
      (T.length idxAliases < T.length idxBig) `shouldBe` True
      (T.length idxBig < T.length idxCreated) `shouldBe` True
      (T.length idxCreated < T.length idxId) `shouldBe` True
      (T.length idxId < T.length idxMeta) `shouldBe` True
      (T.length idxMeta < T.length idxNick) `shouldBe` True
      (T.length idxNick < T.length idxScore) `shouldBe` True
      (T.length idxScore < T.length idxTags) `shouldBe` True

      let descRendered = renderFromJSON (Proxy @DescribedEvent)
      descRendered `shouldSatisfy` T.isInfixOf "\"event-id\": z.uuid().describe(\"Event identifier\"),"
      descRendered `shouldSatisfy` T.isInfixOf "note: z.string().optional().describe(\"Optional note\"),"

    it "emits z.discriminatedUnion for AsUnion and nested AsUnion in topological order" $ do
      let rendered = renderFromJSON (Proxy @ProtocolMsg)
      rendered `shouldSatisfy` T.isInfixOf "export const PingSchema = z.object({"
      rendered `shouldSatisfy` T.isInfixOf "export const PongSchema = z.object({"
      rendered `shouldSatisfy` T.isInfixOf "export const ByeSchema = z.object({"
      rendered `shouldSatisfy` T.isInfixOf "export const ProtocolMsgSchema = z.discriminatedUnion(\"type\", [PingSchema, PongSchema, ByeSchema]);"
      -- Dependencies declared before dependents
      let posPing = T.length (fst (T.breakOn "export const PingSchema" rendered))
          posProto = T.length (fst (T.breakOn "export const ProtocolMsgSchema" rendered))
      (posPing < posProto) `shouldBe` True

  describe "Zod v4 recursive objects (getter syntax)" $ do
    it "emits getter syntax for self-recursive object fields" $ do
      let rendered = renderFromJSON (Proxy @Category)
      rendered `shouldSatisfy` T.isInfixOf "name: z.string(),"
      rendered `shouldSatisfy` T.isInfixOf "get subcategories() {\n    return z.array(CategorySchema);\n  },"
      rendered `shouldNotSatisfy` T.isInfixOf "z.lazy"

    it "emits getter syntax for mutually recursive objects" $ do
      let rendered = renderFromJSON (Proxy @User)
      rendered `shouldSatisfy` T.isInfixOf "export const UserSchema = z.object({"
      rendered `shouldSatisfy` T.isInfixOf "export const PostSchema = z.object({"
      rendered `shouldSatisfy` T.isInfixOf "get posts() {\n    return z.array(PostSchema);\n  },"
      rendered `shouldSatisfy` T.isInfixOf "get author() {\n    return UserSchema;\n  },"
      rendered `shouldNotSatisfy` T.isInfixOf "z.lazy"

    it "falls back to z.lazy for non-object recursive cycles" $ do
      let cyclicTuple =
            JordanSchema
              (Just "Loop")
              (JordanTuple [JordanRef "Loop"])
              (Map.singleton "Loop" (JordanTuple [JordanRef "Loop"]))
          rendered = renderZodSchema (fromJordanSchema cyclicTuple)
      rendered `shouldSatisfy` T.isInfixOf "z.lazy(() => LoopSchema)"

    it "does not overwrite an existing definition matching the fallback root name" $ do
      let s =
            JordanSchema
              Nothing
              (JordanArray (JordanRef "Root") Nothing False)
              (Map.singleton "Root" JordanString)
          rendered = renderZodSchema (fromJordanSchema s)
      rendered `shouldSatisfy` T.isInfixOf "export const RootSchema = z.string();"
      rendered `shouldSatisfy` T.isInfixOf "export const Root2Schema = z.array(RootSchema);"

  describe "directional and parity-checked bidirectional helpers" $ do
    it "succeeds with renderBidirectional for matching types and fails for mismatched types" $ do
      case renderBidirectional (Proxy @Profile) of
        Right ts -> ts `shouldSatisfy` T.isInfixOf "export const ProfileSchema = z.object({"
        Left diffs -> expectationFailure (T.unpack (renderSchemaDiffs diffs))

      case renderBidirectional (Proxy @Category) of
        Right ts -> ts `shouldSatisfy` T.isInfixOf "get subcategories()"
        Left diffs -> expectationFailure (T.unpack (renderSchemaDiffs diffs))

      case renderBidirectional (Proxy @ProtocolMsg) of
        Right ts -> ts `shouldSatisfy` T.isInfixOf "z.discriminatedUnion(\"type\""
        Left diffs -> expectationFailure (T.unpack (renderSchemaDiffs diffs))

      case renderBidirectional (Proxy @BrokenRec) of
        Left diffs -> length diffs `shouldBe` 1
        Right ts -> expectationFailure ("Expected parity failure, got:\n" <> T.unpack ts)

    it "respects strictParityOptions in bidirectionalZodWith" $ do
      case bidirectionalZodWith strictParityOptions (Proxy @Profile) of
        Left _ -> pure ()
        Right _ -> expectationFailure "Expected strictParityOptions to reject OmitNothingFields optional-null asymmetry"

  describe "ZodBundle multi-root composition" $ do
    it "combines multiple roots via <> with deduplicated shared definitions in topological order" $ do
      let bundle =
            zodFromJSON (Proxy @PlayerLobby)
              <> zodFromJSON (Proxy @MatchResult)
              <> mempty
          rendered = renderZodBundle bundle
          countOccurrences needle hay = length (T.breakOnAll needle hay)
      countOccurrences "export const PlayerIdSchema =" rendered `shouldBe` 1
      countOccurrences "export const StatusSchema =" rendered `shouldBe` 1
      countOccurrences "export const ScoreSchema =" rendered `shouldBe` 1
      countOccurrences "export const IsReadySchema =" rendered `shouldBe` 1
      countOccurrences "export const PlayerLobbySchema =" rendered `shouldBe` 1
      countOccurrences "export const MatchResultSchema =" rendered `shouldBe` 1
      let posOf needle = T.length (fst (T.breakOn needle rendered))
      (posOf "export const PlayerIdSchema" < posOf "export const PlayerLobbySchema") `shouldBe` True
      (posOf "export const PlayerIdSchema" < posOf "export const MatchResultSchema") `shouldBe` True
      (posOf "export const StatusSchema" < posOf "export const PlayerLobbySchema") `shouldBe` True
      (posOf "export const StatusSchema" < posOf "export const MatchResultSchema") `shouldBe` True
      (posOf "export const ScoreSchema" < posOf "export const MatchResultSchema") `shouldBe` True
      (posOf "export const IsReadySchema" < posOf "export const MatchResultSchema") `shouldBe` True

    it "handles empty bundles and ToJSON bundles" $ do
      renderZodBundle mempty `shouldBe` "import { z } from \"zod\";\n"
      renderZodBundleWith defaultRenderOptions {renderImportLine = False} mempty `shouldBe` ""
      let toBundle = zodToJSON (Proxy @PlayerLobby) <> zodToJSON (Proxy @MatchResult)
      renderZodBundle toBundle `shouldBe` renderZodBundle (zodFromJSON (Proxy @PlayerLobby) <> zodFromJSON (Proxy @MatchResult))

    it "assigns fresh fallback names to multiple unnamed root schemas and supports explicit naming" $ do
      let unnamed = zodFromJSON (Proxy @Text) <> zodFromJSON (Proxy @Int)
          renderedUnnamed = renderZodBundle unnamed
      renderedUnnamed `shouldSatisfy` T.isInfixOf "export const RootSchema = z.string();"
      renderedUnnamed `shouldSatisfy` T.isInfixOf "export const Root2Schema = z.int();"

      let named =
            zodNamedFromJSON "Username" (Proxy @Text)
              <> zodNamedToJSON "MaxRetries" (Proxy @Int)
          renderedNamed = renderZodBundle named
      renderedNamed `shouldSatisfy` T.isInfixOf "export const UsernameSchema = z.string();"
      renderedNamed `shouldSatisfy` T.isInfixOf "export const MaxRetriesSchema = z.int();"

      -- Explicit root name colliding with a dependency preserves both root and dependency
      let colliding = renderZodBundle (zodNamedFromJSON "PlayerId" (Proxy @PlayerLobby))
      colliding `shouldSatisfy` T.isInfixOf "export const PlayerId_depSchema = z.uuid();"
      colliding `shouldSatisfy` T.isInfixOf "export const PlayerIdSchema = z.object({"
      colliding `shouldSatisfy` T.isInfixOf "lobbyHost: PlayerId_depSchema,"

    it "accumulates all SchemaDiffs across <> in ZodBundleResult" $ do
      let okResult =
            zodBidirectional (Proxy @PlayerLobby)
              <> zodBidirectional (Proxy @MatchResult)
              <> zodBundleOk (zodFromJSON (Proxy @ProtocolMsg))
      case renderZodBundleResult okResult of
        Right ts -> do
          ts `shouldSatisfy` T.isInfixOf "export const PlayerLobbySchema ="
          ts `shouldSatisfy` T.isInfixOf "export const MatchResultSchema ="
          ts `shouldSatisfy` T.isInfixOf "export const ProtocolMsgSchema ="
        Left diffs -> expectationFailure (T.unpack (renderSchemaDiffs diffs))

      let failingResult =
            zodBidirectional (Proxy @BrokenRec)
              <> zodBidirectional (Proxy @PlayerLobby)
              <> zodBidirectional (Proxy @BrokenRec2)
      case unZodBundleResult failingResult of
        Left diffs -> length diffs `shouldBe` 2
        Right _ -> expectationFailure "Expected accumulated parity failures from both BrokenRec and BrokenRec2"

      case unZodBundleResult (zodBidirectionalWith strictParityOptions (Proxy @Profile)) of
        Left _ -> pure ()
        Right _ -> expectationFailure "Expected strictParityOptions failure"

    it "writes rendered bundles to disk with writeZodBundle" $ do
      let bundle = zodFromJSON (Proxy @PlayerLobby) <> zodFromJSON (Proxy @Status)
      tmpDir <- getTemporaryDirectory
      bracket
        ( do
            (path, h) <- openTempFile tmpDir "jordan-zod-bundle.ts"
            hClose h
            pure path
        )
        removeFile
        $ \path -> do
          writeZodBundle path bundle
          written <- TIO.readFile path
          written `shouldBe` renderZodBundle bundle

  describe "branded named primitives and UUID style options" $ do
    it "brands named primitive definitions when renderBrandNamedPrimitives is True and leaves compound types unbranded" $ do
      let bundle =
            zodFromJSON (Proxy @MatchResult)
              <> zodFromJSON (Proxy @ProtocolMsg)
              <> zodNamedFromJSON "IntList" (Proxy @[Int])
          defaultRendered = renderZodBundle bundle
      defaultRendered `shouldNotSatisfy` T.isInfixOf ".brand<"

      let brandOpts = defaultRenderOptions {renderBrandNamedPrimitives = True}
          branded = renderZodBundleWith brandOpts bundle
      branded `shouldSatisfy` T.isInfixOf "export const PlayerIdSchema = z.uuid().brand<\"PlayerId\">();"
      branded `shouldSatisfy` T.isInfixOf "export const ScoreSchema = z.int().brand<\"Score\">();"
      branded `shouldSatisfy` T.isInfixOf "export const IsReadySchema = z.boolean().brand<\"IsReady\">();"
      -- Non-primitives (enums, objects, discriminated unions, arrays) are not branded
      branded `shouldNotSatisfy` T.isInfixOf ".brand<\"Status\">"
      branded `shouldNotSatisfy` T.isInfixOf ".brand<\"MatchResult\">"
      branded `shouldNotSatisfy` T.isInfixOf ".brand<\"ProtocolMsg\">"
      branded `shouldNotSatisfy` T.isInfixOf ".brand<\"IntList\">"

      let noSuffixOpts = brandOpts {renderSchemaSuffix = ""}
          noSuffix = renderZodSchemaWith noSuffixOpts (fromJSONZod (Proxy @PlayerId))
      noSuffix `shouldSatisfy` T.isInfixOf "export const PlayerId = z.uuid().brand<\"PlayerId\">();"

      -- Unnamed fallback root primitives are not branded
      let unnamedPrim = renderZodSchemaWith brandOpts (fromJSONZod (Proxy @Text))
      unnamedPrim `shouldSatisfy` T.isInfixOf "export const RootSchema = z.string();"
      unnamedPrim `shouldNotSatisfy` T.isInfixOf ".brand<"

    it "supports ZodGuid vs ZodUuid in renderUuidStyle" $ do
      let guidOpts = defaultRenderOptions {renderUuidStyle = ZodGuid}
      renderZodExpr (zodSchemaRoot (fromJSONZod (Proxy @UUID))) `shouldBe` "z.uuid()"
      renderZodExprWith guidOpts (zodSchemaRoot (fromJSONZod (Proxy @UUID))) `shouldBe` "z.guid()"

      let guidEvent = renderZodSchemaWith guidOpts (fromJSONZod (Proxy @DescribedEvent))
      guidEvent `shouldSatisfy` T.isInfixOf "\"event-id\": z.guid().describe(\"Event identifier\"),"
      guidEvent `shouldNotSatisfy` T.isInfixOf "z.uuid()"

      let guidBrandedOpts = guidOpts {renderBrandNamedPrimitives = True}
          guidPlayerId = renderZodSchemaWith guidBrandedOpts (fromJSONZod (Proxy @PlayerId))
      guidPlayerId `shouldSatisfy` T.isInfixOf "export const PlayerIdSchema = z.guid().brand<\"PlayerId\">();"
