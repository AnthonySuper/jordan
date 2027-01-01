{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Main where

import Data.Int (Int32, Int64)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import Data.Scientific (Scientific)
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import Jordan.Schema (JordanSchema (..), TypeDefinition (..))
import Jordan.Zod
import Jordan.Zod.SpecDefs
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
