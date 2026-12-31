{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

module Jordan.Benchmark.Unions
  ( TaggedEvent (..),
    UntaggedEvent (..),
    GenSum10 (..),
    TagPos (..),
    runFastArray,
    parseTagged5,
    parseTagged25,
    parseTagged5Seq,
    parseTagged25Seq,
    parseUntagged10,
    parseUntagged10Seq,
    parseGenSum10Seq,
    mkTaggedJSON,
    mkUntaggedJSON,
    mkGenSum10JSON,
  )
where

import Control.Applicative ((<|>))
import Control.DeepSeq (NFData)
import Data.Aeson ((.:))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.ByteString.Internal (ByteString (..))
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Exts
import GHC.ForeignPtr (ForeignPtr (..))
import GHC.Generics (Generic)
import GHC.IO (IO (..))
import qualified Jordan as J
import Jordan.FromJSON.Fast (FastParser (..))
import Jordan.FromJSON.Internal.ByteScan (skipSpace#)
import System.IO.Unsafe (unsafeDupablePerformIO)

-- | Array runner identical to Fast.hs parseArrayWith, accepting a monomorphic FastParser.
runFastArray :: FastParser a -> BS.ByteString -> Either String [a]
runFastArray p (PS (ForeignPtr addr# fpc) (I# startOff#) (I# len#)) =
  let !elemRun = runFastParser p
   in unsafeDupablePerformIO $ IO $ \s0 ->
        let !end# = startOff# +# len#
            !o0# = skipSpace# addr# startOff# end#
            go o# acc s =
              case elemRun fpc addr# o# end# s of
                (# s', (# (# #) | #) #) -> (# s', Left "Failed to parse JSON" #)
                (# s', (# | (# o1#, val #) #) #) ->
                  let !o2# = skipSpace# addr# o1# end#
                   in if isTrue# (o2# >=# end#)
                        then (# s', Left "Failed to parse JSON" #)
                        else case indexWord8OffAddr# addr# o2# of
                          w#
                            | isTrue# (eqWord8# w# (wordToWord8# 0x2C##)) ->
                                let !o3# = skipSpace# addr# (o2# +# 1#) end#
                                 in go o3# (val : acc) s'
                            | isTrue# (eqWord8# w# (wordToWord8# 0x5D##)) ->
                                (# s', Right (reverse (val : acc)) #)
                            | otherwise -> (# s', Left "Failed to parse JSON" #)
            res =
              if isTrue# (o0# >=# end#)
                then (# s0, Left "Failed to parse JSON" #)
                else case indexWord8OffAddr# addr# o0# of
                  w0#
                    | isTrue# (eqWord8# w0# (wordToWord8# 0x5B##)) ->
                        let !o1# = skipSpace# addr# (o0# +# 1#) end#
                         in if isTrue# (o1# >=# end#)
                              then (# s0, Left "Failed to parse JSON" #)
                              else case indexWord8OffAddr# addr# o1# of
                                w1#
                                  | isTrue# (eqWord8# w1# (wordToWord8# 0x5D##)) ->
                                      (# s0, Right [] #)
                                  | otherwise -> go o1# [] s0
                    | otherwise -> (# s0, Left "Failed to parse JSON" #)
         in case res of
              (# s1, r #) ->
                case touch# fpc s1 of
                  s2 -> (# s2, r #)

-- | Force sequential backtracking (<>) identical to pre-fusion Fast.hs.
mkSeqChoice :: [FastParser a] -> FastParser a
mkSeqChoice = foldr1 combine
  where
    combine p1 p2 =
      let !r1 = runFastParser p1
          !r2 = runFastParser p2
       in p1
            { runFastParser = \fpc addr# off# end# s ->
                case r1 fpc addr# off# end# s of
                  (# s', (# (# #) | #) #) -> r2 fpc addr# off# end# s'
                  ok -> ok
            }

-- | Realistic tagged event union (supports 5 or 25 variants via tag index).
data TaggedEvent = TaggedEvent
  { teVariant :: !Int,
    teId :: !Int,
    teUser :: !Text,
    teScore :: !Double,
    teActive :: !Bool
  }
  deriving (Eq, Show, Generic)
  deriving anyclass (NFData)

mkTaggedVariant :: J.JSONParser p => Int -> p TaggedEvent
mkTaggedVariant i =
  J.parseObject $
    J.parseFieldWith @_ @() "type" (J.parseTextConstant (T.pack ("event_type_" <> show i)))
      *> ( TaggedEvent i
             <$> J.parseField "id"
             <*> J.parseField "user"
             <*> J.parseField "score"
             <*> J.parseField "active"
         )

parseTaggedN :: J.JSONParser p => Int -> p [TaggedEvent]
parseTaggedN n = J.parseArrayWith (foldr1 (<>) [mkTaggedVariant i | i <- [0 .. n - 1]])

parseTagged5 :: J.JSONParser p => p [TaggedEvent]
parseTagged5 = parseTaggedN 5

parseTagged25 :: J.JSONParser p => p [TaggedEvent]
parseTagged25 = parseTaggedN 25

parseTaggedNSeq :: Int -> FastParser TaggedEvent
parseTaggedNSeq n = mkSeqChoice [mkTaggedVariant i | i <- [0 .. n - 1]]

parseTagged5Seq :: FastParser TaggedEvent
parseTagged5Seq = parseTaggedNSeq 5

parseTagged25Seq :: FastParser TaggedEvent
parseTagged25Seq = parseTaggedNSeq 25

-- | Aeson best-case hand-written tagged dispatch via o .: "type".
instance A.FromJSON TaggedEvent where
  parseJSON = A.withObject "TaggedEvent" $ \o -> do
    (ty :: Text) <- o .: "type"
    idx <- parseTagIdx ty
    TaggedEvent idx
      <$> o .: "id"
      <*> o .: "user"
      <*> o .: "score"
      <*> o .: "active"
    where
      parseTagIdx :: Text -> AT.Parser Int
      parseTagIdx t = case T.stripPrefix "event_type_" t of
        Just rest -> case reads (T.unpack rest) of
          [(n, "")] -> pure n
          _ -> fail "bad event_type"
        Nothing -> fail "bad event_type"

data TagPos = TagFirst | TagMiddle | TagLast
  deriving (Eq, Show)

mkTaggedJSON :: Int -> TagPos -> Bool -> Int -> BS.ByteString
mkTaggedJSON numVariants tagPos withExtra count =
  "[" <> BS.intercalate "," [mkOne i | i <- [0 .. count - 1]] <> "]"
  where
    mkOne i =
      let !v = i `mod` numVariants
          !tagField = "\"type\":\"event_type_" <> BS8.pack (show v) <> "\""
          !f1 = "\"id\":" <> BS8.pack (show i)
          !f2 = "\"user\":\"user_" <> BS8.pack (show i) <> "\""
          !f3 = "\"score\":" <> BS8.pack (show (fromIntegral i * 1.25 :: Double))
          !f4 = "\"active\":" <> if even i then "true" else "false"
          !exPre =
            if withExtra
              then
                [ "\"meta\":{\"trace_id\":\"abc-123-xyz\",\"retries\":3,\"tags\":[\"prod\",\"us-east\"]}",
                  "\"timestamp\":\"2026-12-30T10:00:00Z\""
                ]
              else []
          !exPost =
            if withExtra
              then ["\"raw_payload\":[1,2,3,4,5,6,7,8]", "\"debug\":false"]
              else []
          !fields = case tagPos of
            TagFirst -> exPre ++ [tagField, f1, f2, f3, f4] ++ exPost
            TagMiddle -> exPre ++ [f1, f2, tagField, f3, f4] ++ exPost
            TagLast -> exPre ++ [f1, f2, f3, f4, tagField] ++ exPost
       in "{" <> BS.intercalate "," fields <> "}"

-- | 10-variant untagged structural union: variants 0..4 distinguished by unique keys,
-- variants 5..9 share "id" and "payload" with differing shapes/keys.
data UntaggedEvent
  = UE0 !Int !Text
  | UE1 !Int !Double
  | UE2 !Int !Bool
  | UE3 !Text !Text
  | UE4 !Double !Double
  | UE5 !Int !Int
  | UE6 !Int !Text
  | UE7 !Int !Bool
  | UE8 !Int !Int !Text
  | UE9 !Int !Double !Bool
  deriving (Eq, Show, Generic)
  deriving anyclass (NFData)

untaggedVariants :: J.JSONParser p => [p UntaggedEvent]
untaggedVariants =
  [ J.parseObject (UE0 <$> J.parseField "u0_id" <*> J.parseField "u0_name"),
    J.parseObject (UE1 <$> J.parseField "u1_id" <*> J.parseField "u1_val"),
    J.parseObject (UE2 <$> J.parseField "u2_id" <*> J.parseField "u2_flag"),
    J.parseObject (UE3 <$> J.parseField "u3_a" <*> J.parseField "u3_b"),
    J.parseObject (UE4 <$> J.parseField "u4_x" <*> J.parseField "u4_y"),
    J.parseObject (UE8 <$> J.parseField "id" <*> J.parseField "payload" <*> J.parseField "extra_tag"),
    J.parseObject (UE9 <$> J.parseField "id" <*> J.parseField "rate" <*> J.parseField "ok"),
    J.parseObject (UE5 <$> J.parseField "id" <*> J.parseField "payload"),
    J.parseObject (UE6 <$> J.parseField "id" <*> J.parseField "payload"),
    J.parseObject (UE7 <$> J.parseField "id" <*> J.parseField "payload")
  ]

instance J.FromJSON UntaggedEvent where
  fromJSON = foldr1 (<>) untaggedVariants

parseUntagged10 :: J.JSONParser p => p [UntaggedEvent]
parseUntagged10 = J.parseArrayWith (foldr1 (<>) untaggedVariants)

parseUntagged10Seq :: FastParser UntaggedEvent
parseUntagged10Seq = mkSeqChoice untaggedVariants

instance A.FromJSON UntaggedEvent where
  parseJSON = A.withObject "UntaggedEvent" $ \o ->
    (UE0 <$> o .: "u0_id" <*> o .: "u0_name")
      <|> (UE1 <$> o .: "u1_id" <*> o .: "u1_val")
      <|> (UE2 <$> o .: "u2_id" <*> o .: "u2_flag")
      <|> (UE3 <$> o .: "u3_a" <*> o .: "u3_b")
      <|> (UE4 <$> o .: "u4_x" <*> o .: "u4_y")
      <|> (UE8 <$> o .: "id" <*> o .: "payload" <*> o .: "extra_tag")
      <|> (UE9 <$> o .: "id" <*> o .: "rate" <*> o .: "ok")
      <|> (UE5 <$> o .: "id" <*> o .: "payload")
      <|> (UE6 <$> o .: "id" <*> o .: "payload")
      <|> (UE7 <$> o .: "id" <*> o .: "payload")

mkUntaggedJSON :: Bool -> Int -> BS.ByteString
mkUntaggedJSON withExtra count =
  "[" <> BS.intercalate "," [mkOne i | i <- [0 .. count - 1]] <> "]"
  where
    mkOne i =
      let !ex =
            if withExtra
              then ["\"meta\":{\"trace\":\"xyz\",\"n\":3}", "\"ts\":\"2026-12-30\""]
              else []
          !s = BS8.pack (show i)
          !d = BS8.pack (show (fromIntegral i * 1.5 :: Double))
          !b = if even i then "true" else "false"
          !body = case i `mod` 10 of
            0 -> ["\"u0_id\":" <> s, "\"u0_name\":\"n" <> s <> "\""]
            1 -> ["\"u1_id\":" <> s, "\"u1_val\":" <> d]
            2 -> ["\"u2_id\":" <> s, "\"u2_flag\":" <> b]
            3 -> ["\"u3_a\":\"a" <> s <> "\"", "\"u3_b\":\"b" <> s <> "\""]
            4 -> ["\"u4_x\":" <> d, "\"u4_y\":" <> d]
            5 -> ["\"id\":" <> s, "\"payload\":" <> s, "\"extra_tag\":\"t" <> s <> "\""]
            6 -> ["\"id\":" <> s, "\"rate\":" <> d, "\"ok\":" <> b]
            7 -> ["\"id\":" <> s, "\"payload\":" <> s]
            8 -> ["\"id\":" <> s, "\"payload\":\"str_" <> s <> "\""]
            _ -> ["\"id\":" <> s, "\"payload\":" <> b]
       in "{" <> BS.intercalate "," (ex ++ body) <> "}"

-- | 10-constructor Generic TagInField sum type (Jordan's default generic sum).
data GenSum10
  = G0 {g0a :: !Int, g0b :: !Text}
  | G1 {g1a :: !Int, g1b :: !Text}
  | G2 {g2a :: !Int, g2b :: !Text}
  | G3 {g3a :: !Int, g3b :: !Text}
  | G4 {g4a :: !Int, g4b :: !Text}
  | G5 {g5a :: !Int, g5b :: !Text}
  | G6 {g6a :: !Int, g6b :: !Text}
  | G7 {g7a :: !Int, g7b :: !Text}
  | G8 {g8a :: !Int, g8b :: !Text}
  | G9 {g9a :: !Int, g9b :: !Text}
  deriving (Eq, Show, Generic)
  deriving anyclass (NFData, J.FromJSON)

instance A.FromJSON GenSum10 where
  parseJSON = A.genericParseJSON A.defaultOptions {A.sumEncoding = A.ObjectWithSingleField}

parseGenSum10Seq :: FastParser GenSum10
parseGenSum10Seq =
  mkSeqChoice
    [ J.parseObject (J.parseFieldWith "G0" (J.parseObject (G0 <$> J.parseField "g0a" <*> J.parseField "g0b"))),
      J.parseObject (J.parseFieldWith "G1" (J.parseObject (G1 <$> J.parseField "g1a" <*> J.parseField "g1b"))),
      J.parseObject (J.parseFieldWith "G2" (J.parseObject (G2 <$> J.parseField "g2a" <*> J.parseField "g2b"))),
      J.parseObject (J.parseFieldWith "G3" (J.parseObject (G3 <$> J.parseField "g3a" <*> J.parseField "g3b"))),
      J.parseObject (J.parseFieldWith "G4" (J.parseObject (G4 <$> J.parseField "g4a" <*> J.parseField "g4b"))),
      J.parseObject (J.parseFieldWith "G5" (J.parseObject (G5 <$> J.parseField "g5a" <*> J.parseField "g5b"))),
      J.parseObject (J.parseFieldWith "G6" (J.parseObject (G6 <$> J.parseField "g6a" <*> J.parseField "g6b"))),
      J.parseObject (J.parseFieldWith "G7" (J.parseObject (G7 <$> J.parseField "g7a" <*> J.parseField "g7b"))),
      J.parseObject (J.parseFieldWith "G8" (J.parseObject (G8 <$> J.parseField "g8a" <*> J.parseField "g8b"))),
      J.parseObject (J.parseFieldWith "G9" (J.parseObject (G9 <$> J.parseField "g9a" <*> J.parseField "g9b")))
    ]

mkGenSum10JSON :: Int -> BS.ByteString
mkGenSum10JSON count =
  "[" <> BS.intercalate "," [mkOne i | i <- [0 .. count - 1]] <> "]"
  where
    mkOne i =
      let !v = i `mod` 10
          !vs = BS8.pack (show v)
          !s = BS8.pack (show i)
       in "{\"G" <> vs <> "\":{\"g" <> vs <> "a\":" <> s <> ",\"g" <> vs <> "b\":\"user_" <> s <> "\"}}"
