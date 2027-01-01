{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}

module Jordan.ToJSON.Builder
  ( JSONBuilder (..),
    toJSONViaBuilder,
    toJSONAsBuilder,
  )
where

import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder, toLazyByteString)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Builder.Extra as BE
import qualified Data.ByteString.Builder.Prim as BP
import Data.ByteString.Builder.Scientific (scientificBuilder)
import qualified Data.ByteString.Lazy as LBS
import Data.Functor.Contravariant
import Data.Functor.Contravariant.Divisible
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8BuilderEscaped)
import Data.Void (absurd)
import Data.Word (Word8)
import Jordan.ToJSON.Class

-- | JSON Serializer that makes use of 'Data.ByteString.Builder' to do its work.
newtype JSONBuilder a = JSONBuilder {runJSONBuilder :: a -> Builder}
  deriving (Semigroup, Monoid) via (a -> Builder)

instance Contravariant JSONBuilder where
  contramap f (JSONBuilder a) = JSONBuilder $ a . f
  {-# INLINE contramap #-}

-- | Object serializer tracking statically whether any field is guaranteed to be
-- emitted, so required-only objects and fields after a required field emit no
-- runtime comma-tracking wrapper.
data JSONObjectBuilder a
  = ObjEmpty
  | ObjAlways
      !(a -> Builder)
      !(a -> Builder)
  | ObjMaybe
      !(a -> Builder -> (Builder -> Builder) -> Builder)
      !(a -> Builder)

-- | Tuple serializer where every item is statically present.
data JSONTupleBuilder a
  = TupleEmpty
  | TupleNonEmpty (a -> Builder)

-- Lifted from aeson (thanks to them!)
ascii2 :: (Char, Char) -> BP.BoundedPrim a
ascii2 cs = BP.liftFixedToBounded $ const cs BP.>$< BP.char7 BP.>*< BP.char7
{-# INLINE ascii2 #-}

-- | Mostly lifted from Aeson (thanks to them).
escapeAscii :: BP.BoundedPrim Word8
escapeAscii =
  BP.condB (== 0x5c) (ascii2 ('\\', '\\')) $
    BP.condB (== 0x22) (ascii2 ('\\', '"')) $
      BP.condB (>= 0x20) (BP.liftFixedToBounded BP.word8) $
        BP.condB (== 0x0a) (ascii2 ('\\', 'n')) $
          BP.condB (== 0x0d) (ascii2 ('\\', 'r')) $
            BP.condB (== 0x09) (ascii2 ('\\', 't')) $
              BP.condB (== 0x0c) (ascii2 ('\\', 'f')) $
                BP.condB (== 0x08) (ascii2 ('\\', 'b')) $
                  BP.liftFixedToBounded hexEscape
  where
    hexEscape :: BP.FixedPrim Word8
    hexEscape =
      (\c -> ('\\', ('u', ('0', ('0', c)))))
        BP.>$< BP.char7 BP.>*< BP.char7 BP.>*< BP.char7 BP.>*< BP.char7 BP.>*< BP.word8HexFixed
{-# INLINE escapeAscii #-}

bsTrue, bsFalse, bsNull, bsEmptyObj, bsEmptyArr, bsColonSpace :: BS.ByteString
bsTrue = "true"
bsFalse = "false"
bsNull = "null"
bsEmptyObj = "{}"
bsEmptyArr = "[]"
bsColonSpace = ": "

serializeQuotedString :: Text -> Builder
serializeQuotedString t = B.char7 '"' <> encodeUtf8BuilderEscaped escapeAscii t <> B.char7 '"'
{-# INLINE serializeQuotedString #-}

encodeQuotedStringStrict :: Text -> BS.ByteString
encodeQuotedStringStrict = LBS.toStrict . toLazyByteString . serializeQuotedString
{-# NOINLINE encodeQuotedStringStrict #-}

encodeFieldPrefixStrict :: Text -> BS.ByteString
encodeFieldPrefixStrict field =
  LBS.toStrict . toLazyByteString $ serializeQuotedString field <> BE.byteStringCopy bsColonSpace
{-# NOINLINE encodeFieldPrefixStrict #-}

encodeCommaFieldPrefixStrict :: Text -> BS.ByteString
encodeCommaFieldPrefixStrict field =
  LBS.toStrict . toLazyByteString $ B.char7 ',' <> serializeQuotedString field <> BE.byteStringCopy bsColonSpace
{-# NOINLINE encodeCommaFieldPrefixStrict #-}

instance Contravariant JSONObjectBuilder where
  contramap _ ObjEmpty = ObjEmpty
  contramap f (ObjAlways lFirst lNext) = ObjAlways (lFirst . f) (lNext . f)
  contramap f (ObjMaybe lFirst lNext) = ObjMaybe (lFirst . f) (lNext . f)
  {-# INLINE contramap #-}

instance Divisible JSONObjectBuilder where
  conquer = ObjEmpty
  {-# INLINE conquer #-}

  divide split ObjEmpty r = contramap (snd . split) r
  divide split l ObjEmpty = contramap (fst . split) l
  divide split (ObjAlways lFirst lNext) (ObjAlways _ rNext) =
    ObjAlways
      (\a -> case split a of (b, c) -> lFirst b <> rNext c)
      (\a -> case split a of (b, c) -> lNext b <> rNext c)
  divide split (ObjAlways lFirst lNext) (ObjMaybe _ rNext) =
    ObjAlways
      (\a -> case split a of (b, c) -> lFirst b <> rNext c)
      (\a -> case split a of (b, c) -> lNext b <> rNext c)
  divide split (ObjMaybe lFirst lNext) (ObjAlways rFirst rNext) =
    ObjAlways
      (\a -> case split a of (b, c) -> lFirst b (rFirst c) (\lb -> lb <> rNext c))
      (\a -> case split a of (b, c) -> lNext b <> rNext c)
  divide split (ObjMaybe lFirst lNext) (ObjMaybe rFirst rNext) =
    ObjMaybe
      (\a kEmpty kNonEmpty -> case split a of (b, c) -> lFirst b (rFirst c kEmpty kNonEmpty) (\lb -> kNonEmpty (lb <> rNext c)))
      (\a -> case split a of (b, c) -> lNext b <> rNext c)
  {-# INLINE divide #-}

instance JSONObjectSerializer JSONObjectBuilder where
  serializeFieldWith field (JSONBuilder enc) =
    let !firstPrefix = encodeFieldPrefixStrict field
        !nextPrefix = encodeCommaFieldPrefixStrict field
     in ObjAlways
          (\arg -> B.byteString firstPrefix <> enc arg)
          (\arg -> B.byteString nextPrefix <> enc arg)
  {-# INLINE serializeFieldWith #-}

  serializeJust field (JSONBuilder enc) =
    let !firstPrefix = encodeFieldPrefixStrict field
        !nextPrefix = encodeCommaFieldPrefixStrict field
     in ObjMaybe
          ( \case
              Nothing -> \kEmpty _ -> kEmpty
              Just a' -> \_ kNonEmpty -> kNonEmpty (B.byteString firstPrefix <> enc a')
          )
          ( \case
              Nothing -> mempty
              Just a' -> B.byteString nextPrefix <> enc a'
          )
  {-# INLINE serializeJust #-}

instance Contravariant JSONTupleBuilder where
  contramap _ TupleEmpty = TupleEmpty
  contramap f (TupleNonEmpty g) = TupleNonEmpty (g . f)
  {-# INLINE contramap #-}

instance Divisible JSONTupleBuilder where
  conquer = TupleEmpty
  {-# INLINE conquer #-}

  divide split TupleEmpty r = contramap (snd . split) r
  divide split l TupleEmpty = contramap (fst . split) l
  divide split (TupleNonEmpty f) (TupleNonEmpty g) =
    TupleNonEmpty $ \a -> case split a of
      (b, c) -> f b <> B.char7 ',' <> g c
  {-# INLINE divide #-}

instance JSONTupleSerializer JSONTupleBuilder where
  serializeItemWith (JSONBuilder enc) = TupleNonEmpty enc
  {-# INLINE serializeItemWith #-}

instance Selectable JSONBuilder where
  giveUp f = JSONBuilder $ \a -> absurd (f a)
  {-# INLINE giveUp #-}

  select sel serL serR = JSONBuilder $ \a ->
    case sel a of
      Left lhs -> runJSONBuilder serL lhs
      Right rhs -> runJSONBuilder serR rhs
  {-# INLINE select #-}

instance JSONSerializer JSONBuilder where
  serializeObject ObjEmpty = JSONBuilder $ const (BE.byteStringCopy bsEmptyObj)
  serializeObject (ObjAlways fFirst _) = JSONBuilder $ \a ->
    B.char7 '{' <> fFirst a <> B.char7 '}'
  serializeObject (ObjMaybe fFirst _) = JSONBuilder $ \a ->
    fFirst a (BE.byteStringCopy bsEmptyObj) (\b -> B.char7 '{' <> b <> B.char7 '}')
  {-# INLINE serializeObject #-}

  serializeTuple TupleEmpty = JSONBuilder $ const (BE.byteStringCopy bsEmptyArr)
  serializeTuple (TupleNonEmpty f) = JSONBuilder $ \a ->
    B.char7 '[' <> f a <> B.char7 ']'
  {-# INLINE serializeTuple #-}

  serializeDictionary (JSONBuilder enc) = JSONBuilder $ \xs ->
    B.char7 '{' <> foldr step (\_ -> B.char7 '}') xs True
    where
      step (k, v) next !isFirst =
        (if isFirst then serializeQuotedString k else B.char7 ',' <> serializeQuotedString k)
          <> BE.byteStringCopy bsColonSpace
          <> enc v
          <> next False
  {-# INLINE serializeDictionary #-}

  serializeText = JSONBuilder serializeQuotedString
  {-# INLINE serializeText #-}

  serializeTextConstant t =
    let !bs = encodeQuotedStringStrict t
     in JSONBuilder $ const (B.byteString bs)
  {-# INLINE serializeTextConstant #-}

  serializeNumber = JSONBuilder scientificBuilder
  {-# INLINE serializeNumber #-}

  serializeInt = JSONBuilder B.intDec
  {-# INLINE serializeInt #-}

  serializeInt8 = JSONBuilder B.int8Dec
  {-# INLINE serializeInt8 #-}

  serializeInt16 = JSONBuilder B.int16Dec
  {-# INLINE serializeInt16 #-}

  serializeInt32 = JSONBuilder B.int32Dec
  {-# INLINE serializeInt32 #-}

  serializeInt64 = JSONBuilder B.int64Dec
  {-# INLINE serializeInt64 #-}

  serializeWord = JSONBuilder B.wordDec
  {-# INLINE serializeWord #-}

  serializeWord8 = JSONBuilder B.word8Dec
  {-# INLINE serializeWord8 #-}

  serializeWord16 = JSONBuilder B.word16Dec
  {-# INLINE serializeWord16 #-}

  serializeWord32 = JSONBuilder B.word32Dec
  {-# INLINE serializeWord32 #-}

  serializeWord64 = JSONBuilder B.word64Dec
  {-# INLINE serializeWord64 #-}

  serializeInteger = JSONBuilder B.integerDec
  {-# INLINE serializeInteger #-}

  serializeFloat = JSONBuilder $ \f ->
    if isNaN f || isInfinite f then BE.byteStringCopy bsNull else B.floatDec f
  {-# INLINE serializeFloat #-}

  serializeDouble = JSONBuilder $ \d ->
    if isNaN d || isInfinite d then BE.byteStringCopy bsNull else B.doubleDec d
  {-# INLINE serializeDouble #-}

  serializeNull = JSONBuilder $ const (BE.byteStringCopy bsNull)
  {-# INLINE serializeNull #-}

  serializeBool = JSONBuilder $ \case
    True -> BE.byteStringCopy bsTrue
    False -> BE.byteStringCopy bsFalse
  {-# INLINE serializeBool #-}

  serializeArray = JSONBuilder $ \case
    [] -> BE.byteStringCopy bsEmptyArr
    (x : xs) ->
      let !(JSONBuilder enc) = toJSON
          go [] = B.char7 ']'
          go (y : ys) = B.char7 ',' <> enc y <> go ys
       in B.char7 '[' <> enc x <> go xs
  {-# INLINE serializeArray #-}

-- | Serialize a Haskell datatype to a 'Builder'.
--
-- This is available for performance reasons: you may wish to use hPutBuilder
-- in order to (more or less) directly serialize some JSON object to a file handle.
toJSONAsBuilder :: (ToJSON a) => a -> Builder
toJSONAsBuilder = runJSONBuilder toJSON
{-# INLINE toJSONAsBuilder #-}

-- | Serialize a Haskell datatype to a lazy ByteString.
toJSONViaBuilder :: (ToJSON a) => a -> LBS.ByteString
toJSONViaBuilder = toLazyByteString . runJSONBuilder toJSON
{-# INLINE toJSONViaBuilder #-}
