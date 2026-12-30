{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Implementation of FromJSON parsers via Attoparsec.
--
-- This module does not construct intermediate data structures like maps or key-value lists,
-- and uses a compiled flat key-dispatch table to parse your data structure directly while
-- skipping unknown keys without decoding their values.
module Jordan.FromJSON.Attoparsec
  ( attoparsecParserFor,
    parseViaAttoparsecWith,
    parseViaAttoparsec,
    attoparsecParser,
  )
where

import Control.Applicative (Alternative (..))
import Control.Monad (void)
import Data.Attoparsec.ByteString ((<?>))
import qualified Data.Attoparsec.ByteString as AP
import Data.Bits (shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.Functor (($>))
import Data.Monoid (Alt (..))
import qualified Data.Scientific as Sci
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import GHC.Exts
import Jordan.FromJSON.Class
import Jordan.FromJSON.Internal.Attoparsec
import Jordan.FromJSON.Internal.ObjectTable

newtype ObjectParser a = ObjectParser
  {runObjectParser :: ObjectPlan AttoparsecParser a}
  deriving (Functor, Applicative)

type role ArrayParser representational

data ArrayParser a
  = ParseNoEffect a
  | ParseWithEffect (AP.Parser a)
  deriving (Functor)

instance Applicative ArrayParser where
  pure = ParseNoEffect
  f <*> a = case f of
    ParseNoEffect fab -> case a of
      ParseNoEffect a' -> ParseNoEffect (fab a')
      ParseWithEffect pa -> ParseWithEffect (fab <$> pa)
    ParseWithEffect pa -> case a of
      ParseNoEffect a' -> ParseWithEffect (fmap ($ a') pa)
      ParseWithEffect pa' -> ParseWithEffect $ do
        f' <- pa
        comma
        f' <$> pa'

runArrayParser :: ArrayParser a -> AP.Parser a
runArrayParser (ParseNoEffect a) = pure a
runArrayParser (ParseWithEffect eff) = eff

instance JSONObjectParser ObjectParser where
  parseFieldWith label parser =
    ObjectParser (planField label parser)
  {-# INLINE parseFieldWith #-}
  parseFieldWithDefault f parser def =
    ObjectParser (planFieldDefault f parser def)
  {-# INLINE parseFieldWithDefault #-}

newtype AttoparsecParser a = AttoparsecParser
  {runAttoparsecParser :: AP.Parser a}
  deriving (Functor)
  deriving (Semigroup, Monoid) via (Alt AP.Parser a)

instance JSONTupleParser ArrayParser where
  consumeItemWith = \parser -> ParseWithEffect $ runAttoparsecParser parser

-- | Parse a raw key's UTF-8 bytes without decoding to Text when no escape is present.
parseRawKeyBS :: AP.Parser ByteString
parseRawKeyBS = do
  quotation
  chunk <- AP.takeWhile (\c -> c /= 92 && c /= 34)
  m <- AP.peekWord8
  case m of
    Just 34 -> AP.anyWord8 $> chunk
    Just 92 -> do
      AP.anyWord8
      esc <- parseEscape
      rest <- innerText
      pure (chunk <> encodeUtf8 (esc <> rest))
    _ -> fail "unterminated key string"
{-# INLINE parseRawKeyBS #-}

-- | Run a compiled object table on top of Attoparsec without backtracking.
runCompiledObjectAtto :: forall a. CompiledObject AttoparsecParser a -> AP.Parser a
runCompiledObjectAtto !co = label "Object" $ do
  startObject
  mEnd <- AP.peekWord8
  case mEnd of
    Just 125 -> do
      void AP.anyWord8
      skipSpace
      if null (coRequiredSlots co)
        then pure (evalPartial (coPartial co))
        else fail "missing required object fields"
    _ -> loopKV (coPartial co) (0 :: Word) []
  where
    !reqMask = coRequiredMask co
    !isSmall = coNumFields co <= 64

    fillPartialTree :: Int -> PartialTree AttoparsecParser b -> AP.Parser (PartialTree AttoparsecParser b)
    fillPartialTree !target (PTLeaf s cur p)
      | s == target = do
          val <- lexeme (runAttoparsecParser p)
          pure (PTLeaf s (Just val) p)
      | otherwise = pure (PTLeaf s cur p)
    fillPartialTree !target (PTPair mid l r)
      | target < mid = (\l' -> PTPair mid l' r) <$> fillPartialTree target l
      | otherwise = PTPair mid l <$> fillPartialTree target r
    fillPartialTree _ PTUnit = pure PTUnit

    fillPartial :: Int -> PartialObj AttoparsecParser a -> AP.Parser (PartialObj AttoparsecParser a)
    fillPartial !target (PartialObj f t) = PartialObj f <$> fillPartialTree target t

    loopKV :: PartialObj AttoparsecParser a -> Word -> [Int] -> AP.Parser a
    loopKV !po !seen !seenList = do
      keyBS <- lexeme parseRawKeyBS
      labelSep
      let !slot# = lookupFieldBS# co keyBS
          !slot = I# slot#
      (po', seen', seenList') <-
        if slot < 0
          then anyDatum $> (po, seen, seenList)
          else do
            po'' <- fillPartial slot po
            let !seen'' = if isSmall then seen .|. (1 `shiftL` slot) else seen
                !seenList'' = if isSmall then seenList else slot : seenList
            pure (po'', seen'', seenList'')
      next <- AP.peekWord8
      case next of
        Just 44 -> do
          void AP.anyWord8
          skipSpace
          loopKV po' seen' seenList'
        Just 125 -> do
          void AP.anyWord8
          skipSpace
          let !ok =
                if isSmall
                  then (seen' .&. reqMask) == reqMask
                  else all (`elem` seenList') (coRequiredSlots co)
          if ok
            then pure (evalPartial po')
            else fail "missing required object fields"
        _ -> fail "expected ',' or '}' in object"

instance JSONParser AttoparsecParser where
  parseObject = \parser ->
    let !co = compileObjectPlan (runObjectParser parser)
     in AttoparsecParser (runCompiledObjectAtto co)
  {-# INLINE parseObject #-}
  parseDictionary parse = AttoparsecParser $
    inObjectBraces $ do
      parseDictField (runAttoparsecParser parse) `AP.sepBy` comma
  parseTextConstant c = AttoparsecParser (objectKey c <?> "text constant" <> Text.unpack c)
  {-# INLINE parseTextConstant #-}
  parseText = AttoparsecParser parseJSONText
  {-# INLINE parseText #-}
  parseNumber = AttoparsecParser number
  {-# INLINE parseNumber #-}
  parseDouble = AttoparsecParser (Sci.toRealFloat <$> number)
  {-# INLINE parseDouble #-}
  parseFloat = AttoparsecParser (Sci.toRealFloat <$> number)
  {-# INLINE parseFloat #-}
  parseInt = AttoparsecParser (fromInteger . round <$> number)
  {-# INLINE parseInt #-}
  validateJSON v = AttoparsecParser $ do
    r <- runAttoparsecParser v
    case r of
      Left err -> fail (Text.unpack err)
      Right e -> pure e
  parseTuple ap = AttoparsecParser $ do
    lexeme $ AP.word8 91
    r <- runArrayParser ap
    lexeme $ AP.word8 93
    pure r
  {-# INLINE parseTuple #-}
  parseArrayWith jp = AttoparsecParser $ do
    startArray
    r <- lexeme (runAttoparsecParser jp) `AP.sepBy` comma <?> "array items"
    endArray
    pure r
  {-# INLINE parseArrayWith #-}
  parseBool =
    AttoparsecParser $
      lexeme $
        (AP.string "true" $> True) <|> (AP.string "false" $> False)
  parseNull = AttoparsecParser $ lexeme (AP.string "null" $> ())
  nameParser l = \(AttoparsecParser a) ->
    AttoparsecParser $
      label ("Parser '" <> Text.unpack l <> "'") a

-- | Convert an abstract JSON parser to an Attoparsec Parser.
-- This function will skip leading whitespace.
attoparsecParserFor :: (forall parser. JSONParser parser => parser a) -> AP.Parser a
attoparsecParserFor = \parser -> (skipSpace *>) $ runAttoparsecParser parser
{-# INLINE attoparsecParserFor #-}

parseViaAttoparsecWith :: (forall parser. JSONParser parser => parser a) -> ByteString -> Either String a
parseViaAttoparsecWith p = AP.parseOnly (attoparsecParserFor p)
{-# INLINE parseViaAttoparsecWith #-}

-- | Parse a ByteString via an Attoparsec Parser.
parseViaAttoparsec :: forall val. (FromJSON val) => ByteString -> Either String val
parseViaAttoparsec = parseViaAttoparsecWith (fromJSON @val)
{-# INLINE parseViaAttoparsec #-}

-- | Get an Attoparsec parser for a particular JSON-parsable value.
attoparsecParser :: (FromJSON val) => AP.Parser val
attoparsecParser = runAttoparsecParser fromJSON
{-# INLINE attoparsecParser #-}
