{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Attempts to parse to either a result type or a direct error report,
-- using unboxed byte scanning and compiled flat key-dispatch tables.
--
-- On valid inputs, this avoids allocating error maps, permutation trees,
-- or decoded keys/values for skipped fields, while still producing rich
-- 'JSONError' reports when semantic errors occur.
module Jordan.FromJSON.UnboxedReporting (parseOrReportWith, parseOrReport) where

import qualified Data.ByteString as BS
import Data.ByteString.Internal (ByteString (..))
import qualified Data.Map.Strict as Map
import qualified Data.Scientific as Scientific
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import GHC.Exts
import GHC.ForeignPtr (ForeignPtr (..), ForeignPtrContents)
import GHC.IO (IO (..))
import Jordan.FromJSON.Class
import Jordan.FromJSON.Internal.ByteScan
import Jordan.FromJSON.Internal.ObjectTable
import Jordan.Types.JSONError
  ( JSONArrayError (..),
    JSONError
      ( ErrorBadArray,
        ErrorBadObject,
        ErrorBadTextConstant,
        ErrorBadType,
        ErrorInvalidJSON,
        ErrorMesage,
        ErrorNoValue
      ),
    JSONObjectError (..),
  )
import Jordan.Types.JSONType (JSONType (..))
import System.IO.Unsafe (unsafeDupablePerformIO)

byteAt# :: Addr# -> Int# -> Word#
byteAt# addr# off# =
#if __GLASGOW_HASKELL__ >= 902
  word8ToWord# (indexWord8OffAddr# addr# off#)
#else
  indexWord8OffAddr# addr# off#
#endif
{-# INLINE byteAt# #-}

-- | Unboxed result of a reporting parser:
--   (# newOff#, (# err | val #) #) where newOff# == -1# means syntax error (NoParseResult).
type RepRes a = (# Int#, (# JSONError | a #) #)

type role ReportingParser representational

-- | Invariant: input @off#@ points at the first non-whitespace byte of the value.
-- On success or semantic error, returns @newOff# >= 0#@ pointing right after the value.
-- On syntax error (invalid JSON), returns @newOff# == -1#@.
newtype ReportingParser a = ReportingParser
  { runReportingParser ::
      ForeignPtrContents ->
      Addr# ->
      Int# ->
      Int# ->
      State# RealWorld ->
      (# State# RealWorld, RepRes a #)
  }

instance Functor ReportingParser where
  fmap f (ReportingParser p) = ReportingParser $ \fpc addr# off# end# s ->
    case p fpc addr# off# end# s of
      (# s', (# newOff#, r #) #)
        | isTrue# (newOff# <# 0#) -> (# s', (# -1#, (# ErrorInvalidJSON | #) #) #)
        | otherwise -> case r of
            (# err | #) -> (# s', (# newOff#, (# err | #) #) #)
            (# | a #) -> (# s', (# newOff#, (# | f a #) #) #)
  {-# INLINE fmap #-}
  x <$ ReportingParser p = ReportingParser $ \fpc addr# off# end# s ->
    case p fpc addr# off# end# s of
      (# s', (# newOff#, r #) #)
        | isTrue# (newOff# <# 0#) -> (# s', (# -1#, (# ErrorInvalidJSON | #) #) #)
        | otherwise -> case r of
            (# err | #) -> (# s', (# newOff#, (# err | #) #) #)
            (# | _ #) -> (# s', (# newOff#, (# | x #) #) #)
  {-# INLINE (<$) #-}

instance Semigroup (ReportingParser a) where
  ReportingParser lhs <> ReportingParser rhs = ReportingParser $ \fpc addr# off# end# s ->
    case lhs fpc addr# off# end# s of
      (# s1, (# o1#, r1 #) #)
        | isTrue# (o1# <# 0#) -> rhs fpc addr# off# end# s1
        | otherwise -> case r1 of
            (# | !val #) -> (# s1, (# o1#, (# | val #) #) #)
            (# !err1 | #) ->
              case rhs fpc addr# off# end# s1 of
                (# s2, (# o2#, r2 #) #)
                  | isTrue# (o2# <# 0#) -> (# s2, (# o1#, (# err1 | #) #) #)
                  | otherwise ->
                      let !maxO# = if isTrue# (o1# ># o2#) then o1# else o2#
                       in case r2 of
                            (# | !val2 #) -> (# s2, (# maxO#, (# | val2 #) #) #)
                            (# !err2 | #) -> (# s2, (# maxO#, (# err1 <> err2 | #) #) #)
  {-# INLINE (<>) #-}

type role ReportingObjectParser representational

newtype ReportingObjectParser a = ReportingObjectParser
  { unReportingObjectParser :: ObjectPlan ReportingParser a
  }

instance Functor ReportingObjectParser where
  fmap f (ReportingObjectParser p) = ReportingObjectParser (fmap f p)
  {-# INLINE fmap #-}

instance Applicative ReportingObjectParser where
  pure x = ReportingObjectParser (pure x)
  {-# INLINE pure #-}
  ReportingObjectParser f <*> ReportingObjectParser a = ReportingObjectParser (f <*> a)
  {-# INLINE (<*>) #-}

instance JSONObjectParser ReportingObjectParser where
  parseFieldWith label p = ReportingObjectParser (planField label p)
  {-# INLINE parseFieldWith #-}
  parseFieldWithDefault label p def = ReportingObjectParser (planFieldDefault label p def)
  {-# INLINE parseFieldWithDefault #-}

type role ReportingTupleParser representational

-- | Tuple parser that tracks item index and accumulates array errors only on failure.
data TupleRun a
  = TuplePure a
  | TupleRun
      !( ForeignPtrContents ->
         Addr# ->
         Int# ->
         Int# ->
         State# RealWorld ->
         (# State# RealWorld, Int#, (# JSONArrayError | a #) #)
       )

newtype ReportingTupleParser a = ReportingTupleParser
  { runReportingTupleParser :: Integer -> (Integer, TupleRun a)
  }

instance Functor ReportingTupleParser where
  fmap f (ReportingTupleParser cb) = ReportingTupleParser $ \idx ->
    case cb idx of
      (idx', TuplePure a) -> (idx', TuplePure (f a))
      (idx', TupleRun g) ->
        ( idx',
          TupleRun $ \fpc addr# off# end# s ->
            case g fpc addr# off# end# s of
              (# s', o#, r #)
                | isTrue# (o# <# 0#) -> (# s', -1#, (# mempty | #) #)
                | otherwise -> case r of
                    (# e | #) -> (# s', o#, (# e | #) #)
                    (# | a #) -> (# s', o#, (# | f a #) #)
        )
  {-# INLINE fmap #-}

instance Applicative ReportingTupleParser where
  pure a = ReportingTupleParser (,TuplePure a)
  {-# INLINE pure #-}
  ReportingTupleParser pf <*> ReportingTupleParser pa = ReportingTupleParser $ \idx ->
    let !(idx1, rf) = pf idx
        !(idx2, ra) = pa idx1
     in ( idx2,
          case (rf, ra) of
            (TuplePure f, TuplePure a) -> TuplePure (f a)
            (TuplePure f, TupleRun ga) ->
              TupleRun $ \fpc addr# off# end# s ->
                case ga fpc addr# off# end# s of
                  (# s', o#, (# e | #) #) -> (# s', o#, (# e | #) #)
                  (# s', o#, (# | a #) #) -> (# s', o#, (# | f a #) #)
            (TupleRun gf, TuplePure a) ->
              TupleRun $ \fpc addr# off# end# s ->
                case gf fpc addr# off# end# s of
                  (# s', o#, (# e | #) #) -> (# s', o#, (# e | #) #)
                  (# s', o#, (# | f #) #) -> (# s', o#, (# | f a #) #)
            (TupleRun gf, TupleRun ga) ->
              TupleRun $ \fpc addr# off# end# s0 ->
                case gf fpc addr# off# end# s0 of
                  (# s1, o1#, r1 #)
                    | isTrue# (o1# <# 0#) -> (# s1, -1#, (# mempty | #) #)
                    | otherwise ->
                        let !o2# = skipSpace# addr# o1# end#
                         in if isTrue# (o2# >=# end#) || isTrue# (neWord# (byteAt# addr# o2#) 44##)
                              then (# s1, -1#, (# mempty | #) #)
                              else
                                let !o3# = skipSpace# addr# (o2# +# 1#) end#
                                 in case ga fpc addr# o3# end# s1 of
                                      (# s2, o4#, r2 #)
                                        | isTrue# (o4# <# 0#) -> (# s2, -1#, (# mempty | #) #)
                                        | otherwise -> case r1 of
                                            (# | f #) -> case r2 of
                                              (# | a #) -> (# s2, o4#, (# | f a #) #)
                                              (# e2 | #) -> (# s2, o4#, (# e2 | #) #)
                                            (# e1 | #) -> case r2 of
                                              (# | _ #) -> (# s2, o4#, (# e1 | #) #)
                                              (# e2 | #) -> (# s2, o4#, (# e1 <> e2 | #) #)
        )
  {-# INLINE (<*>) #-}

instance JSONTupleParser ReportingTupleParser where
  consumeItemWith (ReportingParser itemP) = ReportingTupleParser $ \idx ->
    ( idx + 1,
      TupleRun $ \fpc addr# off# end# s ->
        case itemP fpc addr# off# end# s of
          (# s', (# o#, (# | a #) #) #) -> (# s', o#, (# | a #) #)
          (# s', (# o#, (# err | #) #) #)
            | isTrue# (o# <# 0#) -> (# s', -1#, (# mempty | #) #)
            | otherwise -> (# s', o#, (# MkJSONArrayError (Map.singleton idx err) | #) #)
    )
  {-# INLINE consumeItemWith #-}

-- | Classify the JSON type from the first byte, or Nothing if invalid.
jsonTypeFromByte# :: Word# -> Maybe JSONType
jsonTypeFromByte# b#
  | isTrue# (eqWord# b# 34##) = Just JSONTypeText
  | isTrue# (eqWord# b# 116##) || isTrue# (eqWord# b# 102##) = Just JSONTypeBool
  | isTrue# (eqWord# b# 110##) = Just JSONTypeNull
  | isTrue# (eqWord# b# 45##) || (isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)) = Just JSONTypeNumber
  | isTrue# (eqWord# b# 91##) = Just JSONTypeArray
  | isTrue# (eqWord# b# 123##) = Just JSONTypeObject
  | otherwise = Nothing
{-# INLINE jsonTypeFromByte# #-}

-- | Skip an unexpected JSON value and report ErrorBadType.
skipBadType ::
  JSONType ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, RepRes a #)
skipBadType expected addr# off# end# s
  | isTrue# (off# >=# end#) = (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
  | otherwise =
      case jsonTypeFromByte# (byteAt# addr# off#) of
        Nothing -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
        Just actual ->
          let !after# = skipValue# addr# off# end#
           in if isTrue# (after# <# 0#)
                then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                else (# s, (# after#, (# ErrorBadType expected actual | #) #) #)
{-# INLINE skipBadType #-}

instance JSONParser ReportingParser where
  parseObject = \objPlan ->
    let !co = compileObjectPlan (unReportingObjectParser objPlan)
     in runCompiledObjectReporting co
  {-# INLINE parseObject #-}

  parseDictionary = \(ReportingParser vp) -> ReportingParser $ \fpc addr# off# end# s0 ->
    if isTrue# (off# >=# end#)
      then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        if isTrue# (neWord# (byteAt# addr# off#) 123##)
          then skipBadType JSONTypeObject addr# off# end# s0
          else
            let !o0# = skipSpace# addr# (off# +# 1#) end#
             in if isTrue# (o0# >=# end#)
                  then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
                  else
                    if isTrue# (eqWord# (byteAt# addr# o0#) 125##)
                      then (# s0, (# o0# +# 1#, (# | [] #) #) #)
                      else loopDict fpc addr# end# vp o0# [] Map.empty s0
    where
      loopDict fpc addr# end# vp o# acc errs (s :: State# RealWorld)
        | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
            (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
        | otherwise =
            case parseText# fpc addr# (o# +# 1#) end# of
              (# afterKey#, keyTxt #)
                | isTrue# (afterKey# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                | otherwise ->
                    let !o1# = skipSpace# addr# afterKey# end#
                     in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
                          then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                          else
                            let !o2# = skipSpace# addr# (o1# +# 1#) end#
                             in case vp fpc addr# o2# end# s of
                                  (# s1, (# afterVal#, res #) #)
                                    | isTrue# (afterVal# <# 0#) -> (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
                                    | otherwise ->
                                        let !o3# = skipSpace# addr# afterVal# end#
                                            !(acc', errs') = case res of
                                              (# | val #) -> ((keyTxt, val) : acc, errs)
                                              (# err | #) -> (acc, Map.insertWith (<>) keyTxt err errs)
                                         in if isTrue# (o3# >=# end#)
                                              then (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
                                              else case byteAt# addr# o3# of
                                                44## -> loopDict fpc addr# end# vp (skipSpace# addr# (o3# +# 1#) end#) acc' errs' s1
                                                125##
                                                  | Map.null errs' -> (# s1, (# o3# +# 1#, (# | reverse acc' #) #) #)
                                                  | otherwise -> (# s1, (# o3# +# 1#, (# ErrorBadObject (MkJSONObjectError errs') | #) #) #)
                                                _ -> (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
  {-# INLINE parseDictionary #-}

  parseText = ReportingParser $ \fpc addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        if isTrue# (neWord# (byteAt# addr# off#) 34##)
          then skipBadType JSONTypeText addr# off# end# s
          else case parseText# fpc addr# (off# +# 1#) end# of
            (# newOff#, txt #)
              | isTrue# (newOff# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
              | otherwise -> (# s, (# newOff#, (# | txt #) #) #)
  {-# INLINE parseText #-}

  parseTextConstant expected =
    let !expectedBS = encodeUtf8 expected
        !isPlain = BS.all (\w -> w >= 32 && w /= 34 && w /= 92) expectedBS
     in ReportingParser $ \fpc addr# off# end# s ->
          if isTrue# (off# >=# end#)
            then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
            else
              if isTrue# (neWord# (byteAt# addr# off#) 34##)
                then skipBadType JSONTypeText addr# off# end# s
                else
                  let !newOff# = parseTextConstant# fpc isPlain expectedBS expected addr# off# end#
                   in if isTrue# (newOff# >=# 0#)
                        then (# s, (# newOff#, (# | () #) #) #)
                        else case parseText# fpc addr# (off# +# 1#) end# of
                          (# after#, actual #)
                            | isTrue# (after# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                            | otherwise -> (# s, (# after#, (# ErrorBadTextConstant expected actual | #) #) #)
  {-# INLINE parseTextConstant #-}

  parseTuple (ReportingTupleParser tp) =
    let !(_, trun) = tp 0
     in ReportingParser $ \fpc addr# off# end# s0 ->
          if isTrue# (off# >=# end#)
            then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
            else
              if isTrue# (neWord# (byteAt# addr# off#) 91##)
                then skipBadType JSONTypeArray addr# off# end# s0
                else
                  let !o0# = skipSpace# addr# (off# +# 1#) end#
                   in case trun of
                        TuplePure a ->
                          if isTrue# (o0# >=# end#) || isTrue# (neWord# (byteAt# addr# o0#) 93##)
                            then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
                            else (# s0, (# o0# +# 1#, (# | a #) #) #)
                        TupleRun g ->
                          case g fpc addr# o0# end# s0 of
                            (# s1, o1#, r #)
                              | isTrue# (o1# <# 0#) -> (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
                              | otherwise ->
                                  let !o2# = skipSpace# addr# o1# end#
                                   in if isTrue# (o2# >=# end#) || isTrue# (neWord# (byteAt# addr# o2#) 93##)
                                        then (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
                                        else case r of
                                          (# arrErr | #) -> (# s1, (# o2# +# 1#, (# ErrorBadArray arrErr | #) #) #)
                                          (# | a #) -> (# s1, (# o2# +# 1#, (# | a #) #) #)
  {-# INLINE parseTuple #-}

  parseArrayWith (ReportingParser ep) = ReportingParser $ \fpc addr# off# end# s0 ->
    if isTrue# (off# >=# end#)
      then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        if isTrue# (neWord# (byteAt# addr# off#) 91##)
          then skipBadType JSONTypeArray addr# off# end# s0
          else
            let !o0# = skipSpace# addr# (off# +# 1#) end#
             in if isTrue# (o0# >=# end#)
                  then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
                  else
                    if isTrue# (eqWord# (byteAt# addr# o0#) 93##)
                      then (# s0, (# o0# +# 1#, (# | [] #) #) #)
                      else loopArr fpc addr# end# ep o0# 0# [] Map.empty s0
    where
      loopArr fpc addr# end# ep o# idx# acc errs (s :: State# RealWorld) =
        case ep fpc addr# o# end# s of
          (# s1, (# afterVal#, res #) #)
            | isTrue# (afterVal# <# 0#) -> (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
            | otherwise ->
                let !o1# = skipSpace# addr# afterVal# end#
                    !(acc', errs') = case res of
                      (# | val #) -> (val : acc, errs)
                      (# err | #) -> (acc, Map.insert (toInteger (I# idx#)) err errs)
                 in if isTrue# (o1# >=# end#)
                      then (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
                      else case byteAt# addr# o1# of
                        44## -> loopArr fpc addr# end# ep (skipSpace# addr# (o1# +# 1#) end#) (idx# +# 1#) acc' errs' s1
                        93##
                          | Map.null errs' -> (# s1, (# o1# +# 1#, (# | reverse acc' #) #) #)
                          | otherwise -> (# s1, (# o1# +# 1#, (# ErrorBadArray (MkJSONArrayError errs') | #) #) #)
                        _ -> (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
  {-# INLINE parseArrayWith #-}

  parseNumber = ReportingParser $ \fpc addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        let !b# = byteAt# addr# off#
         in if isTrue# (eqWord# b# 45##) || (isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##))
              then case parseScientific# fpc addr# off# end# of
                (# newOff#, sci #)
                  | isTrue# (newOff# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                  | otherwise -> (# s, (# newOff#, (# | sci #) #) #)
              else skipBadType JSONTypeNumber addr# off# end# s
  {-# INLINE parseNumber #-}

  parseInt = ReportingParser $ \fpc addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        let !b# = byteAt# addr# off#
         in if isTrue# (eqWord# b# 45##) || (isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##))
              then case parseInt# addr# off# end# of
                (# newOff#, n# #)
                  | isTrue# (newOff# >=# 0#) -> (# s, (# newOff#, (# | I# n# #) #) #)
                  | isTrue# (newOff# ==# (-1#)) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                  | otherwise ->
                      case parseScientific# fpc addr# off# end# of
                        (# sciOff#, sci #)
                          | isTrue# (sciOff# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                          | otherwise -> (# s, (# sciOff#, (# | fromInteger (round sci) #) #) #)
              else skipBadType JSONTypeNumber addr# off# end# s
  {-# INLINE parseInt #-}

  parseDouble = ReportingParser $ \fpc addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        let !b# = byteAt# addr# off#
         in if isTrue# (eqWord# b# 45##) || (isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##))
              then case parseDouble# addr# off# end# of
                (# newOff#, d# #)
                  | isTrue# (newOff# >=# 0#) -> (# s, (# newOff#, (# | D# d# #) #) #)
                  | isTrue# (newOff# ==# (-1#)) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                  | otherwise ->
                      case parseScientific# fpc addr# off# end# of
                        (# sciOff#, sci #)
                          | isTrue# (sciOff# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                          | otherwise -> (# s, (# sciOff#, (# | Scientific.toRealFloat sci #) #) #)
              else skipBadType JSONTypeNumber addr# off# end# s
  {-# INLINE parseDouble #-}

  parseFloat = ReportingParser $ \fpc addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        let !b# = byteAt# addr# off#
         in if isTrue# (eqWord# b# 45##) || (isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##))
              then case parseDouble# addr# off# end# of
                (# newOff#, d# #)
                  | isTrue# (newOff# >=# 0#) -> (# s, (# newOff#, (# | F# (double2Float# d#) #) #) #)
                  | isTrue# (newOff# ==# (-1#)) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                  | otherwise ->
                      case parseScientific# fpc addr# off# end# of
                        (# sciOff#, sci #)
                          | isTrue# (sciOff# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                          | otherwise -> (# s, (# sciOff#, (# | Scientific.toRealFloat sci #) #) #)
              else skipBadType JSONTypeNumber addr# off# end# s
  {-# INLINE parseFloat #-}

  parseNull = ReportingParser $ \_ addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else
        if isTrue# (neWord# (byteAt# addr# off#) 110##)
          then skipBadType JSONTypeNull addr# off# end# s
          else
            if isTrue# ((off# +# 3#) <# end#)
              && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 117##)
              && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 108##)
              && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 108##)
              then (# s, (# off# +# 4#, (# | () #) #) #)
              else (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
  {-# INLINE parseNull #-}

  parseBool = ReportingParser $ \_ addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      else case byteAt# addr# off# of
        116## ->
          if isTrue# ((off# +# 3#) <# end#)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 114##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 117##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 101##)
            then (# s, (# off# +# 4#, (# | True #) #) #)
            else (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
        102## ->
          if isTrue# ((off# +# 4#) <# end#)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 97##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 108##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 115##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 4#)) 101##)
            then (# s, (# off# +# 5#, (# | False #) #) #)
            else (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
        _ -> skipBadType JSONTypeBool addr# off# end# s
  {-# INLINE parseBool #-}

  validateJSON (ReportingParser p) = ReportingParser $ \fpc addr# off# end# s ->
    case p fpc addr# off# end# s of
      (# s', (# newOff#, r #) #)
        | isTrue# (newOff# <# 0#) -> (# s', (# -1#, (# ErrorInvalidJSON | #) #) #)
        | otherwise -> case r of
            (# err | #) -> (# s', (# newOff#, (# err | #) #) #)
            (# | Left msg #) -> (# s', (# newOff#, (# ErrorMesage msg | #) #) #)
            (# | Right a #) -> (# s', (# newOff#, (# | a #) #) #)
  {-# INLINE validateJSON #-}

-- | Flat key-dispatch object parser with full JSONObjectError accumulation.
runCompiledObjectReporting :: CompiledObject ReportingParser a -> ReportingParser a
runCompiledObjectReporting !co = ReportingParser $ \fpc addr# off# end# s0 ->
  if isTrue# (off# >=# end#)
    then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
    else
      if isTrue# (neWord# (byteAt# addr# off#) 123##)
        then skipBadType JSONTypeObject addr# off# end# s0
        else
          let !o0# = skipSpace# addr# (off# +# 1#) end#
           in if isTrue# (o0# >=# end#)
                then (# s0, (# -1#, (# ErrorInvalidJSON | #) #) #)
                else
                  if isTrue# (eqWord# (byteAt# addr# o0#) 125##)
                    then finishEmptyRep co (o0# +# 1#) s0
                    else
                      if coNumFields co <= 64
                        then runSmallRep co fpc addr# o0# end# s0
                        else runLargeRep co fpc addr# o0# end# s0
{-# INLINE runCompiledObjectReporting #-}

finishEmptyRep ::
  CompiledObject ReportingParser a ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, RepRes a #)
finishEmptyRep co endObjOff# s0
  | null (coRequiredSlots co) =
      (# s0, (# endObjOff#, (# | evalPartial (coPartial co) #) #) #)
  | otherwise =
      let !missingMap =
            Map.fromList
              [ (fmName (indexFieldMeta (coFields co) slot#), ErrorNoValue)
                | I# slot# <- coRequiredSlots co
              ]
       in (# s0, (# endObjOff#, (# ErrorBadObject (MkJSONObjectError missingMap) | #) #) #)

runSmallRep ::
  CompiledObject ReportingParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, RepRes a #)
runSmallRep co fpc addr# firstKeyOff# end# s0 =
  case initObjectSlots# co s0 of
    (# s1, actionsArr#, readResult #) ->
      let !(W# reqMask#) = coRequiredMask co
       in loopKV actionsArr# readResult firstKeyOff# 0## reqMask# Map.empty s1
  where
    loopKV actionsArr# readResult o# seen# reqMask# errs s
      | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
          (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      | otherwise =
          let !keyStart# = o# +# 1#
           in case scanSimpleKey# addr# keyStart# end# of
                (# closeQ#, keyHash# #)
                  | isTrue# (closeQ# >=# 0#) ->
                      let !slot# = lookupFieldAddr# co addr# keyStart# (closeQ# -# keyStart#) keyHash#
                       in afterKey actionsArr# readResult (closeQ# +# 1#) slot# seen# reqMask# errs s
                  | isTrue# (closeQ# ==# (-2#)) ->
                      case parseText# fpc addr# keyStart# end# of
                        (# afterEsc#, txt #)
                          | isTrue# (afterEsc# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                          | otherwise ->
                              let !slot# = lookupFieldBS# co (encodeUtf8 txt)
                               in afterKey actionsArr# readResult afterEsc# slot# seen# reqMask# errs s
                  | otherwise -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)

    afterKey actionsArr# readResult afterKeyOff# slot# seen# reqMask# errs s =
      let !o1# = skipSpace# addr# afterKeyOff# end#
       in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
            then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
            else
              let !valOff# = skipSpace# addr# (o1# +# 1#) end#
               in if isTrue# (slot# <# 0#)
                    then
                      let !afterVal# = skipValue# addr# valOff# end#
                       in if isTrue# (afterVal# <# 0#)
                            then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                            else afterVal actionsArr# readResult afterVal# seen# reqMask# errs s
                    else case indexSmallArray# actionsArr# slot# of
                      (# SlotAction {saName = fname, saParser = ReportingParser fp, saWrite = writeSlot} #) ->
                        case fp fpc addr# valOff# end# s of
                          (# s1, (# afterVal#, res #) #)
                            | isTrue# (afterVal# <# 0#) -> (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
                            | otherwise ->
                                let !seen'# = or# seen# (uncheckedShiftL# 1## slot#)
                                 in case res of
                                      (# | val #) ->
                                        case writeSlot val s1 of
                                          s2 -> afterVal actionsArr# readResult afterVal# seen'# reqMask# errs s2
                                      (# err | #) ->
                                        let !errs' = Map.insertWith (<>) fname err errs
                                         in afterVal actionsArr# readResult afterVal# seen'# reqMask# errs' s1

    afterVal actionsArr# readResult afterValOff# seen# reqMask# errs s =
      let !o2# = skipSpace# addr# afterValOff# end#
       in if isTrue# (o2# >=# end#)
            then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
            else case byteAt# addr# o2# of
              44## -> loopKV actionsArr# readResult (skipSpace# addr# (o2# +# 1#) end#) seen# reqMask# errs s
              125## ->
                if isTrue# (eqWord# (and# seen# reqMask#) reqMask#) && Map.null errs
                  then case readResult s of
                    (# s1, result #) -> (# s1, (# o2# +# 1#, (# | result #) #) #)
                  else
                    let !finalErrs = addMissingSmall seen# errs (coRequiredSlots co)
                     in (# s, (# o2# +# 1#, (# ErrorBadObject (MkJSONObjectError finalErrs) | #) #) #)
              _ -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)

    addMissingSmall _ acc [] = acc
    addMissingSmall seen# acc (I# slot# : rest)
      | isTrue# (neWord# (and# seen# (uncheckedShiftL# 1## slot#)) 0##) =
          addMissingSmall seen# acc rest
      | otherwise =
          let !fname = fmName (indexFieldMeta (coFields co) slot#)
           in addMissingSmall seen# (Map.insertWith (<>) fname ErrorNoValue acc) rest

runLargeRep ::
  CompiledObject ReportingParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, RepRes a #)
runLargeRep co fpc addr# firstKeyOff# end# s0 =
  let !(I# n#) = coNumFields co
   in case initObjectSlots# co s0 of
        (# s1, actionsArr#, readResult #) ->
          case newByteArray# n# s1 of
            (# s2, seenArr# #) ->
              case setByteArray# seenArr# 0# n# 0# s2 of
                s3 -> loopKV actionsArr# readResult seenArr# firstKeyOff# Map.empty s3
  where
    loopKV actionsArr# readResult seenArr# o# errs s
      | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
          (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
      | otherwise =
          let !keyStart# = o# +# 1#
           in case scanSimpleKey# addr# keyStart# end# of
                (# closeQ#, keyHash# #)
                  | isTrue# (closeQ# >=# 0#) ->
                      let !slot# = lookupFieldAddr# co addr# keyStart# (closeQ# -# keyStart#) keyHash#
                       in afterKey actionsArr# readResult seenArr# (closeQ# +# 1#) slot# errs s
                  | isTrue# (closeQ# ==# (-2#)) ->
                      case parseText# fpc addr# keyStart# end# of
                        (# afterEsc#, txt #)
                          | isTrue# (afterEsc# <# 0#) -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                          | otherwise ->
                              let !slot# = lookupFieldBS# co (encodeUtf8 txt)
                               in afterKey actionsArr# readResult seenArr# afterEsc# slot# errs s
                  | otherwise -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)

    afterKey actionsArr# readResult seenArr# afterKeyOff# slot# errs s =
      let !o1# = skipSpace# addr# afterKeyOff# end#
       in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
            then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
            else
              let !valOff# = skipSpace# addr# (o1# +# 1#) end#
               in if isTrue# (slot# <# 0#)
                    then
                      let !afterVal# = skipValue# addr# valOff# end#
                       in if isTrue# (afterVal# <# 0#)
                            then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
                            else afterVal actionsArr# readResult seenArr# afterVal# errs s
                    else case indexSmallArray# actionsArr# slot# of
                      (# SlotAction {saName = fname, saParser = ReportingParser fp, saWrite = writeSlot} #) ->
                        case fp fpc addr# valOff# end# s of
                          (# s1, (# afterVal#, res #) #)
                            | isTrue# (afterVal# <# 0#) -> (# s1, (# -1#, (# ErrorInvalidJSON | #) #) #)
                            | otherwise ->
                                case writeInt8Array# seenArr# slot# (intToInt8# 1#) s1 of
                                  s2 -> case res of
                                    (# | val #) ->
                                      case writeSlot val s2 of
                                        s3 -> afterVal actionsArr# readResult seenArr# afterVal# errs s3
                                    (# err | #) ->
                                      let !errs' = Map.insertWith (<>) fname err errs
                                       in afterVal actionsArr# readResult seenArr# afterVal# errs' s2

    afterVal actionsArr# readResult seenArr# afterValOff# errs s =
      let !o2# = skipSpace# addr# afterValOff# end#
       in if isTrue# (o2# >=# end#)
            then (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)
            else case byteAt# addr# o2# of
              44## -> loopKV actionsArr# readResult seenArr# (skipSpace# addr# (o2# +# 1#) end#) errs s
              125## ->
                case collectMissing seenArr# errs (coRequiredSlots co) s of
                  (# s1, finalErrs #)
                    | Map.null finalErrs ->
                        case readResult s1 of
                          (# s2, result #) -> (# s2, (# o2# +# 1#, (# | result #) #) #)
                    | otherwise ->
                        (# s1, (# o2# +# 1#, (# ErrorBadObject (MkJSONObjectError finalErrs) | #) #) #)
              _ -> (# s, (# -1#, (# ErrorInvalidJSON | #) #) #)

    collectMissing _ acc [] s = (# s, acc #)
    collectMissing seenArr# acc (I# slot# : rest) s =
      case readInt8Array# seenArr# slot# s of
        (# s1, v# #)
          | isTrue# (int8ToInt# v# ==# 0#) ->
              let !fname = fmName (indexFieldMeta (coFields co) slot#)
               in collectMissing seenArr# (Map.insertWith (<>) fname ErrorNoValue acc) rest s1
          | otherwise -> collectMissing seenArr# acc rest s1

parseOrReportWith ::
  (forall parser. JSONParser parser => parser a) ->
  BS.ByteString ->
  Either JSONError a
parseOrReportWith (ReportingParser rp) (PS (ForeignPtr addr# fpc) (I# startOff#) (I# len#)) =
  unsafeDupablePerformIO $ IO $ \s0 ->
    let !end# = startOff# +# len#
        !o0# = skipSpace# addr# startOff# end#
     in case rp fpc addr# o0# end# s0 of
          (# s1, (# newOff#, res #) #) ->
            case touch# fpc s1 of
              s2
                | isTrue# (newOff# <# 0#) -> (# s2, Left ErrorInvalidJSON #)
                | otherwise -> case res of
                    (# err | #) -> (# s2, Left err #)
                    (# | val #) -> (# s2, Right val #)
{-# INLINE parseOrReportWith #-}

parseOrReport :: (FromJSON a) => BS.ByteString -> Either JSONError a
parseOrReport = parseOrReportWith fromJSON
{-# INLINE parseOrReport #-}
