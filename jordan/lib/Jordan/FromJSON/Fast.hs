{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

-- | High-performance pure-Haskell JSON parser using unboxed byte scanning
-- and compiled flat key-dispatch tables.
--
-- Avoids intermediate ASTs, HashMaps, permutation trees, and UTF-8 decoding
-- of skipped keys/values.
module Jordan.FromJSON.Fast
  ( FastParser (..),
    FastRes,
    parseFast,
    parseFastWith,
  )
where

import qualified Data.ByteString as BS
import Data.ByteString.Internal (ByteString (..))
import qualified Data.Scientific as Scientific
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import GHC.Exts
import GHC.ForeignPtr (ForeignPtr (..), ForeignPtrContents)
import GHC.IO (IO (..))
import Jordan.FromJSON.Class
import Jordan.FromJSON.Internal.ByteScan
import Jordan.FromJSON.Internal.ObjectTable
import System.IO.Unsafe (unsafeDupablePerformIO)

-- | Read byte at addr# + off# as an unboxed Word#.
byteAt# :: Addr# -> Int# -> Word#
byteAt# addr# off# =
#if __GLASGOW_HASKELL__ >= 902
  word8ToWord# (indexWord8OffAddr# addr# off#)
#else
  indexWord8OffAddr# addr# off#
#endif
{-# INLINE byteAt# #-}

-- | Unboxed parse result: either failure or @(newOff#, parsedValue)@.
type FastRes a = (# (# #) | (# Int#, a #) #)

type role FastParser representational

-- | Unboxed direct ByteString JSON parser.
--
-- Invariant: input @off#@ points at the first non-whitespace byte of the value.
-- On success, returns @(# | (# newOff#, val #) #)@ with @newOff#@ pointing right after the value.
-- On failure, returns @(# (# #) | #)@.
newtype FastParser a = FastParser
  { runFastParser ::
      ForeignPtrContents ->
      Addr# ->
      Int# ->
      Int# ->
      State# RealWorld ->
      (# State# RealWorld, FastRes a #)
  }

instance Functor FastParser where
  fmap f (FastParser p) = FastParser $ \fpc addr# off# end# s ->
    case p fpc addr# off# end# s of
      (# s', (# (# #) | #) #) -> (# s', (# (# #) | #) #)
      (# s', (# | (# newOff#, a #) #) #) -> (# s', (# | (# newOff#, f a #) #) #)
  {-# INLINE fmap #-}
  x <$ FastParser p = FastParser $ \fpc addr# off# end# s ->
    case p fpc addr# off# end# s of
      (# s', (# (# #) | #) #) -> (# s', (# (# #) | #) #)
      (# s', (# | (# newOff#, _ #) #) #) -> (# s', (# | (# newOff#, x #) #) #)
  {-# INLINE (<$) #-}

instance Semigroup (FastParser a) where
  FastParser lhs <> FastParser rhs = FastParser $ \fpc addr# off# end# s ->
    case lhs fpc addr# off# end# s of
      (# s', (# (# #) | #) #) -> rhs fpc addr# off# end# s'
      ok -> ok
  {-# INLINE (<>) #-}

instance Monoid (FastParser a) where
  mempty = FastParser $ \_ _ _ _ s -> (# s, (# (# #) | #) #)
  {-# INLINE mempty #-}

newtype FastObjectParser a = FastObjectParser
  { unFastObjectParser :: ObjectPlan FastParser a
  }

instance Functor FastObjectParser where
  fmap f (FastObjectParser p) = FastObjectParser (fmap f p)
  {-# INLINE fmap #-}

instance Applicative FastObjectParser where
  pure x = FastObjectParser (pure x)
  {-# INLINE pure #-}
  FastObjectParser f <*> FastObjectParser a = FastObjectParser (f <*> a)
  {-# INLINE (<*>) #-}

instance JSONObjectParser FastObjectParser where
  parseFieldWith label p = FastObjectParser (planField label p)
  {-# INLINE parseFieldWith #-}
  parseFieldWithDefault label p def = FastObjectParser (planFieldDefault label p def)
  {-# INLINE parseFieldWithDefault #-}

type role FastTupleParser representational

data FastTupleParser a
  = TuplePure a
  | TupleParse (FastParser a)

instance Functor FastTupleParser where
  fmap f (TuplePure a) = TuplePure (f a)
  fmap f (TupleParse p) = TupleParse (fmap f p)
  {-# INLINE fmap #-}

instance Applicative FastTupleParser where
  pure = TuplePure
  {-# INLINE pure #-}
  TuplePure f <*> TuplePure a = TuplePure (f a)
  TuplePure f <*> TupleParse pa = TupleParse (fmap f pa)
  TupleParse pf <*> TuplePure a = TupleParse (fmap ($ a) pf)
  TupleParse (FastParser pf) <*> TupleParse (FastParser pa) =
    TupleParse $ FastParser $ \fpc addr# off# end# s0 ->
      case pf fpc addr# off# end# s0 of
        (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
        (# s1, (# | (# o1#, f #) #) #) ->
          let !o2# = skipSpace# addr# o1# end#
           in if isTrue# (o2# >=# end#) || isTrue# (neWord# (byteAt# addr# o2#) 44##)
                then (# s1, (# (# #) | #) #)
                else
                  let !o3# = skipSpace# addr# (o2# +# 1#) end#
                   in case pa fpc addr# o3# end# s1 of
                        (# s2, (# (# #) | #) #) -> (# s2, (# (# #) | #) #)
                        (# s2, (# | (# o4#, a #) #) #) -> (# s2, (# | (# o4#, f a #) #) #)
  {-# INLINE (<*>) #-}

instance JSONTupleParser FastTupleParser where
  consumeItemWith p = TupleParse p
  {-# INLINE consumeItemWith #-}

instance JSONParser FastParser where
  parseObject = \objPlan ->
    let !co = compileObjectPlan (unFastObjectParser objPlan)
     in runCompiledObjectFast co
  {-# INLINE parseObject #-}

  parseDictionary = \valParser ->
    FastParser $ \fpc addr# off# end# s0 ->
      if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 123##)
        then (# s0, (# (# #) | #) #)
        else
          let !o0# = skipSpace# addr# (off# +# 1#) end#
           in if isTrue# (o0# >=# end#)
                then (# s0, (# (# #) | #) #)
                else
                  if isTrue# (eqWord# (byteAt# addr# o0#) 125##)
                    then (# s0, (# | (# o0# +# 1#, [] #) #) #)
                    else
                      let FastParser vp = valParser
                       in loopDict fpc addr# end# vp o0# [] s0
    where
      loopDict fpc addr# end# vp o# acc (s :: State# RealWorld)
        | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
            (# s, (# (# #) | #) #)
        | otherwise =
            case parseText# fpc addr# (o# +# 1#) end# of
              (# afterKey#, keyTxt #)
                | isTrue# (afterKey# <# 0#) -> (# s, (# (# #) | #) #)
                | otherwise ->
                    let !o1# = skipSpace# addr# afterKey# end#
                     in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
                          then (# s, (# (# #) | #) #)
                          else
                            let !o2# = skipSpace# addr# (o1# +# 1#) end#
                             in case vp fpc addr# o2# end# s of
                                  (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
                                  (# s1, (# | (# afterVal#, val #) #) #) ->
                                    let !o3# = skipSpace# addr# afterVal# end#
                                        !acc' = (keyTxt, val) : acc
                                     in if isTrue# (o3# >=# end#)
                                          then (# s1, (# (# #) | #) #)
                                          else case byteAt# addr# o3# of
                                            44## -> loopDict fpc addr# end# vp (skipSpace# addr# (o3# +# 1#) end#) acc' s1
                                            125## -> (# s1, (# | (# o3# +# 1#, reverse acc' #) #) #)
                                            _ -> (# s1, (# (# #) | #) #)
  {-# INLINE parseDictionary #-}

  parseText = FastParser $ \fpc addr# off# end# s ->
    if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 34##)
      then (# s, (# (# #) | #) #)
      else case parseText# fpc addr# (off# +# 1#) end# of
        (# newOff#, txt #)
          | isTrue# (newOff# <# 0#) -> (# s, (# (# #) | #) #)
          | otherwise -> (# s, (# | (# newOff#, txt #) #) #)
  {-# INLINE parseText #-}

  parseTextConstant expected =
    let !expectedBS = encodeUtf8 expected
        !isPlain = BS.all (\w -> w >= 32 && w /= 34 && w /= 92) expectedBS
     in FastParser $ \fpc addr# off# end# s ->
          let !newOff# = parseTextConstant# fpc isPlain expectedBS expected addr# off# end#
           in if isTrue# (newOff# <# 0#)
                then (# s, (# (# #) | #) #)
                else (# s, (# | (# newOff#, () #) #) #)
  {-# INLINE parseTextConstant #-}

  parseTuple = \tp ->
    case tp of
      TuplePure a -> FastParser $ \_ addr# off# end# s ->
        if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 91##)
          then (# s, (# (# #) | #) #)
          else
            let !o1# = skipSpace# addr# (off# +# 1#) end#
             in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 93##)
                  then (# s, (# (# #) | #) #)
                  else (# s, (# | (# o1# +# 1#, a #) #) #)
      TupleParse (FastParser inner) -> FastParser $ \fpc addr# off# end# s0 ->
        if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 91##)
          then (# s0, (# (# #) | #) #)
          else
            let !o1# = skipSpace# addr# (off# +# 1#) end#
             in case inner fpc addr# o1# end# s0 of
                  (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
                  (# s1, (# | (# o2#, a #) #) #) ->
                    let !o3# = skipSpace# addr# o2# end#
                     in if isTrue# (o3# >=# end#) || isTrue# (neWord# (byteAt# addr# o3#) 93##)
                          then (# s1, (# (# #) | #) #)
                          else (# s1, (# | (# o3# +# 1#, a #) #) #)
  {-# INLINE parseTuple #-}

  parseArrayWith = \elemParser ->
    FastParser $ \fpc addr# off# end# s0 ->
      if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 91##)
        then (# s0, (# (# #) | #) #)
        else
          let !o0# = skipSpace# addr# (off# +# 1#) end#
           in if isTrue# (o0# >=# end#)
                then (# s0, (# (# #) | #) #)
                else
                  if isTrue# (eqWord# (byteAt# addr# o0#) 93##)
                    then (# s0, (# | (# o0# +# 1#, [] #) #) #)
                    else
                      let FastParser ep = elemParser
                       in loopArr fpc addr# end# ep o0# [] s0
    where
      loopArr fpc addr# end# ep o# acc (s :: State# RealWorld) =
        case ep fpc addr# o# end# s of
          (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
          (# s1, (# | (# afterVal#, val #) #) #) ->
            let !o1# = skipSpace# addr# afterVal# end#
                !acc' = val : acc
             in if isTrue# (o1# >=# end#)
                  then (# s1, (# (# #) | #) #)
                  else case byteAt# addr# o1# of
                    44## -> loopArr fpc addr# end# ep (skipSpace# addr# (o1# +# 1#) end#) acc' s1
                    93## -> (# s1, (# | (# o1# +# 1#, reverse acc' #) #) #)
                    _ -> (# s1, (# (# #) | #) #)
  {-# INLINE parseArrayWith #-}

  parseNumber = FastParser $ \fpc addr# off# end# s ->
    case parseScientific# fpc addr# off# end# of
      (# newOff#, sci #)
        | isTrue# (newOff# <# 0#) -> (# s, (# (# #) | #) #)
        | otherwise -> (# s, (# | (# newOff#, sci #) #) #)
  {-# INLINE parseNumber #-}

  parseInt = FastParser $ \fpc addr# off# end# s ->
    case parseInt# addr# off# end# of
      (# newOff#, n# #)
        | isTrue# (newOff# >=# 0#) -> (# s, (# | (# newOff#, I# n# #) #) #)
        | isTrue# (newOff# ==# (-1#)) -> (# s, (# (# #) | #) #)
        | otherwise ->
            case parseScientific# fpc addr# off# end# of
              (# sciOff#, sci #)
                | isTrue# (sciOff# <# 0#) -> (# s, (# (# #) | #) #)
                | otherwise -> (# s, (# | (# sciOff#, fromInteger (round sci) #) #) #)
  {-# INLINE parseInt #-}

  parseDouble = FastParser $ \fpc addr# off# end# s ->
    case parseDouble# addr# off# end# of
      (# newOff#, d# #)
        | isTrue# (newOff# >=# 0#) -> (# s, (# | (# newOff#, D# d# #) #) #)
        | isTrue# (newOff# ==# (-1#)) -> (# s, (# (# #) | #) #)
        | otherwise ->
            case parseScientific# fpc addr# off# end# of
              (# sciOff#, sci #)
                | isTrue# (sciOff# <# 0#) -> (# s, (# (# #) | #) #)
                | otherwise -> (# s, (# | (# sciOff#, Scientific.toRealFloat sci #) #) #)
  {-# INLINE parseDouble #-}

  parseFloat = FastParser $ \fpc addr# off# end# s ->
    case parseDouble# addr# off# end# of
      (# newOff#, d# #)
        | isTrue# (newOff# >=# 0#) -> (# s, (# | (# newOff#, F# (double2Float# d#) #) #) #)
        | isTrue# (newOff# ==# (-1#)) -> (# s, (# (# #) | #) #)
        | otherwise ->
            case parseScientific# fpc addr# off# end# of
              (# sciOff#, sci #)
                | isTrue# (sciOff# <# 0#) -> (# s, (# (# #) | #) #)
                | otherwise -> (# s, (# | (# sciOff#, Scientific.toRealFloat sci #) #) #)
  {-# INLINE parseFloat #-}

  parseNull = FastParser $ \_ addr# off# end# s ->
    if isTrue# ((off# +# 3#) <# end#)
      && isTrue# (eqWord# (byteAt# addr# off#) 110##)
      && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 117##)
      && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 108##)
      && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 108##)
      then (# s, (# | (# off# +# 4#, () #) #) #)
      else (# s, (# (# #) | #) #)
  {-# INLINE parseNull #-}

  parseBool = FastParser $ \_ addr# off# end# s ->
    if isTrue# (off# >=# end#)
      then (# s, (# (# #) | #) #)
      else case byteAt# addr# off# of
        116## ->
          if isTrue# ((off# +# 3#) <# end#)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 114##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 117##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 101##)
            then (# s, (# | (# off# +# 4#, True #) #) #)
            else (# s, (# (# #) | #) #)
        102## ->
          if isTrue# ((off# +# 4#) <# end#)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 97##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 108##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 115##)
            && isTrue# (eqWord# (byteAt# addr# (off# +# 4#)) 101##)
            then (# s, (# | (# off# +# 5#, False #) #) #)
            else (# s, (# (# #) | #) #)
        _ -> (# s, (# (# #) | #) #)
  {-# INLINE parseBool #-}

  validateJSON (FastParser p) = FastParser $ \fpc addr# off# end# s ->
    case p fpc addr# off# end# s of
      (# s', (# (# #) | #) #) -> (# s', (# (# #) | #) #)
      (# s', (# | (# newOff#, res #) #) #) -> case res of
        Left _ -> (# s', (# (# #) | #) #)
        Right a -> (# s', (# | (# newOff#, a #) #) #)
  {-# INLINE validateJSON #-}

-- | Execute a compiled object parser with flat key dispatch and zero-allocation
-- skipping of extra keys.
runCompiledObjectFast :: CompiledObject FastParser a -> FastParser a
runCompiledObjectFast !co = FastParser $ \fpc addr# off# end# s0 ->
  if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 123##)
    then (# s0, (# (# #) | #) #)
    else
      let !o0# = skipSpace# addr# (off# +# 1#) end#
       in if isTrue# (o0# >=# end#)
            then (# s0, (# (# #) | #) #)
            else
              if isTrue# (eqWord# (byteAt# addr# o0#) 125##)
                then finishEmpty co (o0# +# 1#) s0
                else
                  if coNumFields co <= 64
                    then runSmall co fpc addr# o0# end# s0
                    else runLarge co fpc addr# o0# end# s0
{-# INLINE runCompiledObjectFast #-}

finishEmpty ::
  CompiledObject FastParser a ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
finishEmpty co endObjOff# s0
  | null (coRequiredSlots co) =
      (# s0, (# | (# endObjOff#, evalPartial (coPartial co) #) #) #)
  | otherwise = (# s0, (# (# #) | #) #)

-- | Fast path for objects with <= 64 expected fields (uses a single unboxed Word# bitmask).
runSmall ::
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runSmall co fpc addr# firstKeyOff# end# s0 =
  case initObjectSlots# co s0 of
    (# s1, actionsArr#, readResult #) ->
      let !(W# reqMask#) = coRequiredMask co
       in loopKV actionsArr# readResult firstKeyOff# 0## reqMask# s1
  where
    loopKV actionsArr# readResult o# seen# reqMask# s
      | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
          (# s, (# (# #) | #) #)
      | otherwise =
          let !keyStart# = o# +# 1#
           in case scanSimpleKey# addr# keyStart# end# of
                (# closeQ#, keyHash# #)
                  | isTrue# (closeQ# >=# 0#) ->
                      let !slot# = lookupFieldAddr# co addr# keyStart# (closeQ# -# keyStart#) keyHash#
                       in afterKey actionsArr# readResult (closeQ# +# 1#) slot# seen# reqMask# s
                  | isTrue# (closeQ# ==# (-2#)) ->
                      case parseText# fpc addr# keyStart# end# of
                        (# afterEsc#, txt #)
                          | isTrue# (afterEsc# <# 0#) -> (# s, (# (# #) | #) #)
                          | otherwise ->
                              let !slot# = lookupFieldBS# co (encodeUtf8 txt)
                               in afterKey actionsArr# readResult afterEsc# slot# seen# reqMask# s
                  | otherwise -> (# s, (# (# #) | #) #)

    afterKey actionsArr# readResult afterKeyOff# slot# seen# reqMask# s =
      let !o1# = skipSpace# addr# afterKeyOff# end#
       in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
            then (# s, (# (# #) | #) #)
            else
              let !valOff# = skipSpace# addr# (o1# +# 1#) end#
               in if isTrue# (slot# <# 0#)
                    then
                      let !afterVal# = skipValue# addr# valOff# end#
                       in if isTrue# (afterVal# <# 0#)
                            then (# s, (# (# #) | #) #)
                            else afterVal actionsArr# readResult afterVal# seen# reqMask# s
                    else case indexSmallArray# actionsArr# slot# of
                      (# SlotAction {saParser = FastParser fp, saWrite = writeSlot} #) ->
                        case fp fpc addr# valOff# end# s of
                          (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
                          (# s1, (# | (# afterVal#, val #) #) #) ->
                            case writeSlot val s1 of
                              s2 ->
                                let !seen'# = or# seen# (uncheckedShiftL# 1## slot#)
                                 in afterVal actionsArr# readResult afterVal# seen'# reqMask# s2

    afterVal actionsArr# readResult afterValOff# seen# reqMask# s =
      let !o2# = skipSpace# addr# afterValOff# end#
       in if isTrue# (o2# >=# end#)
            then (# s, (# (# #) | #) #)
            else case byteAt# addr# o2# of
              44## -> loopKV actionsArr# readResult (skipSpace# addr# (o2# +# 1#) end#) seen# reqMask# s
              125## ->
                if isTrue# (eqWord# (and# seen# reqMask#) reqMask#)
                  then case readResult s of
                    (# s1, result #) -> (# s1, (# | (# o2# +# 1#, result #) #) #)
                  else (# s, (# (# #) | #) #)
              _ -> (# s, (# (# #) | #) #)

-- | Fallback for objects with > 64 expected fields (uses a MutableByteArray# seen flags).
runLarge ::
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runLarge co fpc addr# firstKeyOff# end# s0 =
  let !(I# n#) = coNumFields co
   in case initObjectSlots# co s0 of
        (# s1, actionsArr#, readResult #) ->
          case newByteArray# n# s1 of
            (# s2, seenArr# #) ->
              case setByteArray# seenArr# 0# n# 0# s2 of
                s3 -> loopKV actionsArr# readResult seenArr# firstKeyOff# s3
  where
    loopKV actionsArr# readResult seenArr# o# s
      | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
          (# s, (# (# #) | #) #)
      | otherwise =
          let !keyStart# = o# +# 1#
           in case scanSimpleKey# addr# keyStart# end# of
                (# closeQ#, keyHash# #)
                  | isTrue# (closeQ# >=# 0#) ->
                      let !slot# = lookupFieldAddr# co addr# keyStart# (closeQ# -# keyStart#) keyHash#
                       in afterKey actionsArr# readResult seenArr# (closeQ# +# 1#) slot# s
                  | isTrue# (closeQ# ==# (-2#)) ->
                      case parseText# fpc addr# keyStart# end# of
                        (# afterEsc#, txt #)
                          | isTrue# (afterEsc# <# 0#) -> (# s, (# (# #) | #) #)
                          | otherwise ->
                              let !slot# = lookupFieldBS# co (encodeUtf8 txt)
                               in afterKey actionsArr# readResult seenArr# afterEsc# slot# s
                  | otherwise -> (# s, (# (# #) | #) #)

    afterKey actionsArr# readResult seenArr# afterKeyOff# slot# s =
      let !o1# = skipSpace# addr# afterKeyOff# end#
       in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
            then (# s, (# (# #) | #) #)
            else
              let !valOff# = skipSpace# addr# (o1# +# 1#) end#
               in if isTrue# (slot# <# 0#)
                    then
                      let !afterVal# = skipValue# addr# valOff# end#
                       in if isTrue# (afterVal# <# 0#)
                            then (# s, (# (# #) | #) #)
                            else afterVal actionsArr# readResult seenArr# afterVal# s
                    else case indexSmallArray# actionsArr# slot# of
                      (# SlotAction {saParser = FastParser fp, saWrite = writeSlot} #) ->
                        case fp fpc addr# valOff# end# s of
                          (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
                          (# s1, (# | (# afterVal#, val #) #) #) ->
                            case writeSlot val s1 of
                              s2 ->
                                case writeInt8Array# seenArr# slot# (intToInt8# 1#) s2 of
                                  s3 -> afterVal actionsArr# readResult seenArr# afterVal# s3

    afterVal actionsArr# readResult seenArr# afterValOff# s =
      let !o2# = skipSpace# addr# afterValOff# end#
       in if isTrue# (o2# >=# end#)
            then (# s, (# (# #) | #) #)
            else case byteAt# addr# o2# of
              44## -> loopKV actionsArr# readResult seenArr# (skipSpace# addr# (o2# +# 1#) end#) s
              125## ->
                case checkRequired seenArr# (coRequiredSlots co) s of
                  (# s1, True #) ->
                    case readResult s1 of
                      (# s2, result #) -> (# s2, (# | (# o2# +# 1#, result #) #) #)
                  (# s1, False #) -> (# s1, (# (# #) | #) #)
              _ -> (# s, (# (# #) | #) #)

    checkRequired _ [] s = (# s, True #)
    checkRequired seenArr# (I# slot# : rest) s =
      case readInt8Array# seenArr# slot# s of
        (# s1, v# #)
          | isTrue# (int8ToInt# v# ==# 0#) -> (# s1, False #)
          | otherwise -> checkRequired seenArr# rest s1

-- | Parse a 'ByteString' using an abstract Jordan 'JSONParser'.
parseFastWith ::
  (forall parser. JSONParser parser => parser a) ->
  BS.ByteString ->
  Either String a
parseFastWith (FastParser p) (PS (ForeignPtr addr# fpc) (I# startOff#) (I# len#)) =
  unsafeDupablePerformIO $ IO $ \s0 ->
    let !end# = startOff# +# len#
        !o0# = skipSpace# addr# startOff# end#
     in case p fpc addr# o0# end# s0 of
          (# s1, res #) ->
            case touch# fpc s1 of
              s2 -> case res of
                (# (# #) | #) -> (# s2, Left "Failed to parse JSON" #)
                (# | (# _, val #) #) -> (# s2, Right val #)
{-# INLINE parseFastWith #-}

-- | Parse a 'ByteString' into any 'FromJSON' type using the fast parser.
parseFast :: forall a. (FromJSON a) => BS.ByteString -> Either String a
parseFast = parseFastWith (fromJSON @a)
{-# INLINE parseFast #-}
