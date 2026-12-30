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

-- | High-performance pure-Haskell JSON parser using unboxed byte scanning,
-- compiled flat key-dispatch tables, and single-pass candidate-pruning @('<>')@
-- for object parser unions.
--
-- Avoids intermediate ASTs, HashMaps, permutation trees, and UTF-8 decoding
-- of skipped keys/values.
module Jordan.FromJSON.Fast
  ( FastParser (..),
    FastRes,
    FastRun,
    parseFast,
    parseFastWith,
  )
where

import qualified Data.ByteString as BS
import Data.ByteString.Internal (ByteString (..))
import qualified Data.Scientific as Scientific
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Foreign.Storable (sizeOf)
import GHC.Exts
import GHC.ForeignPtr (ForeignPtr (..), ForeignPtrContents)
import GHC.IO (IO (..))
import Jordan.FromJSON.Class
import Jordan.FromJSON.Internal.ByteScan
import Jordan.FromJSON.Internal.ObjectTable
import Jordan.FromJSON.Internal.ObjectUnion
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

-- | Raw unboxed runner function for a 'FastParser'.
type FastRun a =
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)

data AltSeg a
  = SegBasic !(FastRun a)
  | SegObjects [CompiledObject FastParser a]

type role AltSeg representational

data FPKind a
  = FKBasic
  | FKTextConst !TextConstInfo
  | FKObjects [CompiledObject FastParser a]
  | FKAlts [AltSeg a]

type role FPKind representational

type role FastParser representational

-- | Unboxed direct ByteString JSON parser.
--
-- Invariant: input @off#@ points at the first non-whitespace byte of the value.
-- On success, returns @(# | (# newOff#, val #) #)@ with @newOff#@ pointing right after the value.
-- On failure, returns @(# (# #) | #)@.
data FastParser a = FastParser
  { runFastParser :: FastRun a,
    fpKind :: !(FPKind a)
  }

mkBasic :: FastRun a -> FastParser a
mkBasic !r = FastParser r FKBasic
{-# INLINE mkBasic #-}

fmapRun :: (a -> b) -> FastRun a -> FastRun b
fmapRun f p = \fpc addr# off# end# s ->
  case p fpc addr# off# end# s of
    (# s', (# (# #) | #) #) -> (# s', (# (# #) | #) #)
    (# s', (# | (# newOff#, a #) #) #) -> (# s', (# | (# newOff#, f a #) #) #)
{-# INLINE fmapRun #-}

constRun :: b -> FastRun a -> FastRun b
constRun x p = \fpc addr# off# end# s ->
  case p fpc addr# off# end# s of
    (# s', (# (# #) | #) #) -> (# s', (# (# #) | #) #)
    (# s', (# | (# newOff#, _ #) #) #) -> (# s', (# | (# newOff#, x #) #) #)
{-# INLINE constRun #-}

seqAlt :: FastRun a -> FastRun a -> FastRun a
seqAlt lhs rhs = \fpc addr# off# end# s ->
  case lhs fpc addr# off# end# s of
    (# s', (# (# #) | #) #) -> rhs fpc addr# off# end# s'
    ok -> ok
{-# INLINE seqAlt #-}

mapAltSeg :: (a -> b) -> AltSeg a -> AltSeg b
mapAltSeg f (SegBasic r) = SegBasic (fmapRun f r)
mapAltSeg f (SegObjects cos') = SegObjects (map (mapCompiledObject f) cos')

constAltSeg :: b -> AltSeg a -> AltSeg b
constAltSeg x (SegBasic r) = SegBasic (constRun x r)
constAltSeg x (SegObjects cos') = SegObjects (map (mapCompiledObject (const x)) cos')

toAltSegs :: FastParser a -> [AltSeg a]
toAltSegs (FastParser r FKBasic) = [SegBasic r]
toAltSegs (FastParser r (FKTextConst _)) = [SegBasic r]
toAltSegs (FastParser _ (FKObjects cos')) = [SegObjects cos']
toAltSegs (FastParser _ (FKAlts segs)) = segs

mergeAltSegs :: [AltSeg a] -> [AltSeg a] -> [AltSeg a]
mergeAltSegs [] ys = ys
mergeAltSegs xs [] = xs
mergeAltSegs [SegObjects a] (SegObjects b : rest) = SegObjects (a ++ b) : rest
mergeAltSegs [SegBasic a] (SegBasic b : rest) = SegBasic (seqAlt a b) : rest
mergeAltSegs (x : xs) ys = x : mergeAltSegs xs ys

compileAndRunSegs :: [AltSeg a] -> FastRun a
compileAndRunSegs segs =
  let !compiled = buildSegsRun segs
   in \fpc addr# off# end# s -> compiled fpc addr# off# end# s
  where
    buildSegsRun [] = \_ _ _ _ s -> (# s, (# (# #) | #) #)
    buildSegsRun [SegBasic r] = r
    buildSegsRun [SegObjects cos'] = buildUnionRun cos'
    buildSegsRun (SegBasic r : rest) = seqAlt r (buildSegsRun rest)
    buildSegsRun (SegObjects cos' : rest) = seqAlt (buildUnionRun cos') (buildSegsRun rest)

instance Functor FastParser where
  fmap f (FastParser p kind) =
    case kind of
      FKBasic -> FastParser (fmapRun f p) FKBasic
      FKTextConst info -> FastParser (fmapRun f p) (FKTextConst info)
      FKObjects cos' -> FastParser (fmapRun f p) (FKObjects (map (mapCompiledObject f) cos'))
      FKAlts segs -> FastParser (fmapRun f p) (FKAlts (map (mapAltSeg f) segs))
  {-# INLINE fmap #-}
  x <$ FastParser p kind =
    case kind of
      FKBasic -> FastParser (constRun x p) FKBasic
      FKTextConst info -> FastParser (constRun x p) (FKTextConst info)
      FKObjects cos' -> FastParser (constRun x p) (FKObjects (map (mapCompiledObject (const x)) cos'))
      FKAlts segs -> FastParser (constRun x p) (FKAlts (map (constAltSeg x) segs))
  {-# INLINE (<$) #-}

instance Semigroup (FastParser a) where
  lhs@(FastParser r1 k1) <> rhs@(FastParser r2 k2) =
    case (k1, k2) of
      (FKObjects xs, FKObjects ys) ->
        let allObjs = xs ++ ys
         in FastParser (compileAndRunUnion allObjs) (FKObjects allObjs)
      (FKBasic, FKBasic) -> FastParser (seqAlt r1 r2) FKBasic
      (FKBasic, FKTextConst _) -> FastParser (seqAlt r1 r2) FKBasic
      (FKTextConst _, FKBasic) -> FastParser (seqAlt r1 r2) FKBasic
      (FKTextConst _, FKTextConst _) -> FastParser (seqAlt r1 r2) FKBasic
      _ ->
        let segs = mergeAltSegs (toAltSegs lhs) (toAltSegs rhs)
         in FastParser (compileAndRunSegs segs) (FKAlts segs)
  {-# INLINE (<>) #-}

instance Monoid (FastParser a) where
  mempty = mkBasic $ \_ _ _ _ s -> (# s, (# (# #) | #) #)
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
  TupleParse pf <*> TupleParse pa =
    TupleParse $ mkBasic $ \fpc addr# off# end# s0 ->
      case runFastParser pf fpc addr# off# end# s0 of
        (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
        (# s1, (# | (# o1#, f #) #) #) ->
          let !o2# = skipSpace# addr# o1# end#
           in if isTrue# (o2# >=# end#) || isTrue# (neWord# (byteAt# addr# o2#) 44##)
                then (# s1, (# (# #) | #) #)
                else
                  let !o3# = skipSpace# addr# (o2# +# 1#) end#
                   in case runFastParser pa fpc addr# o3# end# s1 of
                        (# s2, (# (# #) | #) #) -> (# s2, (# (# #) | #) #)
                        (# s2, (# | (# o4#, a #) #) #) -> (# s2, (# | (# o4#, f a #) #) #)
  {-# INLINE (<*>) #-}

instance JSONTupleParser FastTupleParser where
  consumeItemWith p = TupleParse p
  {-# INLINE consumeItemWith #-}

instance JSONParser FastParser where
  parseObject = \objPlan ->
    let !co = compileObjectPlan (unFastObjectParser objPlan)
     in FastParser (runCompiledObjectFast# co) (FKObjects [co])
  {-# INLINE parseObject #-}

  parseDictionary = \valParser ->
    mkBasic $ \fpc addr# off# end# s0 ->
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
                      let !vp = runFastParser valParser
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

  parseText = mkBasic $ \fpc addr# off# end# s ->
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
        !info = TextConstInfo expectedBS (hashBS expectedBS)
        !run = \fpc addr# off# end# s ->
          let !newOff# = parseTextConstant# fpc isPlain expectedBS expected addr# off# end#
           in if isTrue# (newOff# <# 0#)
                then (# s, (# (# #) | #) #)
                else (# s, (# | (# newOff#, () #) #) #)
     in FastParser run (FKTextConst info)
  {-# INLINE parseTextConstant #-}

  parseTuple = \tp ->
    case tp of
      TuplePure a -> mkBasic $ \_ addr# off# end# s ->
        if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 91##)
          then (# s, (# (# #) | #) #)
          else
            let !o1# = skipSpace# addr# (off# +# 1#) end#
             in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 93##)
                  then (# s, (# (# #) | #) #)
                  else (# s, (# | (# o1# +# 1#, a #) #) #)
      TupleParse innerP -> mkBasic $ \fpc addr# off# end# s0 ->
        if isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 91##)
          then (# s0, (# (# #) | #) #)
          else
            let !o1# = skipSpace# addr# (off# +# 1#) end#
                !inner = runFastParser innerP
             in case inner fpc addr# o1# end# s0 of
                  (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
                  (# s1, (# | (# o2#, a #) #) #) ->
                    let !o3# = skipSpace# addr# o2# end#
                     in if isTrue# (o3# >=# end#) || isTrue# (neWord# (byteAt# addr# o3#) 93##)
                          then (# s1, (# (# #) | #) #)
                          else (# s1, (# | (# o3# +# 1#, a #) #) #)
  {-# INLINE parseTuple #-}

  parseArrayWith = \elemParser ->
    mkBasic $ \fpc addr# off# end# s0 ->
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
                      let !ep = runFastParser elemParser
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

  parseNumber = mkBasic $ \fpc addr# off# end# s ->
    case parseScientific# fpc addr# off# end# of
      (# newOff#, sci #)
        | isTrue# (newOff# <# 0#) -> (# s, (# (# #) | #) #)
        | otherwise -> (# s, (# | (# newOff#, sci #) #) #)
  {-# INLINE parseNumber #-}

  parseInt = mkBasic $ \fpc addr# off# end# s ->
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

  parseDouble = mkBasic $ \fpc addr# off# end# s ->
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

  parseFloat = mkBasic $ \fpc addr# off# end# s ->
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

  parseNull = mkBasic $ \_ addr# off# end# s ->
    if isTrue# ((off# +# 3#) <# end#)
      && isTrue# (eqWord# (byteAt# addr# off#) 110##)
      && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 117##)
      && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 108##)
      && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 108##)
      then (# s, (# | (# off# +# 4#, () #) #) #)
      else (# s, (# (# #) | #) #)
  {-# INLINE parseNull #-}

  parseBool = mkBasic $ \_ addr# off# end# s ->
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

  validateJSON p = mkBasic $ \fpc addr# off# end# s ->
    case runFastParser p fpc addr# off# end# s of
      (# s', (# (# #) | #) #) -> (# s', (# (# #) | #) #)
      (# s', (# | (# newOff#, res #) #) #) -> case res of
        Left _ -> (# s', (# (# #) | #) #)
        Right a -> (# s', (# | (# newOff#, a #) #) #)
  {-# INLINE validateJSON #-}

-- | Execute a compiled single object parser with flat key dispatch and
-- zero-allocation skipping of extra keys.
runCompiledObjectFast# :: CompiledObject FastParser a -> FastRun a
runCompiledObjectFast# !co = \fpc addr# off# end# s0 ->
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
                  if coNumFields co <= wordBitSize
                    then runSmall co fpc addr# o0# end# s0
                    else runLarge co fpc addr# o0# end# s0
{-# INLINE runCompiledObjectFast# #-}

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
       in runSmallLoopKV co fpc addr# end# actionsArr# readResult firstKeyOff# 0## reqMask# s1

runSmallLoopKV ::
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  SmallArray# (SlotAction FastParser RealWorld) ->
  (State# RealWorld -> (# State# RealWorld, a #)) ->
  Int# ->
  Word# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runSmallLoopKV co fpc addr# end# actionsArr# readResult o# seen# reqMask# s
  | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
      (# s, (# (# #) | #) #)
  | otherwise =
      let !keyStart# = o# +# 1#
       in case scanSimpleKey# addr# keyStart# end# of
            (# closeQ#, keyHash# #)
              | isTrue# (closeQ# >=# 0#) ->
                  let !slot# = lookupFieldAddr# co addr# keyStart# (closeQ# -# keyStart#) keyHash#
                   in runSmallAfterKey co fpc addr# end# actionsArr# readResult (closeQ# +# 1#) slot# seen# reqMask# s
              | isTrue# (closeQ# ==# (-2#)) ->
                  case parseText# fpc addr# keyStart# end# of
                    (# afterEsc#, txt #)
                      | isTrue# (afterEsc# <# 0#) -> (# s, (# (# #) | #) #)
                      | otherwise ->
                          let !slot# = lookupFieldBS# co (encodeUtf8 txt)
                           in runSmallAfterKey co fpc addr# end# actionsArr# readResult afterEsc# slot# seen# reqMask# s
              | otherwise -> (# s, (# (# #) | #) #)

runSmallAfterKey ::
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  SmallArray# (SlotAction FastParser RealWorld) ->
  (State# RealWorld -> (# State# RealWorld, a #)) ->
  Int# ->
  Int# ->
  Word# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runSmallAfterKey co fpc addr# end# actionsArr# readResult afterKeyOff# slot# seen# reqMask# s =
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
                        else runSmallAfterVal co fpc addr# end# actionsArr# readResult afterVal# seen# reqMask# s
                else case indexSmallArray# actionsArr# slot# of
                  (# SlotAction {saParser = fpP, saWrite = writeSlot} #) ->
                    case runFastParser fpP fpc addr# valOff# end# s of
                      (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
                      (# s1, (# | (# afterVal#, val #) #) #) ->
                        case writeSlot val s1 of
                          s2 ->
                            let !seen'# = or# seen# (uncheckedShiftL# 1## slot#)
                             in runSmallAfterVal co fpc addr# end# actionsArr# readResult afterVal# seen'# reqMask# s2

runSmallAfterVal ::
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  SmallArray# (SlotAction FastParser RealWorld) ->
  (State# RealWorld -> (# State# RealWorld, a #)) ->
  Int# ->
  Word# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runSmallAfterVal co fpc addr# end# actionsArr# readResult afterValOff# seen# reqMask# s =
  let !o2# = skipSpace# addr# afterValOff# end#
   in if isTrue# (o2# >=# end#)
        then (# s, (# (# #) | #) #)
        else case byteAt# addr# o2# of
          44## -> runSmallLoopKV co fpc addr# end# actionsArr# readResult (skipSpace# addr# (o2# +# 1#) end#) seen# reqMask# s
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
                      (# SlotAction {saParser = fpP, saWrite = writeSlot} #) ->
                        case runFastParser fpP fpc addr# valOff# end# s of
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

--------------------------------------------------------------------------------
-- Candidate-pruning single-pass object union parser
--------------------------------------------------------------------------------

extractTextConst :: FastParser b -> Maybe TextConstInfo
extractTextConst (FastParser _ (FKTextConst info)) = Just info
extractTextConst _ = Nothing

compileAndRunUnion :: [CompiledObject FastParser a] -> FastRun a
compileAndRunUnion objs =
  let !compiled = buildUnionRun objs
   in \fpc addr# off# end# s -> compiled fpc addr# off# end# s

buildUnionRun :: [CompiledObject FastParser a] -> FastRun a
buildUnionRun [] = \_ _ _ _ s -> (# s, (# (# #) | #) #)
buildUnionRun [co] = runCompiledObjectFast# co
buildUnionRun objs =
  let chunks = splitChunks wordBitSize objs
   in foldr1 seqAlt (map buildChunkRun chunks)
  where
    splitChunks _ [] = []
    splitChunks n xs =
      let (h, t) = splitAt n xs
       in h : splitChunks n t

    buildChunkRun [co] = runCompiledObjectFast# co
    buildChunkRun chunk =
      let !cou = compileObjectUnion extractTextConst chunk
       in if couHasDupOwnFields cou
            then foldr1 seqAlt (map runCompiledObjectFast# chunk)
            else runCompiledObjectUnion# cou

fitsInWordMask# :: Int# -> Bool
fitsInWordMask# n# = case wordBitSize of I# w# -> isTrue# (n# <=# w#)
{-# INLINE fitsInWordMask# #-}

isSingleBit# :: Word# -> Bool
isSingleBit# w# = isTrue# (neWord# w# 0##) && isTrue# (eqWord# (and# w# (minusWord# w# 1##)) 0##)
{-# INLINE isSingleBit# #-}

-- | Sequential fallback for duplicate union keys within an object.
runSequentialUnion ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runSequentialUnion cou = runSequentialUnionFrom cou 0#

runSequentialUnionFrom ::
  CompiledObjectUnion FastParser a ->
  Int# ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runSequentialUnionFrom cou startIdx# fpc addr# objOff# end# s0 =
  let !(I# numV#) = couNumVariants cou
   in go startIdx# numV# s0
  where
    go i# numV# s
      | isTrue# (i# >=# numV#) = (# s, (# (# #) | #) #)
      | otherwise =
          let !co = viCompiled (indexVariantInfo cou i#)
           in case runCompiledObjectFast# co fpc addr# objOff# end# s of
                (# s', (# (# #) | #) #) -> go (i# +# 1#) numV# s'
                ok -> ok

runSequentialMaskFromKey ::
  CompiledObjectUnion FastParser a ->
  Word# ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
runSequentialMaskFromKey cou mask# fpc addr# keyOff# end# s0 =
  go mask# s0
  where
    go m# s
      | isTrue# (eqWord# m# 0##) = (# s, (# (# #) | #) #)
      | otherwise =
          let !v# = word2Int# (ctz# m#)
              !m'# = and# m# (minusWord# m# 1##)
              !co = viCompiled (indexVariantInfo cou v#)
              !res =
                if coNumFields co <= wordBitSize
                  then runSmall co fpc addr# keyOff# end# s
                  else runLarge co fpc addr# keyOff# end# s
           in case res of
                (# s', (# (# #) | #) #) -> go m'# s'
                ok -> ok

-- | Find the variant's own slot index corresponding to a unified key ID, or -1#.
findVariantSlotForKid# :: VariantInfo FastParser a -> Int# -> Int#
findVariantSlotForKid# vi kid# =
  let !(I# nf#) = coNumFields (viCompiled vi)
      !s2k = viSlotToKid vi
   in go 0# nf# s2k
  where
    go i# nf# s2k
      | isTrue# (i# >=# nf#) = -1#
      | isTrue# (indexIntSmallArr# s2k i# ==# kid#) = i#
      | otherwise = go (i# +# 1#) nf# s2k
{-# INLINE findVariantSlotForKid# #-}

-- | Allocate and initialize the unboxed Int# offsets array to -1# for all K union keys.
allocOffsetsArr# ::
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, MutableByteArray# RealWorld #)
allocOffsetsArr# numKeys# s0 =
  let !(I# intSz#) = sizeOf (0 :: Int)
      !byteLen# = numKeys# *# intSz#
   in case newByteArray# byteLen# s0 of
        (# s1, marr# #) ->
          case setByteArray# marr# 0# byteLen# (-1#) s1 of
            s2 -> (# s2, marr# #)
{-# INLINE allocOffsetsArr# #-}

-- | Single-pass candidate-pruning union parser for 2..64 object variants.
runCompiledObjectUnion# :: CompiledObjectUnion FastParser a -> FastRun a
runCompiledObjectUnion# !cou = \fpc addr# objOff# end# s0 ->
  if isTrue# (objOff# >=# end#) || isTrue# (neWord# (byteAt# addr# objOff#) 123##)
    then (# s0, (# (# #) | #) #)
    else
      let !o0# = skipSpace# addr# (objOff# +# 1#) end#
       in if isTrue# (o0# >=# end#)
            then (# s0, (# (# #) | #) #)
            else
              if isTrue# (eqWord# (byteAt# addr# o0#) 125##)
                then finishUnionEmpty cou (o0# +# 1#) s0
                else
                  let !(W# allMask#) = couAllMask cou
                   in loopNoOffsets cou fpc addr# objOff# end# o0# allMask# s0

finishUnionEmptyMasked ::
  CompiledObjectUnion FastParser a ->
  Word# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
finishUnionEmptyMasked cou live# endObjOff# s0 =
  let !(W# emptyReq#) = couEmptyReqMask cou
      !emptyLive# = and# live# emptyReq#
   in if isTrue# (eqWord# emptyLive# 0##)
        then (# s0, (# (# #) | #) #)
        else
          let !v# = word2Int# (ctz# emptyLive#)
              !co = viCompiled (indexVariantInfo cou v#)
           in (# s0, (# | (# endObjOff#, evalPartial (coPartial co) #) #) #)
{-# INLINE finishUnionEmptyMasked #-}

finishUnionEmpty ::
  CompiledObjectUnion FastParser a ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
finishUnionEmpty cou endObjOff# s0 =
  case couEmptyWinner cou of
    Just val -> (# s0, (# | (# endObjOff#, val #) #) #)
    Nothing -> (# s0, (# (# #) | #) #)
{-# INLINE finishUnionEmpty #-}

-- | Phase 1: before any known union key has been deferred.
-- Leading unknown keys are skipped with zero allocations. If the first known
-- key is a constant-dispatch key that narrows liveMask to a single variant,
-- transitions directly to runSmall without allocating offsetsArr#.
loopNoOffsets ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
loopNoOffsets cou fpc addr# objOff# end# o# live# s
  | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
      (# s, (# (# #) | #) #)
  | otherwise =
      let !keyStart# = o# +# 1#
       in case scanSimpleKey# addr# keyStart# end# of
            (# closeQ#, keyHash# #)
              | isTrue# (closeQ# >=# 0#) ->
                  let !kid# = lookupUnionKeyAddr# cou addr# keyStart# (closeQ# -# keyStart#) keyHash#
                   in afterKeyNoOffsets cou fpc addr# objOff# end# (closeQ# +# 1#) kid# live# s
              | isTrue# (closeQ# ==# (-2#)) ->
                  case parseText# fpc addr# keyStart# end# of
                    (# afterEsc#, txt #)
                      | isTrue# (afterEsc# <# 0#) -> (# s, (# (# #) | #) #)
                      | otherwise ->
                          let !kid# = lookupUnionKeyBS# cou (encodeUtf8 txt)
                           in afterKeyNoOffsets cou fpc addr# objOff# end# afterEsc# kid# live# s
              | otherwise -> (# s, (# (# #) | #) #)

afterKeyNoOffsets ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  Int# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
afterKeyNoOffsets cou fpc addr# objOff# end# afterKeyOff# kid# live# s =
  let !o1# = skipSpace# addr# afterKeyOff# end#
   in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
        then (# s, (# (# #) | #) #)
        else
          let !valOff# = skipSpace# addr# (o1# +# 1#) end#
           in if isTrue# (kid# <# 0#)
                then
                  let !afterVal# = skipValue# addr# valOff# end#
                   in if isTrue# (afterVal# <# 0#)
                        then (# s, (# (# #) | #) #)
                        else afterValNoOffsets cou fpc addr# objOff# end# afterVal# live# s
                else
                  let !ukm = indexUnionKey cou kid#
                      !(I# numKeys#) = couNumKeys cou
                   in case ukmConstTable ukm of
                        Just cdt ->
                          case evalConstDispatch cdt fpc addr# valOff# end# live# of
                            (# afterVal#, live'# #)
                              | isTrue# (afterVal# <# 0#) || isTrue# (eqWord# live'# 0##) ->
                                  (# s, (# (# #) | #) #)
                              | isSingleBit# live'# ->
                                  let !v# = word2Int# (ctz# live'#)
                                      !vi = indexVariantInfo cou v#
                                      !co = viCompiled vi
                                   in if coNumFields co <= wordBitSize
                                        then transitionSingleNoOffsets vi co fpc addr# end# kid# valOff# afterVal# s
                                        else enterDeferred cou fpc addr# objOff# end# numKeys# kid# valOff# afterVal# live'# s
                              | otherwise ->
                                  enterDeferred cou fpc addr# objOff# end# numKeys# kid# valOff# afterVal# live'# s
                        Nothing ->
                          let !(W# pmask#) = ukmPresentMask ukm
                              !presentLive# = and# live# pmask#
                           in if isSingleBit# presentLive#
                                then
                                  let !v# = word2Int# (ctz# presentLive#)
                                      !vi = indexVariantInfo cou v#
                                      !co = viCompiled vi
                                   in if coNumFields co <= wordBitSize
                                        then trySingleUniqueNoOffsets cou vi co fpc addr# objOff# end# numKeys# kid# valOff# live# v# s
                                        else
                                          let !afterVal# = skipValue# addr# valOff# end#
                                           in if isTrue# (afterVal# <# 0#)
                                                then (# s, (# (# #) | #) #)
                                                else enterDeferred cou fpc addr# objOff# end# numKeys# kid# valOff# afterVal# live# s
                                else
                                  let !afterVal# = skipValue# addr# valOff# end#
                                   in if isTrue# (afterVal# <# 0#)
                                        then (# s, (# (# #) | #) #)
                                        else enterDeferred cou fpc addr# objOff# end# numKeys# kid# valOff# afterVal# live# s

afterValNoOffsets ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
afterValNoOffsets cou fpc addr# objOff# end# afterValOff# live# s =
  let !o2# = skipSpace# addr# afterValOff# end#
   in if isTrue# (o2# >=# end#)
        then (# s, (# (# #) | #) #)
        else case byteAt# addr# o2# of
          44## -> loopNoOffsets cou fpc addr# objOff# end# (skipSpace# addr# (o2# +# 1#) end#) live# s
          125## -> finishUnionEmptyMasked cou live# (o2# +# 1#) s
          _ -> (# s, (# (# #) | #) #)

-- | Transition directly from the first constant-matched key into runSmall
-- without ever allocating offsetsArr#.
transitionSingleNoOffsets ::
  VariantInfo FastParser a ->
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
transitionSingleNoOffsets vi co fpc addr# end# kid# valOff# afterVal# s0 =
  case initObjectSlots# co s0 of
    (# s1, actionsArr#, readResult #) ->
      let !(W# reqMask#) = coRequiredMask co
          !slot# = findVariantSlotForKid# vi kid#
       in if isTrue# (slot# <# 0#)
            then runSmallAfterVal co fpc addr# end# actionsArr# readResult afterVal# 0## reqMask# s1
            else case indexSmallArray# actionsArr# slot# of
              (# SlotAction {saParser = fpP, saWrite = writeSlot} #) ->
                case runFastParser fpP fpc addr# valOff# end# s1 of
                  (# s2, (# (# #) | #) #) -> (# s2, (# (# #) | #) #)
                  (# s2, (# | (# afterSlotVal#, val #) #) #) ->
                    case writeSlot val s2 of
                      s3 ->
                        let !seen# = uncheckedShiftL# 1## slot#
                         in runSmallAfterVal co fpc addr# end# actionsArr# readResult afterSlotVal# seen# reqMask# s3
{-# INLINE transitionSingleNoOffsets #-}

-- | Parse a field whose key belongs to a single live variant directly without
-- pre-scanning the value with 'skipValue#'. Avoids O(N^2) re-scanning on deep
-- recursive 'TagInField' sum types regardless of constructor ordering.
trySingleUniqueNoOffsets ::
  CompiledObjectUnion FastParser a ->
  VariantInfo FastParser a ->
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  Int# ->
  Int# ->
  Word# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
trySingleUniqueNoOffsets cou vi co fpc addr# objOff# end# numKeys# kid# valOff# live# v# s0 =
  case initObjectSlots# co s0 of
    (# s1, actionsArr#, readResult #) ->
      let !(W# reqMask#) = coRequiredMask co
          !slot# = findVariantSlotForKid# vi kid#
       in case indexSmallArray# actionsArr# slot# of
            (# SlotAction {saParser = fpP, saWrite = writeSlot} #) ->
              case runFastParser fpP fpc addr# valOff# end# s1 of
                (# s2, (# (# #) | #) #) ->
                  let !live'# = and# live# (not# (uncheckedShiftL# 1## v#))
                   in if isTrue# (eqWord# live'# 0##)
                        then (# s2, (# (# #) | #) #)
                        else
                          let !afterSkip# = skipValue# addr# valOff# end#
                           in if isTrue# (afterSkip# <# 0#)
                                then (# s2, (# (# #) | #) #)
                                else afterValNoOffsets cou fpc addr# objOff# end# afterSkip# live'# s2
                (# s2, (# | (# afterSlotVal#, val #) #) #) ->
                  case writeSlot val s2 of
                    s3 ->
                      let !seenMask# = uncheckedShiftL# 1## slot#
                          !o2# = skipSpace# addr# afterSlotVal# end#
                          !earlierMask# = minusWord# (uncheckedShiftL# 1## v#) 1##
                          !(W# emptyReq#) = couEmptyReqMask cou
                          !earlierEmpty# = and# (and# live# earlierMask#) emptyReq#
                       in if isTrue# (o2# >=# end#)
                            then (# s3, (# (# #) | #) #)
                            else case byteAt# addr# o2# of
                              125## ->
                                if isTrue# (eqWord# earlierEmpty# 0##)
                                  && isTrue# (eqWord# (and# seenMask# reqMask#) reqMask#)
                                  then case readResult s3 of
                                    (# s4, res #) -> (# s4, (# | (# o2# +# 1#, res #) #) #)
                                  else
                                    if isTrue# (neWord# earlierEmpty# 0##)
                                      then finishUnionEmptyMasked cou earlierEmpty# (o2# +# 1#) s3
                                      else
                                        let !restLive# = and# live# (not# (uncheckedShiftL# 1## v#))
                                         in finishUnionEmptyMasked cou restLive# (o2# +# 1#) s3
                              44## ->
                                let !nextKeyOff# = skipSpace# addr# (o2# +# 1#) end#
                                    !vBit# = uncheckedShiftL# 1## v#
                                    !restLive# = and# live# (not# vBit#)
                                 in if isTrue# (v# ==# word2Int# (ctz# live#))
                                      then case runSmallLoopKV co fpc addr# end# actionsArr# readResult nextKeyOff# seenMask# reqMask# s3 of
                                        (# s4, (# (# #) | #) #) ->
                                          runSequentialMaskFromKey cou restLive# fpc addr# nextKeyOff# end# s4
                                        ok -> ok
                                      else
                                        if isTrue# (eqWord# earlierEmpty# 0##)
                                          && isTrue# (eqWord# (and# seenMask# reqMask#) reqMask#)
                                          then
                                            let !earlierLive# = and# live# earlierMask#
                                                !laterLive# = and# restLive# (not# earlierMask#)
                                             in finishUniqueTrailingKeys cou co actionsArr# readResult seenMask# reqMask# earlierLive# laterLive# fpc addr# end# nextKeyOff# s3
                                          else enterDeferred cou fpc addr# objOff# end# numKeys# kid# valOff# afterSlotVal# live# s3
                              _ -> (# s3, (# (# #) | #) #)

-- | Finish scanning trailing unknown keys after a unique-key variant already
-- satisfied all its required fields. When another known union key appears at
-- @o0#@, earlier live variants are tried starting directly at @o0#@ (since no
-- prior key belonged to them), and if they all fail, the already-parsed variant
-- finishes in-place from @o0#@ without re-parsing its earlier value.
finishUniqueTrailingKeys ::
  CompiledObjectUnion FastParser a ->
  CompiledObject FastParser a ->
  SmallArray# (SlotAction FastParser RealWorld) ->
  (State# RealWorld -> (# State# RealWorld, a #)) ->
  Word# ->
  Word# ->
  Word# ->
  Word# ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
finishUniqueTrailingKeys cou co actionsArr# readResult seenMask# reqMask# earlierLive# laterLive# fpc addr# end# o0# s0 =
  if isTrue# (o0# >=# end#) || isTrue# (neWord# (byteAt# addr# o0#) 34##)
    then (# s0, (# (# #) | #) #)
    else
      let !keyStart# = o0# +# 1#
       in case scanSimpleKey# addr# keyStart# end# of
            (# closeQ#, keyHash# #)
              | isTrue# (closeQ# >=# 0#) ->
                  let !kid# = lookupUnionKeyAddr# cou addr# keyStart# (closeQ# -# keyStart#) keyHash#
                   in checkTrailingKey (closeQ# +# 1#) kid# s0
              | isTrue# (closeQ# ==# (-2#)) ->
                  case parseText# fpc addr# keyStart# end# of
                    (# afterEsc#, txt #)
                      | isTrue# (afterEsc# <# 0#) -> (# s0, (# (# #) | #) #)
                      | otherwise ->
                          let !kid# = lookupUnionKeyBS# cou (encodeUtf8 txt)
                           in checkTrailingKey afterEsc# kid# s0
              | otherwise -> (# s0, (# (# #) | #) #)
  where
    checkTrailingKey afterKeyOff# kid# s =
      if isTrue# (kid# >=# 0#)
        then case runSequentialMaskFromKey cou earlierLive# fpc addr# o0# end# s of
          (# s1, (# (# #) | #) #) ->
            case runSmallLoopKV co fpc addr# end# actionsArr# readResult o0# seenMask# reqMask# s1 of
              (# s2, (# (# #) | #) #) ->
                runSequentialMaskFromKey cou laterLive# fpc addr# o0# end# s2
              ok -> ok
          ok -> ok
        else
          let !o1# = skipSpace# addr# afterKeyOff# end#
           in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
                then (# s, (# (# #) | #) #)
                else
                  let !valOff# = skipSpace# addr# (o1# +# 1#) end#
                      !afterVal# = skipValue# addr# valOff# end#
                   in if isTrue# (afterVal# <# 0#)
                        then (# s, (# (# #) | #) #)
                        else
                          let !o2# = skipSpace# addr# afterVal# end#
                           in if isTrue# (o2# >=# end#)
                                then (# s, (# (# #) | #) #)
                                else case byteAt# addr# o2# of
                                  44## -> finishUniqueTrailingKeys cou co actionsArr# readResult seenMask# reqMask# earlierLive# laterLive# fpc addr# end# (skipSpace# addr# (o2# +# 1#) end#) s
                                  125## ->
                                    case readResult s of
                                      (# s1, res #) -> (# s1, (# | (# o2# +# 1#, res #) #) #)
                                  _ -> (# s, (# (# #) | #) #)

-- | Allocate offsetsArr#, store the first known key, and enter Phase 2.
enterDeferred ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  Int# ->
  Int# ->
  Int# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
enterDeferred cou fpc addr# objOff# end# numKeys# kid# valOff# afterVal# live# s0 =
  case allocOffsetsArr# numKeys# s0 of
    (# s1, offsetsArr# #) ->
      case writeIntArray# offsetsArr# kid# valOff# s1 of
        s2 ->
          let !seenKeys# =
                if fitsInWordMask# numKeys#
                  then uncheckedShiftL# 1## kid#
                  else 0##
           in afterValDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# afterVal# live# seenKeys# s2

-- | Evaluate a ConstDispatchTable at valOff#.
-- Returns (# afterVal#, newLive# #) where afterVal# < 0# signals a JSON syntax error.
evalConstDispatch ::
  ConstDispatchTable ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Word# ->
  (# Int#, Word# #)
evalConstDispatch cdt fpc addr# valOff# end# live#
  | isTrue# (valOff# >=# end#) = (# -1#, 0## #)
  | isTrue# (eqWord# (byteAt# addr# valOff#) 34##) =
      let !valStart# = valOff# +# 1#
          !(W# nonConstMask#) = cdtNonConstMask cdt
       in case scanSimpleKey# addr# valStart# end# of
            (# closeQ#, valHash# #)
              | isTrue# (closeQ# >=# 0#) ->
                  let !matchedMask# = lookupConstAddr# cdt addr# valStart# (closeQ# -# valStart#) valHash#
                      !live'# = or# (and# live# nonConstMask#) (and# live# matchedMask#)
                   in (# closeQ# +# 1#, live'# #)
              | isTrue# (closeQ# ==# (-2#)) ->
                  case parseText# fpc addr# valStart# end# of
                    (# afterEsc#, txt #)
                      | isTrue# (afterEsc# <# 0#) -> (# -1#, 0## #)
                      | otherwise ->
                          let !matchedMask# = lookupConstBS# cdt (encodeUtf8 txt)
                              !live'# = or# (and# live# nonConstMask#) (and# live# matchedMask#)
                           in (# afterEsc#, live'# #)
              | otherwise -> (# -1#, 0## #)
  | otherwise =
      let !(W# nonConstMask#) = cdtNonConstMask cdt
          !live'# = and# live# nonConstMask#
       in if isTrue# (eqWord# live'# 0##)
            then (# -1#, 0## #)
            else
              let !afterVal# = skipValue# addr# valOff# end#
               in (# afterVal#, live'# #)
{-# INLINE evalConstDispatch #-}

-- | Phase 2: scanning remaining keys with offsetsArr# allocated.
loopDeferred ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  MutableByteArray# RealWorld ->
  Int# ->
  Word# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
loopDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# o# live# seenKeys# s
  | isTrue# (o# >=# end#) || isTrue# (neWord# (byteAt# addr# o#) 34##) =
      (# s, (# (# #) | #) #)
  | otherwise =
      let !keyStart# = o# +# 1#
       in case scanSimpleKey# addr# keyStart# end# of
            (# closeQ#, keyHash# #)
              | isTrue# (closeQ# >=# 0#) ->
                  let !kid# = lookupUnionKeyAddr# cou addr# keyStart# (closeQ# -# keyStart#) keyHash#
                   in afterKeyDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# (closeQ# +# 1#) kid# live# seenKeys# s
              | isTrue# (closeQ# ==# (-2#)) ->
                  case parseText# fpc addr# keyStart# end# of
                    (# afterEsc#, txt #)
                      | isTrue# (afterEsc# <# 0#) -> (# s, (# (# #) | #) #)
                      | otherwise ->
                          let !kid# = lookupUnionKeyBS# cou (encodeUtf8 txt)
                           in afterKeyDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# afterEsc# kid# live# seenKeys# s
              | otherwise -> (# s, (# (# #) | #) #)

afterKeyDeferred ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  MutableByteArray# RealWorld ->
  Int# ->
  Int# ->
  Word# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
afterKeyDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# afterKeyOff# kid# live# seenKeys# s =
  let !o1# = skipSpace# addr# afterKeyOff# end#
   in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
        then (# s, (# (# #) | #) #)
        else
          let !valOff# = skipSpace# addr# (o1# +# 1#) end#
           in if isTrue# (kid# <# 0#)
                then
                  let !afterVal# = skipValue# addr# valOff# end#
                   in if isTrue# (afterVal# <# 0#)
                        then (# s, (# (# #) | #) #)
                        else afterValDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# afterVal# live# seenKeys# s
                else case readIntArray# offsetsArr# kid# s of
                  (# s1, prevOff# #)
                    | isTrue# (prevOff# >=# 0#) ->
                        -- Duplicate known union key: fall back to exact sequential semantics.
                        runSequentialUnion cou fpc addr# objOff# end# s1
                    | otherwise ->
                        case writeIntArray# offsetsArr# kid# valOff# s1 of
                          s2 ->
                            let !seenKeys'# =
                                  if fitsInWordMask# numKeys#
                                    then or# seenKeys# (uncheckedShiftL# 1## kid#)
                                    else 0##
                                !ukm = indexUnionKey cou kid#
                             in case ukmConstTable ukm of
                                  Just cdt ->
                                    case evalConstDispatch cdt fpc addr# valOff# end# live# of
                                      (# afterVal#, live'# #)
                                        | isTrue# (afterVal# <# 0#) || isTrue# (eqWord# live'# 0##) ->
                                            (# s2, (# (# #) | #) #)
                                        | isSingleBit# live'# ->
                                            afterValCheckTransition cou fpc addr# objOff# end# numKeys# offsetsArr# afterVal# live'# seenKeys'# s2
                                        | otherwise ->
                                            afterValDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# afterVal# live'# seenKeys'# s2
                                  Nothing ->
                                    let !afterVal# = skipValue# addr# valOff# end#
                                     in if isTrue# (afterVal# <# 0#)
                                          then (# s2, (# (# #) | #) #)
                                          else afterValDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# afterVal# live# seenKeys'# s2

-- | When a constant-dispatch key mid-object narrows live# to a single variant
-- and more keys follow (','), replay already-seen keys into that variant and
-- switch directly to runSmallLoopKV so remaining values aren't scanned twice.
afterValCheckTransition ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  MutableByteArray# RealWorld ->
  Int# ->
  Word# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
afterValCheckTransition cou fpc addr# objOff# end# numKeys# offsetsArr# afterValOff# live# seenKeys# s =
  let !o2# = skipSpace# addr# afterValOff# end#
   in if isTrue# (o2# >=# end#)
        then (# s, (# (# #) | #) #)
        else case byteAt# addr# o2# of
          44## ->
            let !v# = word2Int# (ctz# live#)
                !vi = indexVariantInfo cou v#
                !co = viCompiled vi
             in if coNumFields co <= wordBitSize
                  then case replayIntoSmall vi co fpc addr# end# offsetsArr# s of
                    (# s1, (# (# #) | #) #) -> (# s1, (# (# #) | #) #)
                    (# s1, (# | (# actionsArr#, readResult, seen# #) #) #) ->
                      let !(W# reqMask#) = coRequiredMask co
                       in runSmallLoopKV co fpc addr# end# actionsArr# readResult (skipSpace# addr# (o2# +# 1#) end#) seen# reqMask# s1
                  else loopDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# (skipSpace# addr# (o2# +# 1#) end#) live# seenKeys# s
          125## -> finishDeferred cou fpc addr# end# numKeys# offsetsArr# live# seenKeys# (o2# +# 1#) s
          _ -> (# s, (# (# #) | #) #)

afterValDeferred ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  Int# ->
  MutableByteArray# RealWorld ->
  Int# ->
  Word# ->
  Word# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
afterValDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# afterValOff# live# seenKeys# s =
  let !o2# = skipSpace# addr# afterValOff# end#
   in if isTrue# (o2# >=# end#)
        then (# s, (# (# #) | #) #)
        else case byteAt# addr# o2# of
          44## -> loopDeferred cou fpc addr# objOff# end# numKeys# offsetsArr# (skipSpace# addr# (o2# +# 1#) end#) live# seenKeys# s
          125## -> finishDeferred cou fpc addr# end# numKeys# offsetsArr# live# seenKeys# (o2# +# 1#) s
          _ -> (# s, (# (# #) | #) #)

-- | Replay all currently recorded keys in offsetsArr# into a single variant's
-- small-object slots so it can continue parsing the rest of the object directly.
replayIntoSmall ::
  VariantInfo FastParser a ->
  CompiledObject FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  MutableByteArray# RealWorld ->
  State# RealWorld ->
  (# State# RealWorld, (# (# #) | (# SmallArray# (SlotAction FastParser RealWorld), State# RealWorld -> (# State# RealWorld, a #), Word# #) #) #)
replayIntoSmall vi co fpc addr# end# offsetsArr# s0 =
  case initObjectSlots# co s0 of
    (# s1, actionsArr#, readResult #) ->
      let !(I# nf#) = coNumFields co
          !s2k = viSlotToKid vi
       in go 0# nf# s2k actionsArr# readResult 0## s1
  where
    go slot# nf# s2k actionsArr# readResult seen# s
      | isTrue# (slot# >=# nf#) = (# s, (# | (# actionsArr#, readResult, seen# #) #) #)
      | otherwise =
          let !kid# = indexIntSmallArr# s2k slot#
           in case readIntArray# offsetsArr# kid# s of
                (# s1, valOff# #)
                  | isTrue# (valOff# <# 0#) ->
                      go (slot# +# 1#) nf# s2k actionsArr# readResult seen# s1
                  | otherwise ->
                      case indexSmallArray# actionsArr# slot# of
                        (# SlotAction {saParser = fpP, saWrite = writeSlot} #) ->
                          case runFastParser fpP fpc addr# valOff# end# s1 of
                            (# s2, (# (# #) | #) #) -> (# s2, (# (# #) | #) #)
                            (# s2, (# | (# afterVal#, val #) #) #) ->
                              let !oCheck# = skipSpace# addr# afterVal# end#
                               in if isTrue# (oCheck# >=# end#)
                                    || (isTrue# (neWord# (byteAt# addr# oCheck#) 44##) && isTrue# (neWord# (byteAt# addr# oCheck#) 125##))
                                    then (# s2, (# (# #) | #) #)
                                    else case writeSlot val s2 of
                                      s3 ->
                                        let !seen'# = or# seen# (uncheckedShiftL# 1## slot#)
                                         in go (slot# +# 1#) nf# s2k actionsArr# readResult seen'# s3

-- | At '}', iterate surviving variants in priority order (lowest bit first),
-- filter by required keys, and replay the first matching variant's fields.
finishDeferred ::
  CompiledObjectUnion FastParser a ->
  ForeignPtrContents ->
  Addr# ->
  Int# ->
  Int# ->
  MutableByteArray# RealWorld ->
  Word# ->
  Word# ->
  Int# ->
  State# RealWorld ->
  (# State# RealWorld, FastRes a #)
finishDeferred cou fpc addr# end# numKeys# offsetsArr# live0# seenKeys# endObjOff# s0 =
  tryVariants live0# s0
  where
    tryVariants live# s
      | isTrue# (eqWord# live# 0##) = (# s, (# (# #) | #) #)
      | otherwise =
          let !v# = word2Int# (ctz# live#)
              !nextLive# = and# live# (minusWord# live# 1##)
              !vi = indexVariantInfo cou v#
           in if fitsInWordMask# numKeys#
                then
                  let !(W# reqMask#) = viReqKeysMask vi
                   in if isTrue# (eqWord# (and# seenKeys# reqMask#) reqMask#)
                        then tryReplay vi nextLive# s
                        else tryVariants nextLive# s
                else case checkReqLarge vi offsetsArr# s of
                  (# s1, True #) -> tryReplay vi nextLive# s1
                  (# s1, False #) -> tryVariants nextLive# s1

    checkReqLarge vi marr# s =
      let !(I# nReq#) = viNumReqKeys vi
          !reqIds = viReqKeyIds vi
       in goReq 0# nReq# reqIds marr# s

    goReq i# nReq# reqIds marr# s
      | isTrue# (i# >=# nReq#) = (# s, True #)
      | otherwise =
          let !kid# = indexIntSmallArr# reqIds i#
           in case readIntArray# marr# kid# s of
                (# s1, off# #)
                  | isTrue# (off# <# 0#) -> (# s1, False #)
                  | otherwise -> goReq (i# +# 1#) nReq# reqIds marr# s1

    tryReplay vi nextLive# s =
      let !co = viCompiled vi
          !(I# nf#) = coNumFields co
          !s2k = viSlotToKid vi
       in case initObjectSlots# co s of
            (# s1, actionsArr#, readResult #) ->
              replaySlots 0# nf# s2k actionsArr# readResult nextLive# s1

    replaySlots slot# nf# s2k actionsArr# readResult nextLive# s
      | isTrue# (slot# >=# nf#) =
          case readResult s of
            (# s1, result #) -> (# s1, (# | (# endObjOff#, result #) #) #)
      | otherwise =
          let !kid# = indexIntSmallArr# s2k slot#
           in case readIntArray# offsetsArr# kid# s of
                (# s1, valOff# #)
                  | isTrue# (valOff# <# 0#) ->
                      replaySlots (slot# +# 1#) nf# s2k actionsArr# readResult nextLive# s1
                  | otherwise ->
                      case indexSmallArray# actionsArr# slot# of
                        (# SlotAction {saParser = fpP, saWrite = writeSlot} #) ->
                          case runFastParser fpP fpc addr# valOff# end# s1 of
                            (# s2, (# (# #) | #) #) -> tryVariants nextLive# s2
                            (# s2, (# | (# afterVal#, val #) #) #) ->
                              let !oCheck# = skipSpace# addr# afterVal# end#
                               in if isTrue# (oCheck# >=# end#)
                                    || (isTrue# (neWord# (byteAt# addr# oCheck#) 44##) && isTrue# (neWord# (byteAt# addr# oCheck#) 125##))
                                    then tryVariants nextLive# s2
                                    else case writeSlot val s2 of
                                      s3 -> replaySlots (slot# +# 1#) nf# s2k actionsArr# readResult nextLive# s3

-- | Parse a 'ByteString' using an abstract Jordan 'JSONParser'.
parseFastWith ::
  (forall parser. JSONParser parser => parser a) ->
  BS.ByteString ->
  Either String a
parseFastWith p (PS (ForeignPtr addr# fpc) (I# startOff#) (I# len#)) =
  let !run = runFastParser p
   in unsafeDupablePerformIO $ IO $ \s0 ->
        let !end# = startOff# +# len#
            !o0# = skipSpace# addr# startOff# end#
         in case run fpc addr# o0# end# s0 of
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
