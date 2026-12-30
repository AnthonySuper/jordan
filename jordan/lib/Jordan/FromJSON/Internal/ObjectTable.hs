{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Applicative object-parser compiler for flat O(1) key dispatch.
--
-- Instead of building a lazy O(N!) permutation tree that backtracks on every
-- key, we inspect the static 'ObjectPlan' once and compile it into a flat
-- field table + open-addressed hash table (for >8 fields) + slot constructor.
module Jordan.FromJSON.Internal.ObjectTable
  ( FieldSpec (..),
    ObjectPlan (..),
    CompiledObject (..),
    SmallArr (..),
    planField,
    planFieldDefault,
    compileObjectPlan,
    lookupFieldAddr#,
    lookupFieldBS#,
    indexFieldSpec,
    newSlotArray#,
  )
where

import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import GHC.Exts
import GHC.ST (ST (..), runST)
import Jordan.FromJSON.Internal.ByteScan (bytesEqualAddrBS#, hashBS)

-- | Boxed wrapper around 'SmallArray#'.
data SmallArr a = SmallArr (SmallArray# a)

-- | Metadata and parser for a single expected object field.
data FieldSpec p
  = forall a.
    FieldSpec
      { fieldName :: !T.Text,
        fieldNameUtf8 :: !BS.ByteString,
        fieldHash :: !Word,
        fieldSlot :: !Int,
        fieldDefault :: !(Maybe a),
        fieldParser :: !(p a)
      }

type role ObjectPlan nominal representational

-- | Applicative builder that collects expected fields and constructs a
-- slot-indexed record builder.
newtype ObjectPlan p a = ObjectPlan
  { runObjectPlan :: Int -> (Int, [FieldSpec p] -> [FieldSpec p], SmallArray# Any -> a)
  }

instance Functor (ObjectPlan p) where
  fmap f (ObjectPlan g) = ObjectPlan $ \n ->
    case g n of
      (n', fs, build) -> (n', fs, \arr -> f (build arr))
  {-# INLINE fmap #-}

instance Applicative (ObjectPlan p) where
  pure x = ObjectPlan $ \n -> (n, id, \_ -> x)
  {-# INLINE pure #-}
  ObjectPlan gf <*> ObjectPlan ga = ObjectPlan $ \n ->
    let !(n1, fs1, buildF) = gf n
        !(n2, fs2, buildA) = ga n1
     in (n2, fs1 . fs2, \arr -> buildF arr (buildA arr))
  {-# INLINE (<*>) #-}

planField :: T.Text -> p a -> ObjectPlan p a
planField !name !parser = ObjectPlan $ \slot ->
  let !utf8 = encodeUtf8 name
      !h = hashBS utf8
      !spec = FieldSpec name utf8 h slot Nothing parser
      !(I# slot#) = slot
      build arr = case indexSmallArray# arr slot# of
        (# x #) -> unsafeCoerce# x
   in (slot + 1, (spec :), build)
{-# INLINE planField #-}

planFieldDefault :: T.Text -> p a -> a -> ObjectPlan p a
planFieldDefault !name !parser def = ObjectPlan $ \slot ->
  let !utf8 = encodeUtf8 name
      !h = hashBS utf8
      !spec = FieldSpec name utf8 h slot (Just def) parser
      !(I# slot#) = slot
      build arr = case indexSmallArray# arr slot# of
        (# x #) -> unsafeCoerce# x
   in (slot + 1, (spec :), build)
{-# INLINE planFieldDefault #-}

-- | Compiled object parser ready for flat key-dispatch execution.
data CompiledObject p a = CompiledObject
  { coNumFields :: !Int,
    -- | Bitmask of required fields for slots 0..63.
    coRequiredMask :: !Word,
    -- | All required slot indices (used when coNumFields > 64 or for error reporting).
    coRequiredSlots :: ![Int],
    -- | Dense array of FieldSpecs indexed by slot (0 .. coNumFields - 1).
    coFields :: !(SmallArr (FieldSpec p)),
    -- | Open-addressed hash table of slot indices (-1 = empty), used when coNumFields > 8.
    coTable :: !(SmallArr Int),
    -- | tableSize - 1 (power of 2 minus 1), or 0 when linear scan is used.
    coTableMask :: !Int,
    -- | Build the final Haskell value from the populated slot array.
    coBuild :: !(SmallArray# Any -> a)
  }

nextPow2 :: Int -> Int
nextPow2 n = go 1
  where
    go p
      | p >= n = p
      | otherwise = go (p `shiftL` 1)

compileObjectPlan :: ObjectPlan p a -> CompiledObject p a
compileObjectPlan (ObjectPlan plan) =
  let !(numFields, dl, build) = plan 0
      !fieldList = dl []
      !fieldsArr = listToSmallArr numFields fieldList
      !reqMask = foldl' addReqBit 0 fieldList
      !reqSlots = [fieldSlot f | f@(FieldSpec {fieldDefault = Nothing}) <- fieldList]
      !(tblArr, tblMask) =
        if numFields > 8
          then buildHashTable numFields fieldList
          else (emptyIntArr, 0)
   in CompiledObject
        { coNumFields = numFields,
          coRequiredMask = reqMask,
          coRequiredSlots = reqSlots,
          coFields = fieldsArr,
          coTable = tblArr,
          coTableMask = tblMask,
          coBuild = build
        }
  where
    addReqBit :: Word -> FieldSpec p -> Word
    addReqBit m (FieldSpec {fieldSlot = s, fieldDefault = Nothing})
      | s < 64 = m .|. (1 `shiftL` s)
      | otherwise = m
    addReqBit m _ = m

emptyIntArr :: SmallArr Int
emptyIntArr = runST $ ST $ \s0 ->
  case newSmallArray# 0# (-1 :: Int) s0 of
    (# s1, marr# #) ->
      case unsafeFreezeSmallArray# marr# s1 of
        (# s2, arr# #) -> (# s2, SmallArr arr# #)

listToSmallArr :: Int -> [a] -> SmallArr a
listToSmallArr (I# n#) xs = runST $ ST $ \s0 ->
  case newSmallArray# n# (error "ObjectTable: uninitialized field") s0 of
    (# s1, marr# #) ->
      let go _ [] s = s
          go i# (y : ys) s =
            case writeSmallArray# marr# i# y s of
              s' -> go (i# +# 1#) ys s'
          s2 = go 0# xs s1
       in case unsafeFreezeSmallArray# marr# s2 of
            (# s3, arr# #) -> (# s3, SmallArr arr# #)

buildHashTable :: Int -> [FieldSpec p] -> (SmallArr Int, Int)
buildHashTable numFields specs =
  let !sz@(I# sz#) = nextPow2 (numFields * 2)
      !mask = sz - 1
      !arr = runST $ ST $ \s0 ->
        case newSmallArray# sz# (-1 :: Int) s0 of
          (# s1, marr# #) ->
            let insertAll [] s = s
                insertAll (f : fs) s =
                  let !startIdx = fromIntegral (fieldHash f) .&. mask
                      !s' = insertOne startIdx (fieldSlot f) s
                   in insertAll fs s'
                insertOne !idx !slot s =
                  let !(I# idx#) = idx
                   in case readSmallArray# marr# idx# s of
                        (# s', cur #) ->
                          if cur < 0
                            then writeSmallArray# marr# idx# slot s'
                            else insertOne ((idx + 1) .&. mask) slot s'
                s2 = insertAll specs s1
             in case unsafeFreezeSmallArray# marr# s2 of
                  (# s3, arr# #) -> (# s3, SmallArr arr# #)
   in (arr, mask)

indexFieldSpec :: SmallArr (FieldSpec p) -> Int# -> FieldSpec p
indexFieldSpec (SmallArr arr#) i# =
  case indexSmallArray# arr# i# of
    (# f #) -> f
{-# INLINE indexFieldSpec #-}

-- | Look up a key directly from raw bytes in Addr# using its precomputed FNV-1a hash.
-- Returns slot index (>= 0), or -1# if not found.
lookupFieldAddr# :: CompiledObject p a -> Addr# -> Int# -> Int# -> Word# -> Int#
lookupFieldAddr# co addr# keyOff# keyLen# keyHash# =
  let !(I# n#) = coNumFields co
      !(SmallArr fields#) = coFields co
   in if isTrue# (n# <=# 8#)
        then linearScan 0# n# fields#
        else hashScan fields#
  where
    linearScan i# n# fields#
      | isTrue# (i# >=# n#) = -1#
      | otherwise =
          case indexSmallArray# fields# i# of
            (# FieldSpec {fieldNameUtf8 = bs, fieldHash = W# fh#} #) ->
              if isTrue# (eqWord# keyHash# fh#)
                && bytesEqualAddrBS# addr# keyOff# keyLen# bs
                then i#
                else linearScan (i# +# 1#) n# fields#

    hashScan fields# =
      let !(SmallArr tbl#) = coTable co
          !(I# mask#) = coTableMask co
          !startIdx# = word2Int# (and# keyHash# (int2Word# mask#))
       in probe startIdx# mask# tbl# fields#

    probe idx# mask# tbl# fields# =
      case indexSmallArray# tbl# idx# of
        (# I# slot# #) ->
          if isTrue# (slot# <# 0#)
            then -1#
            else case indexSmallArray# fields# slot# of
              (# FieldSpec {fieldNameUtf8 = bs, fieldHash = W# fh#} #) ->
                if isTrue# (eqWord# keyHash# fh#)
                  && bytesEqualAddrBS# addr# keyOff# keyLen# bs
                  then slot#
                  else probe (word2Int# (and# (int2Word# (idx# +# 1#)) (int2Word# mask#))) mask# tbl# fields#
{-# INLINE lookupFieldAddr# #-}

-- | Look up a key from an unescaped UTF-8 ByteString.
-- Returns slot index (>= 0), or -1# if not found.
lookupFieldBS# :: CompiledObject p a -> BS.ByteString -> Int#
lookupFieldBS# co !bs =
  let !(W# h#) = hashBS bs
      !(I# n#) = coNumFields co
      !(SmallArr fields#) = coFields co
   in if isTrue# (n# <=# 8#)
        then linearScan 0# n# fields# h#
        else hashScan fields# h#
  where
    linearScan i# n# fields# h#
      | isTrue# (i# >=# n#) = -1#
      | otherwise =
          case indexSmallArray# fields# i# of
            (# FieldSpec {fieldNameUtf8 = fbs, fieldHash = W# fh#} #) ->
              if isTrue# (eqWord# h# fh#) && bs == fbs
                then i#
                else linearScan (i# +# 1#) n# fields# h#

    hashScan fields# h# =
      let !(SmallArr tbl#) = coTable co
          !(I# mask#) = coTableMask co
          !startIdx# = word2Int# (and# h# (int2Word# mask#))
       in probe startIdx# mask# tbl# fields# h#

    probe idx# mask# tbl# fields# h# =
      case indexSmallArray# tbl# idx# of
        (# I# slot# #) ->
          if isTrue# (slot# <# 0#)
            then -1#
            else case indexSmallArray# fields# slot# of
              (# FieldSpec {fieldNameUtf8 = fbs, fieldHash = W# fh#} #) ->
                if isTrue# (eqWord# h# fh#) && bs == fbs
                  then slot#
                  else probe (word2Int# (and# (int2Word# (idx# +# 1#)) (int2Word# mask#))) mask# tbl# fields# h#
{-# INLINE lookupFieldBS# #-}

-- | Allocate and pre-populate a mutable slot array with field defaults.
newSlotArray# ::
  CompiledObject p a ->
  State# s ->
  (# State# s, SmallMutableArray# s Any #)
newSlotArray# co s0 =
  let !(I# n#) = coNumFields co
      !(SmallArr fields#) = coFields co
   in case newSmallArray# n# (unsafeCoerce# ()) s0 of
        (# s1, marr# #) -> fillDefaults 0# n# fields# marr# s1
  where
    fillDefaults i# n# fields# marr# s
      | isTrue# (i# >=# n#) = (# s, marr# #)
      | otherwise =
          case indexSmallArray# fields# i# of
            (# FieldSpec {fieldDefault = Just def} #) ->
              case writeSmallArray# marr# i# (unsafeCoerce# def) s of
                s' -> fillDefaults (i# +# 1#) n# fields# marr# s'
            (# FieldSpec {fieldDefault = Nothing} #) ->
              fillDefaults (i# +# 1#) n# fields# marr# s
{-# INLINE newSlotArray# #-}
