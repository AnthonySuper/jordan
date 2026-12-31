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
-- field table + open-addressed hash table (for >8 fields) + typed slot runners.
module Jordan.FromJSON.Internal.ObjectTable
  ( FieldMeta (..),
    SlotAction (..),
    PartialTree (..),
    PartialObj (..),
    ObjectPlan (..),
    CompiledObject (..),
    SmallArr (..),
    SomeFieldParser (..),
    planField,
    planFieldDefault,
    compileObjectPlan,
    mapCompiledObject,
    collectPartialFields,
    lookupFieldAddr#,
    lookupFieldBS#,
    indexFieldMeta,
    initObjectSlots#,
    evalPartial,
    listToSmallArr,
    emptyIntArr,
    nextPow2,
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

-- | Static metadata for a single expected object field.
data FieldMeta = FieldMeta
  { fmName :: !T.Text,
    fmNameUtf8 :: !BS.ByteString,
    fmHash :: !Word,
    fmSlot :: !Int,
    fmIsRequired :: !Bool
  }

-- | Type-safe per-parse slot runner: parses a field value and writes it into
-- its typed 'MutVar#'. No 'unsafeCoerce#' required.
data SlotAction p s
  = forall a.
    SlotAction
      { saName :: !T.Text,
        saParser :: p a,
        saWrite :: a -> State# s -> State# s
      }

-- | Pure typed partial object tree (GADT indexed by raw tuple of field values).
data PartialTree p b where
  PTUnit :: PartialTree p ()
  PTLeaf :: !Int -> !(Maybe b) -> p b -> PartialTree p b
  PTPair :: !Int -> PartialTree p l -> PartialTree p r -> PartialTree p (l, r)

evalPartialTree :: PartialTree p b -> b
evalPartialTree PTUnit = ()
evalPartialTree (PTLeaf _ (Just v) _) = v
evalPartialTree (PTLeaf _ Nothing _) = error "ObjectTable: missing required field"
evalPartialTree (PTPair _ l r) = (evalPartialTree l, evalPartialTree r)

-- | Coyoneda-wrapped partial object tree so @a@ has representational role
-- (required by 'JSONObjectParser's 'Coercible' superclass).
data PartialObj p a = forall b. PartialObj (b -> a) (PartialTree p b)

type role PartialObj nominal representational

evalPartial :: PartialObj p a -> a
evalPartial (PartialObj f t) = f (evalPartialTree t)

data SomeFieldParser p = forall b. SomeFieldParser (p b)

collectPartialTree :: PartialTree p b -> [(Int, SomeFieldParser p)] -> [(Int, SomeFieldParser p)]
collectPartialTree PTUnit acc = acc
collectPartialTree (PTLeaf slot _ p) acc = (slot, SomeFieldParser p) : acc
collectPartialTree (PTPair _ l r) acc = collectPartialTree l (collectPartialTree r acc)

collectPartialFields :: PartialObj p a -> [(Int, SomeFieldParser p)]
collectPartialFields (PartialObj _ t) = collectPartialTree t []

newtype SlotInit p a = SlotInit
  { runSlotInit ::
      forall s.
      SmallMutableArray# s (SlotAction p s) ->
      State# s ->
      (# State# s, State# s -> (# State# s, a #) #)
  }

type role SlotInit nominal representational

type role ObjectPlan nominal representational

-- | Applicative builder that collects expected fields and constructs both
-- a typed per-parse 'MutVar#' initializer and a pure 'PartialObj' tree.
newtype ObjectPlan p a = ObjectPlan
  { runObjectPlan ::
      Int ->
      ( Int,
        [FieldMeta] -> [FieldMeta],
        PartialObj p a,
        SlotInit p a
      )
  }

instance Functor (ObjectPlan p) where
  fmap f (ObjectPlan g) = ObjectPlan $ \n ->
    case g n of
      (n', fs, PartialObj h t, SlotInit initFn) ->
        ( n',
          fs,
          PartialObj (f . h) t,
          SlotInit $ \marr# s0 ->
            case initFn marr# s0 of
              (# s1, readA #) ->
                (# s1, \st -> case readA st of (# st', a #) -> (# st', f a #) #)
        )
  {-# INLINE fmap #-}

instance Applicative (ObjectPlan p) where
  pure x = ObjectPlan $ \n ->
    (n, id, PartialObj (const x) PTUnit, SlotInit (\_ s -> (# s, \st -> (# st, x #) #)))
  {-# INLINE pure #-}
  ObjectPlan gf <*> ObjectPlan ga = ObjectPlan $ \n ->
    case gf n of
      (n1, fs1, PartialObj hF tF, SlotInit initF) ->
        case ga n1 of
          (n2, fs2, PartialObj hA tA, SlotInit initA) ->
            ( n2,
              fs1 . fs2,
              PartialObj (\(l, r) -> hF l (hA r)) (PTPair n1 tF tA),
              SlotInit $ \marr# s0 ->
                case initF marr# s0 of
                  (# s1, readF #) ->
                    case initA marr# s1 of
                      (# s2, readA #) ->
                        let readBoth st0 =
                              case readF st0 of
                                (# st1, f #) ->
                                  case readA st1 of
                                    (# st2, a #) -> (# st2, f a #)
                         in (# s2, readBoth #)
            )
  {-# INLINE (<*>) #-}

planField :: T.Text -> p a -> ObjectPlan p a
planField !name parser = ObjectPlan $ \slot ->
  let !utf8 = encodeUtf8 name
      !h = hashBS utf8
      !meta = FieldMeta name utf8 h slot True
      !(I# slot#) = slot
   in ( slot + 1,
        (meta :),
        PartialObj id (PTLeaf slot Nothing parser),
        SlotInit $ \marr# s0 ->
          case newMutVar# (error "ObjectTable: uninitialized field") s0 of
            (# s1, var# #) ->
              let !action = SlotAction name parser (\val st -> writeMutVar# var# val st)
                  readVal st = readMutVar# var# st
               in case writeSmallArray# marr# slot# action s1 of
                    s2 -> (# s2, readVal #)
      )
{-# INLINE planField #-}

planFieldDefault :: T.Text -> p a -> a -> ObjectPlan p a
planFieldDefault !name parser def = ObjectPlan $ \slot ->
  let !utf8 = encodeUtf8 name
      !h = hashBS utf8
      !meta = FieldMeta name utf8 h slot False
      !(I# slot#) = slot
   in ( slot + 1,
        (meta :),
        PartialObj id (PTLeaf slot (Just def) parser),
        SlotInit $ \marr# s0 ->
          case newMutVar# def s0 of
            (# s1, var# #) ->
              let !action = SlotAction name parser (\val st -> writeMutVar# var# val st)
                  readVal st = readMutVar# var# st
               in case writeSmallArray# marr# slot# action s1 of
                    s2 -> (# s2, readVal #)
      )
{-# INLINE planFieldDefault #-}

-- | Compiled object parser ready for flat key-dispatch execution.
data CompiledObject p a = CompiledObject
  { coNumFields :: !Int,
    -- | Bitmask of required fields for slots 0..63.
    coRequiredMask :: !Word,
    -- | All required slot indices (used when coNumFields > 64 or for error reporting).
    coRequiredSlots :: ![Int],
    -- | Dense array of FieldMeta indexed by slot (0 .. coNumFields - 1).
    coFields :: !(SmallArr FieldMeta),
    -- | Open-addressed hash table of slot indices (-1 = empty), used when coNumFields > 8.
    coTable :: !(SmallArr Int),
    -- | tableSize - 1 (power of 2 minus 1), or 0 when linear scan is used.
    coTableMask :: !Int,
    -- | Pure partial object tree (for Attoparsec and empty-object evaluation).
    coPartial :: PartialObj p a,
    -- | Per-parse initializer that populates a 'SmallMutableArray#' of typed 'SlotAction's.
    coInit ::
      forall s.
      SmallMutableArray# s (SlotAction p s) ->
      State# s ->
      (# State# s, State# s -> (# State# s, a #) #)
  }

type role CompiledObject nominal representational

mapCompiledObject :: (a -> b) -> CompiledObject p a -> CompiledObject p b
mapCompiledObject f co =
  co
    { coPartial = case coPartial co of
        PartialObj h t -> PartialObj (f . h) t,
      coInit = \marr# s0 ->
        case coInit co marr# s0 of
          (# s1, readA #) ->
            (# s1, \st -> case readA st of (# st', a #) -> (# st', f a #) #)
    }
{-# INLINE mapCompiledObject #-}

nextPow2 :: Int -> Int
nextPow2 n = go 1
  where
    go p
      | p >= n = p
      | otherwise = go (p `shiftL` 1)

compileObjectPlan :: ObjectPlan p a -> CompiledObject p a
compileObjectPlan (ObjectPlan plan) =
  case plan 0 of
    (numFields, dl, partial, SlotInit initFn) ->
      let !fieldList = dl []
          !fieldsArr = listToSmallArr numFields fieldList
          !reqMask = foldl' addReqBit 0 fieldList
          !reqSlots = [fmSlot f | f <- fieldList, fmIsRequired f]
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
              coPartial = partial,
              coInit = initFn
            }
  where
    addReqBit :: Word -> FieldMeta -> Word
    addReqBit m (FieldMeta {fmSlot = s, fmIsRequired = True})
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

buildHashTable :: Int -> [FieldMeta] -> (SmallArr Int, Int)
buildHashTable numFields specs =
  let !sz@(I# sz#) = nextPow2 (numFields * 2)
      !mask = sz - 1
      !arr = runST $ ST $ \s0 ->
        case newSmallArray# sz# (-1 :: Int) s0 of
          (# s1, marr# #) ->
            let insertAll [] s = s
                insertAll (f : fs) s =
                  let !startIdx = fromIntegral (fmHash f) .&. mask
                      !s' = insertOne startIdx (fmSlot f) s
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

indexFieldMeta :: SmallArr FieldMeta -> Int# -> FieldMeta
indexFieldMeta (SmallArr arr#) i# =
  case indexSmallArray# arr# i# of
    (# f #) -> f
{-# INLINE indexFieldMeta #-}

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
            (# FieldMeta {fmNameUtf8 = bs, fmHash = W# fh#} #) ->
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
              (# FieldMeta {fmNameUtf8 = bs, fmHash = W# fh#} #) ->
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
            (# FieldMeta {fmNameUtf8 = fbs, fmHash = W# fh#} #) ->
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
              (# FieldMeta {fmNameUtf8 = fbs, fmHash = W# fh#} #) ->
                if isTrue# (eqWord# h# fh#) && bs == fbs
                  then slot#
                  else probe (word2Int# (and# (int2Word# (idx# +# 1#)) (int2Word# mask#))) mask# tbl# fields# h#
{-# INLINE lookupFieldBS# #-}

-- | Allocate and initialize per-parse typed slot runners and finalizer.
initObjectSlots# ::
  CompiledObject p a ->
  State# s ->
  (# State# s, SmallArray# (SlotAction p s), State# s -> (# State# s, a #) #)
initObjectSlots# co s0 =
  let !(I# n#) = coNumFields co
   in case newSmallArray# n# (error "ObjectTable: uninitialized slot action") s0 of
        (# s1, marr# #) ->
          case coInit co marr# s1 of
            (# s2, readResult #) ->
              case unsafeFreezeSmallArray# marr# s2 of
                (# s3, arr# #) -> (# s3, arr#, readResult #)
{-# INLINE initObjectSlots# #-}
