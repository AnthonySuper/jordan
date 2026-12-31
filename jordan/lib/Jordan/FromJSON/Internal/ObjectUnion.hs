{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Compiler for unions of object parsers combined with @('<>')@.
--
-- Merges up to 64 'CompiledObject' variants into a single unified key table,
-- with O(1) constant-value dispatch tables for any key where variants use
-- 'parseTextConstant' (e.g., @"type"@ or @"tag"@ discriminators).
module Jordan.FromJSON.Internal.ObjectUnion
  ( TextConstInfo (..),
    ConstEntry (..),
    ConstDispatchTable (..),
    UnionKeyMeta (..),
    VariantInfo (..),
    CompiledObjectUnion (..),
    compileObjectUnion,
    wordBitSize,
    lookupUnionKeyAddr#,
    lookupUnionKeyBS#,
    lookupConstAddr#,
    lookupConstBS#,
    indexUnionKey,
    indexVariantInfo,
    indexIntSmallArr#,
  )
where

import Data.Bits (complement, finiteBitSize, shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import GHC.Exts
import GHC.ST (ST (..), runST)
import Jordan.FromJSON.Internal.ByteScan (bytesEqualAddrBS#, hashBS)
import Jordan.FromJSON.Internal.ObjectTable

data TextConstInfo = TextConstInfo
  { tciUtf8 :: !BS.ByteString,
    tciHash :: !Word
  }

data ConstEntry = ConstEntry
  { ceUtf8 :: !BS.ByteString,
    ceHash :: !Word,
    ceMatchMask :: !Word
  }

data ConstDispatchTable = ConstDispatchTable
  { -- | Bitmask of variants in the union that do NOT have a parseTextConstant on this key.
    cdtNonConstMask :: !Word,
    cdtNumEntries :: !Int,
    cdtEntries :: !(SmallArr ConstEntry),
    cdtTable :: !(SmallArr Int),
    cdtTableMask :: !Int
  }

data UnionKeyMeta = UnionKeyMeta
  { ukmNameUtf8 :: !BS.ByteString,
    ukmHash :: !Word,
    ukmKid :: !Int,
    ukmPresentMask :: !Word,
    ukmConstTable :: !(Maybe ConstDispatchTable)
  }

data VariantInfo p a = VariantInfo
  { viCompiled :: !(CompiledObject p a),
    -- | Required unified key bitmask (valid when couNumKeys <= 64).
    viReqKeysMask :: !Word,
    -- | Required unified key IDs (used when couNumKeys > 64).
    viReqKeyIds :: !(SmallArr Int),
    viNumReqKeys :: !Int,
    -- | Maps variant's own slot index (0 .. coNumFields - 1) to unified key ID.
    viSlotToKid :: !(SmallArr Int)
  }

type role VariantInfo nominal representational

data CompiledObjectUnion p a = CompiledObjectUnion
  { couNumVariants :: !Int,
    couAllMask :: !Word,
    couNumKeys :: !Int,
    couKeys :: !(SmallArr UnionKeyMeta),
    couKeyTable :: !(SmallArr Int),
    couKeyTableMask :: !Int,
    couVariants :: !(SmallArr (VariantInfo p a)),
    couEmptyWinner :: Maybe a,
    couEmptyReqMask :: !Word,
    couHasDupOwnFields :: !Bool
  }

type role CompiledObjectUnion nominal representational

-- | Native 'Word' bit width (64 on 64-bit, 32 on 32-bit).
wordBitSize :: Int
wordBitSize = finiteBitSize (0 :: Word)
{-# INLINE wordBitSize #-}

-- | Compile 2..wordBitSize object parser alternatives into a single-pass union matcher.
compileObjectUnion ::
  forall p a.
  (forall b. p b -> Maybe TextConstInfo) ->
  [CompiledObject p a] ->
  CompiledObjectUnion p a
compileObjectUnion extractConst variants =
  let !numV = length variants
      !allMask = if numV >= wordBitSize then complement 0 else (1 `shiftL` numV) - 1
      !indexedVariants = zip [0 :: Int ..] variants
      -- Collect all distinct field names in order of first appearance.
      (!keyToId, !revKeys, !hasDupOwn) = foldl' collectVariant (Map.empty, [], False) variants
      !numKeys = Map.size keyToId
      !orderedKeys = reverse revKeys

      -- For each unified key ID, collect (variantIdx, TextConstInfo) for constant-tagged fields,
      -- and the bitmask of variants that declare this key.
      !constMap = foldl' (collectConsts keyToId) IM.empty indexedVariants
      !presentMap = foldl' (collectPresent keyToId) IM.empty indexedVariants

      -- Build UnionKeyMeta array.
      !keyMetas =
        [ let !ct = case IM.lookup kid constMap of
                Nothing -> Nothing
                Just pairs -> Just (buildConstTable allMask pairs)
              !pm = IM.findWithDefault 0 kid presentMap
           in UnionKeyMeta utf8 h kid pm ct
          | (kid, utf8, h) <- orderedKeys
        ]
      !keysArr = listToSmallArr numKeys keyMetas
      !(keyTbl, keyTblMask) =
        if numKeys > 8
          then buildKeyHashTable numKeys keyMetas
          else (emptyIntArr, 0)

      -- Build per-variant metadata.
      !variantInfos = map (buildVariantInfo keyToId) variants
      !variantsArr = listToSmallArr numV variantInfos

      -- First variant that accepts {}.
      !emptyWinner = findEmptyWinner variants
      !emptyReqMask =
        foldl'
          (\m (vIdx, co) -> if null (coRequiredSlots co) then m .|. (1 `shiftL` vIdx) else m)
          0
          indexedVariants
   in CompiledObjectUnion
        { couNumVariants = numV,
          couAllMask = allMask,
          couNumKeys = numKeys,
          couKeys = keysArr,
          couKeyTable = keyTbl,
          couKeyTableMask = keyTblMask,
          couVariants = variantsArr,
          couEmptyWinner = emptyWinner,
          couEmptyReqMask = emptyReqMask,
          couHasDupOwnFields = hasDupOwn
        }
  where
    collectVariant (!kmap, !acc, !dupOwn) co =
      let !nf = coNumFields co
          !flds = coFields co
          go !i !km !a !ownSet !d
            | i >= nf = (km, a, d)
            | otherwise =
                let !(I# i#) = i
                    !fm = indexFieldMeta flds i#
                    !utf8 = fmNameUtf8 fm
                    !h = fmHash fm
                    !d' = d || Map.member utf8 ownSet
                    !ownSet' = Map.insert utf8 () ownSet
                 in case Map.lookup utf8 km of
                      Just _ -> go (i + 1) km a ownSet' d'
                      Nothing ->
                        let !kid = Map.size km
                         in go (i + 1) (Map.insert utf8 kid km) ((kid, utf8, h) : a) ownSet' d'
       in go 0 kmap acc Map.empty dupOwn

    collectPresent !kmap !acc (vIdx, co) =
      let !flds = coFields co
          !nf = coNumFields co
          !vBit = (1 :: Word) `shiftL` vIdx
          go !i !m
            | i >= nf = m
            | otherwise =
                let !(I# i#) = i
                    !fm = indexFieldMeta flds i#
                 in case Map.lookup (fmNameUtf8 fm) kmap of
                      Nothing -> go (i + 1) m
                      Just !kid -> go (i + 1) (IM.insertWith (.|.) kid vBit m)
       in go 0 acc

    collectConsts !kmap !acc (vIdx, co) =
      let !nf = coNumFields co
          !flds = coFields co
          !slotParsers = IM.fromList (collectPartialFields (coPartial co))
          go !i !m
            | i >= nf = m
            | otherwise =
                let !(I# i#) = i
                    !fm = indexFieldMeta flds i#
                    !utf8 = fmNameUtf8 fm
                 in case Map.lookup utf8 kmap of
                      Nothing -> go (i + 1) m
                      Just !kid ->
                        case IM.lookup i slotParsers of
                          Just (SomeFieldParser p) ->
                            case extractConst p of
                              Just !tci ->
                                go (i + 1) (IM.insertWith (++) kid [(vIdx, tci)] m)
                              Nothing -> go (i + 1) m
                          Nothing -> go (i + 1) m
       in go 0 acc

    buildVariantInfo !kmap co =
      let !nf = coNumFields co
          !flds = coFields co
          !slotKids =
            [ let !(I# i#) = i
                  !fm = indexFieldMeta flds i#
               in Map.findWithDefault (-1) (fmNameUtf8 fm) kmap
              | i <- [0 .. nf - 1]
            ]
          !reqKids =
            [ let !(I# i#) = i
                  !fm = indexFieldMeta flds i#
               in Map.findWithDefault (-1) (fmNameUtf8 fm) kmap
              | i <- coRequiredSlots co
            ]
          !reqMask =
            foldl'
              (\m kid -> if kid >= 0 && kid < wordBitSize then m .|. (1 `shiftL` kid) else m)
              0
              reqKids
       in VariantInfo
            { viCompiled = co,
              viReqKeysMask = reqMask,
              viReqKeyIds = listToSmallArr (length reqKids) reqKids,
              viNumReqKeys = length reqKids,
              viSlotToKid = listToSmallArr nf slotKids
            }

    findEmptyWinner [] = Nothing
    findEmptyWinner (co : rest)
      | null (coRequiredSlots co) = Just (evalPartial (coPartial co))
      | otherwise = findEmptyWinner rest

buildConstTable :: Word -> [(Int, TextConstInfo)] -> ConstDispatchTable
buildConstTable !allMask pairs =
  let !constMask = foldl' (\m (vIdx, _) -> m .|. (1 `shiftL` vIdx)) 0 pairs
      !nonConstMask = allMask .&. complement constMask
      -- Group variants that expect the exact same constant string.
      !grouped =
        foldl'
          ( \m (vIdx, TextConstInfo utf8 h) ->
              Map.insertWith
                (\(hNew, maskNew) (_, maskOld) -> (hNew, maskNew .|. maskOld))
                utf8
                (h, 1 `shiftL` vIdx)
                m
          )
          Map.empty
          pairs
      !entries = [ConstEntry utf8 h mask | (utf8, (h, mask)) <- Map.toList grouped]
      !n = length entries
      !entriesArr = listToSmallArr n entries
      !(tbl, tblMask) =
        if n > 8
          then buildConstHashTable n entries
          else (emptyIntArr, 0)
   in ConstDispatchTable
        { cdtNonConstMask = nonConstMask,
          cdtNumEntries = n,
          cdtEntries = entriesArr,
          cdtTable = tbl,
          cdtTableMask = tblMask
        }

buildKeyHashTable :: Int -> [UnionKeyMeta] -> (SmallArr Int, Int)
buildKeyHashTable numKeys specs =
  let !sz@(I# sz#) = nextPow2 (numKeys * 2)
      !mask = sz - 1
      !arr = runST $ ST $ \s0 ->
        case newSmallArray# sz# (-1 :: Int) s0 of
          (# s1, marr# #) ->
            let insertAll [] s = s
                insertAll (k : ks) s =
                  let !startIdx = fromIntegral (ukmHash k) .&. mask
                      !s' = insertOne startIdx (ukmKid k) s
                   in insertAll ks s'
                insertOne !idx !kid s =
                  let !(I# idx#) = idx
                   in case readSmallArray# marr# idx# s of
                        (# s', cur #) ->
                          if cur < 0
                            then writeSmallArray# marr# idx# kid s'
                            else insertOne ((idx + 1) .&. mask) kid s'
                s2 = insertAll specs s1
             in case unsafeFreezeSmallArray# marr# s2 of
                  (# s3, arr# #) -> (# s3, SmallArr arr# #)
   in (arr, mask)

buildConstHashTable :: Int -> [ConstEntry] -> (SmallArr Int, Int)
buildConstHashTable numEntries entries =
  let !sz@(I# sz#) = nextPow2 (numEntries * 2)
      !mask = sz - 1
      !arr = runST $ ST $ \s0 ->
        case newSmallArray# sz# (-1 :: Int) s0 of
          (# s1, marr# #) ->
            let insertAll _ [] s = s
                insertAll !eIdx (e : es) s =
                  let !startIdx = fromIntegral (ceHash e) .&. mask
                      !s' = insertOne startIdx eIdx s
                   in insertAll (eIdx + 1) es s'
                insertOne !idx !eIdx s =
                  let !(I# idx#) = idx
                   in case readSmallArray# marr# idx# s of
                        (# s', cur #) ->
                          if cur < 0
                            then writeSmallArray# marr# idx# eIdx s'
                            else insertOne ((idx + 1) .&. mask) eIdx s'
                s2 = insertAll 0 entries s1
             in case unsafeFreezeSmallArray# marr# s2 of
                  (# s3, arr# #) -> (# s3, SmallArr arr# #)
   in (arr, mask)

indexUnionKey :: CompiledObjectUnion p a -> Int# -> UnionKeyMeta
indexUnionKey cou i# =
  case couKeys cou of
    SmallArr arr# -> case indexSmallArray# arr# i# of (# k #) -> k
{-# INLINE indexUnionKey #-}

indexVariantInfo :: CompiledObjectUnion p a -> Int# -> VariantInfo p a
indexVariantInfo cou i# =
  case couVariants cou of
    SmallArr arr# -> case indexSmallArray# arr# i# of (# v #) -> v
{-# INLINE indexVariantInfo #-}

indexIntSmallArr# :: SmallArr Int -> Int# -> Int#
indexIntSmallArr# (SmallArr arr#) i# =
  case indexSmallArray# arr# i# of (# I# n# #) -> n#
{-# INLINE indexIntSmallArr# #-}

lookupUnionKeyAddr# :: CompiledObjectUnion p a -> Addr# -> Int# -> Int# -> Word# -> Int#
lookupUnionKeyAddr# cou addr# keyOff# keyLen# keyHash# =
  let !(I# n#) = couNumKeys cou
      !(SmallArr keys#) = couKeys cou
   in if isTrue# (n# <=# 8#)
        then linearScan 0# n# keys#
        else hashScan keys#
  where
    linearScan i# n# keys#
      | isTrue# (i# >=# n#) = -1#
      | otherwise =
          case indexSmallArray# keys# i# of
            (# UnionKeyMeta {ukmNameUtf8 = bs, ukmHash = W# fh#} #) ->
              if isTrue# (eqWord# keyHash# fh#)
                && bytesEqualAddrBS# addr# keyOff# keyLen# bs
                then i#
                else linearScan (i# +# 1#) n# keys#

    hashScan keys# =
      let !(SmallArr tbl#) = couKeyTable cou
          !(I# mask#) = couKeyTableMask cou
          !startIdx# = word2Int# (and# keyHash# (int2Word# mask#))
       in probe startIdx# mask# tbl# keys#

    probe idx# mask# tbl# keys# =
      case indexSmallArray# tbl# idx# of
        (# I# kid# #) ->
          if isTrue# (kid# <# 0#)
            then -1#
            else case indexSmallArray# keys# kid# of
              (# UnionKeyMeta {ukmNameUtf8 = bs, ukmHash = W# fh#} #) ->
                if isTrue# (eqWord# keyHash# fh#)
                  && bytesEqualAddrBS# addr# keyOff# keyLen# bs
                  then kid#
                  else probe (word2Int# (and# (int2Word# (idx# +# 1#)) (int2Word# mask#))) mask# tbl# keys#
{-# INLINE lookupUnionKeyAddr# #-}

lookupUnionKeyBS# :: CompiledObjectUnion p a -> BS.ByteString -> Int#
lookupUnionKeyBS# cou !bs =
  let !(W# h#) = hashBS bs
      !(I# n#) = couNumKeys cou
      !(SmallArr keys#) = couKeys cou
   in if isTrue# (n# <=# 8#)
        then linearScan 0# n# keys# h#
        else hashScan keys# h#
  where
    linearScan i# n# keys# h#
      | isTrue# (i# >=# n#) = -1#
      | otherwise =
          case indexSmallArray# keys# i# of
            (# UnionKeyMeta {ukmNameUtf8 = fbs, ukmHash = W# fh#} #) ->
              if isTrue# (eqWord# h# fh#) && bs == fbs
                then i#
                else linearScan (i# +# 1#) n# keys# h#

    hashScan keys# h# =
      let !(SmallArr tbl#) = couKeyTable cou
          !(I# mask#) = couKeyTableMask cou
          !startIdx# = word2Int# (and# h# (int2Word# mask#))
       in probe startIdx# mask# tbl# keys# h#

    probe idx# mask# tbl# keys# h# =
      case indexSmallArray# tbl# idx# of
        (# I# kid# #) ->
          if isTrue# (kid# <# 0#)
            then -1#
            else case indexSmallArray# keys# kid# of
              (# UnionKeyMeta {ukmNameUtf8 = fbs, ukmHash = W# fh#} #) ->
                if isTrue# (eqWord# h# fh#) && bs == fbs
                  then kid#
                  else probe (word2Int# (and# (int2Word# (idx# +# 1#)) (int2Word# mask#))) mask# tbl# keys# h#
{-# INLINE lookupUnionKeyBS# #-}

lookupConstAddr# :: ConstDispatchTable -> Addr# -> Int# -> Int# -> Word# -> Word#
lookupConstAddr# cdt addr# valOff# valLen# valHash# =
  let !(I# n#) = cdtNumEntries cdt
      !(SmallArr entries#) = cdtEntries cdt
   in if isTrue# (n# <=# 8#)
        then linearScan 0# n# entries#
        else hashScan entries#
  where
    linearScan i# n# entries#
      | isTrue# (i# >=# n#) = 0##
      | otherwise =
          case indexSmallArray# entries# i# of
            (# ConstEntry {ceUtf8 = bs, ceHash = W# eh#, ceMatchMask = W# mm#} #) ->
              if isTrue# (eqWord# valHash# eh#)
                && bytesEqualAddrBS# addr# valOff# valLen# bs
                then mm#
                else linearScan (i# +# 1#) n# entries#

    hashScan entries# =
      let !(SmallArr tbl#) = cdtTable cdt
          !(I# mask#) = cdtTableMask cdt
          !startIdx# = word2Int# (and# valHash# (int2Word# mask#))
       in probe startIdx# mask# tbl# entries#

    probe idx# mask# tbl# entries# =
      case indexSmallArray# tbl# idx# of
        (# I# eIdx# #) ->
          if isTrue# (eIdx# <# 0#)
            then 0##
            else case indexSmallArray# entries# eIdx# of
              (# ConstEntry {ceUtf8 = bs, ceHash = W# eh#, ceMatchMask = W# mm#} #) ->
                if isTrue# (eqWord# valHash# eh#)
                  && bytesEqualAddrBS# addr# valOff# valLen# bs
                  then mm#
                  else probe (word2Int# (and# (int2Word# (idx# +# 1#)) (int2Word# mask#))) mask# tbl# entries#
{-# INLINE lookupConstAddr# #-}

lookupConstBS# :: ConstDispatchTable -> BS.ByteString -> Word#
lookupConstBS# cdt !bs =
  let !(W# h#) = hashBS bs
      !(I# n#) = cdtNumEntries cdt
      !(SmallArr entries#) = cdtEntries cdt
   in if isTrue# (n# <=# 8#)
        then linearScan 0# n# entries# h#
        else hashScan entries# h#
  where
    linearScan i# n# entries# h#
      | isTrue# (i# >=# n#) = 0##
      | otherwise =
          case indexSmallArray# entries# i# of
            (# ConstEntry {ceUtf8 = ebs, ceHash = W# eh#, ceMatchMask = W# mm#} #) ->
              if isTrue# (eqWord# h# eh#) && bs == ebs
                then mm#
                else linearScan (i# +# 1#) n# entries# h#

    hashScan entries# h# =
      let !(SmallArr tbl#) = cdtTable cdt
          !(I# mask#) = cdtTableMask cdt
          !startIdx# = word2Int# (and# h# (int2Word# mask#))
       in probe startIdx# mask# tbl# entries# h#

    probe idx# mask# tbl# entries# h# =
      case indexSmallArray# tbl# idx# of
        (# I# eIdx# #) ->
          if isTrue# (eIdx# <# 0#)
            then 0##
            else case indexSmallArray# entries# eIdx# of
              (# ConstEntry {ceUtf8 = ebs, ceHash = W# eh#, ceMatchMask = W# mm#} #) ->
                if isTrue# (eqWord# h# eh#) && bs == ebs
                  then mm#
                  else probe (word2Int# (and# (int2Word# (idx# +# 1#)) (int2Word# mask#))) mask# tbl# entries# h#
{-# INLINE lookupConstBS# #-}
