{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Low-level pure-Haskell byte scanning and primitive JSON parsing over 'Addr#'.
--
-- Callers must keep the underlying 'ForeignPtrContents' alive (via 'touch#')
-- across any call into these functions.
module Jordan.FromJSON.Internal.ByteScan
  ( -- * Whitespace & skipping
    skipSpace#,
    skipValue#,
    skipString#,
    skipNumber#,

    -- * Key scanning & hashing
    hashBS,
    scanSimpleKey#,
    bytesEqualAddrBS#,

    -- * Primitive JSON parsers
    parseText#,
    parseTextEscaped#,
    parseTextConstant#,
    parseDouble#,
    parseInt#,
    parseScientific#,
    bsToInteger,
  )
where

import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.ByteString.Internal (ByteString (..))
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (chr)
import Data.Scientific (Scientific)
import qualified Data.Scientific as Scientific
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import qualified Data.Text.Internal as TI
import Data.Word (Word64, Word8)
import GHC.Exts
import GHC.ForeignPtr (ForeignPtr (..), ForeignPtrContents)
import GHC.ST (ST (..), runST)
import GHC.Word (Word8 (..))

-- | Read byte at addr# + off# as an unboxed Word#.
byteAt# :: Addr# -> Int# -> Word#
byteAt# addr# off# =
#if __GLASGOW_HASKELL__ >= 902
  word8ToWord# (indexWord8OffAddr# addr# off#)
#else
  indexWord8OffAddr# addr# off#
#endif
{-# INLINE byteAt# #-}

-- | Skip JSON whitespace (space, tab, LF, CR).
skipSpace# :: Addr# -> Int# -> Int# -> Int#
skipSpace# addr# = go
  where
    go off# end#
      | isTrue# (off# >=# end#) = off#
      | otherwise =
          case byteAt# addr# off# of
            0x20## -> go (off# +# 1#) end#
            0x0A## -> go (off# +# 1#) end#
            0x0D## -> go (off# +# 1#) end#
            0x09## -> go (off# +# 1#) end#
            _ -> off#
{-# INLINE skipSpace# #-}

-- | Check if a byte is a hex digit, returning 0..15 or -1#.
hexVal# :: Word# -> Int#
hexVal# w#
  | isTrue# (geWord# w# 48##) && isTrue# (leWord# w# 57##) = word2Int# (minusWord# w# 48##)
  | isTrue# (geWord# w# 97##) && isTrue# (leWord# w# 102##) = word2Int# (minusWord# w# 87##)
  | isTrue# (geWord# w# 65##) && isTrue# (leWord# w# 70##) = word2Int# (minusWord# w# 55##)
  | otherwise = -1#
{-# INLINE hexVal# #-}

-- | Validate one multibyte UTF-8 sequence starting at @off#@ where @b0# >= 0x80##@.
-- Returns offset immediately after the UTF-8 sequence, or -1# if invalid per RFC 3629.
skipUtf8Char# :: Addr# -> Int# -> Word# -> Int# -> Int#
skipUtf8Char# addr# off# b0# end#
  | isTrue# (geWord# b0# 0xC2##) && isTrue# (leWord# b0# 0xDF##) =
      if isTrue# ((off# +# 1#) <# end#)
        && isCont# (byteAt# addr# (off# +# 1#))
        then off# +# 2#
        else -1#
  | isTrue# (geWord# b0# 0xE0##) && isTrue# (leWord# b0# 0xEF##) =
      if isTrue# ((off# +# 2#) <# end#)
        then
          let !b1# = byteAt# addr# (off# +# 1#)
              !b2# = byteAt# addr# (off# +# 2#)
              !validB1 =
                if isTrue# (eqWord# b0# 0xE0##)
                  then isTrue# (geWord# b1# 0xA0##) && isTrue# (leWord# b1# 0xBF##)
                  else
                    if isTrue# (eqWord# b0# 0xED##)
                      then isTrue# (geWord# b1# 0x80##) && isTrue# (leWord# b1# 0x9F##)
                      else isCont# b1#
           in if validB1 && isCont# b2#
                then off# +# 3#
                else -1#
        else -1#
  | isTrue# (geWord# b0# 0xF0##) && isTrue# (leWord# b0# 0xF4##) =
      if isTrue# ((off# +# 3#) <# end#)
        then
          let !b1# = byteAt# addr# (off# +# 1#)
              !b2# = byteAt# addr# (off# +# 2#)
              !b3# = byteAt# addr# (off# +# 3#)
              !validB1 =
                if isTrue# (eqWord# b0# 0xF0##)
                  then isTrue# (geWord# b1# 0x90##) && isTrue# (leWord# b1# 0xBF##)
                  else
                    if isTrue# (eqWord# b0# 0xF4##)
                      then isTrue# (geWord# b1# 0x80##) && isTrue# (leWord# b1# 0x8F##)
                      else isCont# b1#
           in if validB1 && isCont# b2# && isCont# b3#
                then off# +# 4#
                else -1#
        else -1#
  | otherwise = -1#
  where
    isCont# w# = isTrue# (eqWord# (and# w# 0xC0##) 0x80##)
{-# INLINE skipUtf8Char# #-}

hashRange# :: Addr# -> Int# -> Int# -> Word# -> Word#
hashRange# addr# o# limit# h#
  | isTrue# (o# >=# limit#) = h#
  | otherwise =
      let !b# = byteAt# addr# o#
          !h'# = timesWord# (xor# h# b#) 0x100000001b3##
       in hashRange# addr# (o# +# 1#) limit# h'#
{-# INLINE hashRange# #-}

-- | Skip a JSON string starting right AFTER the opening '"'.
-- Returns offset right AFTER the closing '"', or -1# on invalid JSON.
skipString# :: Addr# -> Int# -> Int# -> Int#
skipString# addr# = go
  where
    go off# end#
      | isTrue# (off# >=# end#) = -1#
      | otherwise =
          let !b# = byteAt# addr# off#
           in if isTrue# (eqWord# b# 34##)
                then off# +# 1#
                else
                  if isTrue# (eqWord# b# 92##)
                    then skipEscape (off# +# 1#) end#
                    else
                      if isTrue# (ltWord# b# 32##)
                        then -1#
                        else
                          if isTrue# (ltWord# b# 0x80##)
                            then go (off# +# 1#) end#
                            else
                              let !next# = skipUtf8Char# addr# off# b# end#
                               in if isTrue# (next# <# 0#)
                                    then -1#
                                    else go next# end#

    skipEscape off# end#
      | isTrue# (off# >=# end#) = -1#
      | otherwise =
          case byteAt# addr# off# of
            34## -> go (off# +# 1#) end# -- \"
            92## -> go (off# +# 1#) end# -- \\
            47## -> go (off# +# 1#) end# -- \/
            98## -> go (off# +# 1#) end# -- \b
            102## -> go (off# +# 1#) end# -- \f
            110## -> go (off# +# 1#) end# -- \n
            114## -> go (off# +# 1#) end# -- \r
            116## -> go (off# +# 1#) end# -- \t
            117## -> -- \uXXXX
              if isTrue# ((off# +# 4#) >=# end#)
                then -1#
                else
                  if isTrue# (hexVal# (byteAt# addr# (off# +# 1#)) >=# 0#)
                    && isTrue# (hexVal# (byteAt# addr# (off# +# 2#)) >=# 0#)
                    && isTrue# (hexVal# (byteAt# addr# (off# +# 3#)) >=# 0#)
                    && isTrue# (hexVal# (byteAt# addr# (off# +# 4#)) >=# 0#)
                    then go (off# +# 5#) end#
                    else -1#
            _ -> -1#
{-# INLINE skipString# #-}

-- | Skip a JSON number starting at off#.
-- Returns offset right after the number, or -1# on invalid JSON.
skipNumber# :: Addr# -> Int# -> Int# -> Int#
skipNumber# addr# startOff# end# =
  let !off0# =
        if isTrue# (startOff# <# end#) && isTrue# (eqWord# (byteAt# addr# startOff#) 45##)
          then startOff# +# 1#
          else startOff#
   in if isTrue# (off0# >=# end#)
        then -1#
        else
          let !firstDigit# = byteAt# addr# off0#
           in if isTrue# (eqWord# firstDigit# 48##)
                then
                  let !o1# = off0# +# 1#
                   in if isTrue# (o1# <# end#)
                        && isTrue# (geWord# (byteAt# addr# o1#) 48##)
                        && isTrue# (leWord# (byteAt# addr# o1#) 57##)
                        then -1#
                        else afterInt o1#
                else
                  if isTrue# (geWord# firstDigit# 49##) && isTrue# (leWord# firstDigit# 57##)
                    then afterInt (skipDigits (off0# +# 1#))
                    else -1#
  where
    skipDigits o#
      | isTrue# (o# >=# end#) = o#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)
                then skipDigits (o# +# 1#)
                else o#

    afterInt o#
      | isTrue# (o# >=# end#) = o#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (eqWord# b# 46##) -- '.'
                then
                  let !o1# = o# +# 1#
                   in if isTrue# (o1# >=# end#)
                        then -1#
                        else
                          let !d# = byteAt# addr# o1#
                           in if isTrue# (geWord# d# 48##) && isTrue# (leWord# d# 57##)
                                then afterFrac (skipDigits (o1# +# 1#))
                                else -1#
                else afterFrac o#

    afterFrac o#
      | isTrue# (o# >=# end#) = o#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (eqWord# b# 101##) || isTrue# (eqWord# b# 69##) -- 'e' or 'E'
                then
                  let !o1# = o# +# 1#
                      !o2# =
                        if isTrue# (o1# <# end#)
                          && ( isTrue# (eqWord# (byteAt# addr# o1#) 43##)
                                 || isTrue# (eqWord# (byteAt# addr# o1#) 45##)
                             )
                          then o1# +# 1#
                          else o1#
                   in if isTrue# (o2# >=# end#)
                        then -1#
                        else
                          let !d# = byteAt# addr# o2#
                           in if isTrue# (geWord# d# 48##) && isTrue# (leWord# d# 57##)
                                then skipDigits (o2# +# 1#)
                                else -1#
                else o#
{-# INLINE skipNumber# #-}

-- | Skip any JSON value starting at off# (assumes leading whitespace already skipped).
-- Does NOT skip trailing whitespace.
-- Returns offset right after the value, or -1# on invalid JSON.
skipValue# :: Addr# -> Int# -> Int# -> Int#
skipValue# addr# off# end#
  | isTrue# (off# >=# end#) = -1#
  | otherwise =
      let !b# = byteAt# addr# off#
       in case b# of
            34## -> skipString# addr# (off# +# 1#) end#
            123## -> skipObject# addr# (off# +# 1#) end#
            91## -> skipArray# addr# (off# +# 1#) end#
            116## -> -- true
              if isTrue# ((off# +# 3#) <# end#)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 114##)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 117##)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 101##)
                then off# +# 4#
                else -1#
            102## -> -- false
              if isTrue# ((off# +# 4#) <# end#)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 97##)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 108##)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 115##)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 4#)) 101##)
                then off# +# 5#
                else -1#
            110## -> -- null
              if isTrue# ((off# +# 3#) <# end#)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 1#)) 117##)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 2#)) 108##)
                && isTrue# (eqWord# (byteAt# addr# (off# +# 3#)) 108##)
                then off# +# 4#
                else -1#
            45## -> skipNumber# addr# off# end#
            _
              | isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##) ->
                  skipNumber# addr# off# end#
              | otherwise -> -1#

skipObject# :: Addr# -> Int# -> Int# -> Int#
skipObject# addr# startOff# end# =
  let !o0# = skipSpace# addr# startOff# end#
   in if isTrue# (o0# >=# end#)
        then -1#
        else
          if isTrue# (eqWord# (byteAt# addr# o0#) 125##) -- '}'
            then o0# +# 1#
            else loopKV o0#
  where
    loopKV o#
      | isTrue# (o# >=# end#) = -1#
      | isTrue# (eqWord# (byteAt# addr# o#) 34##) =
          let !afterKey# = skipString# addr# (o# +# 1#) end#
           in if isTrue# (afterKey# <# 0#)
                then -1#
                else
                  let !o1# = skipSpace# addr# afterKey# end#
                   in if isTrue# (o1# >=# end#) || isTrue# (neWord# (byteAt# addr# o1#) 58##)
                        then -1#
                        else
                          let !o2# = skipSpace# addr# (o1# +# 1#) end#
                              !afterVal# = skipValue# addr# o2# end#
                           in if isTrue# (afterVal# <# 0#)
                                then -1#
                                else
                                  let !o3# = skipSpace# addr# afterVal# end#
                                   in if isTrue# (o3# >=# end#)
                                        then -1#
                                        else case byteAt# addr# o3# of
                                          44## -> loopKV (skipSpace# addr# (o3# +# 1#) end#)
                                          125## -> o3# +# 1#
                                          _ -> -1#
      | otherwise = -1#

skipArray# :: Addr# -> Int# -> Int# -> Int#
skipArray# addr# startOff# end# =
  let !o0# = skipSpace# addr# startOff# end#
   in if isTrue# (o0# >=# end#)
        then -1#
        else
          if isTrue# (eqWord# (byteAt# addr# o0#) 93##) -- ']'
            then o0# +# 1#
            else loopElem o0#
  where
    loopElem o# =
      let !afterVal# = skipValue# addr# o# end#
       in if isTrue# (afterVal# <# 0#)
            then -1#
            else
              let !o1# = skipSpace# addr# afterVal# end#
               in if isTrue# (o1# >=# end#)
                    then -1#
                    else case byteAt# addr# o1# of
                      44## -> loopElem (skipSpace# addr# (o1# +# 1#) end#)
                      93## -> o1# +# 1#
                      _ -> -1#

-- | FNV-1a 64-bit hash of a ByteString.
hashBS :: BS.ByteString -> Word
hashBS bs = BS.foldl' step 0xcbf29ce484222325 bs
  where
    step :: Word -> Word8 -> Word
    step h b = (h `xorWord` fromIntegral b) * 0x100000001b3
    xorWord (W# x) (W# y) = W# (xor# x y)
{-# INLINE hashBS #-}

-- | Scan a JSON object key starting right AFTER the opening '"'.
-- Computes FNV-1a hash in a single pass.
-- Returns:
--   (# closeQuoteOff#, hash# #) if no backslash escape was found (closeQuoteOff# >= 0)
--   (# -2#, 0## #) if a backslash escape was encountered (caller should use slow unescape path)
--   (# -1#, 0## #) on invalid JSON (EOF or unescaped control char)
scanSimpleKey# :: Addr# -> Int# -> Int# -> (# Int#, Word# #)
scanSimpleKey# addr# startOff# end# = go startOff# 0xcbf29ce484222325##
  where
    go off# h#
      | isTrue# (off# >=# end#) = (# -1#, 0## #)
      | otherwise =
          let !b# = byteAt# addr# off#
           in if isTrue# (eqWord# b# 34##)
                then (# off#, h# #)
                else
                  if isTrue# (eqWord# b# 92##)
                    then (# -2#, 0## #)
                    else
                      if isTrue# (ltWord# b# 32##)
                        then (# -1#, 0## #)
                        else
                          if isTrue# (ltWord# b# 0x80##)
                            then
                              let !h'# = timesWord# (xor# h# b#) 0x100000001b3##
                               in go (off# +# 1#) h'#
                            else
                              let !next# = skipUtf8Char# addr# off# b# end#
                               in if isTrue# (next# <# 0#)
                                    then (# -1#, 0## #)
                                    else go next# (hashRange# addr# off# next# h#)
{-# INLINE scanSimpleKey# #-}

-- | Zero-allocation equality check between raw bytes in Addr# and a ByteString.
bytesEqualAddrBS# :: Addr# -> Int# -> Int# -> BS.ByteString -> Bool
bytesEqualAddrBS# addr# off# len# (PS (ForeignPtr bsAddr# bsFpc) (I# bsOff#) (I# bsLen#))
  | isTrue# (len# /=# bsLen#) = False
  | otherwise =
      let !eq = go 0#
       in case runRW# (\s -> touch# bsFpc s) of
            _ -> eq
  where
    go i#
      | isTrue# (i# >=# len#) = True
      | isTrue# (eqWord# (byteAt# addr# (off# +# i#)) (byteAt# bsAddr# (bsOff# +# i#))) =
          go (i# +# 1#)
      | otherwise = False
{-# INLINE bytesEqualAddrBS# #-}

-- | Parse a JSON string starting right AFTER the opening '"'.
-- Returns (# newOffAfterCloseQuote#, text #), or (# -1#, undefined #) on error.
parseText# :: ForeignPtrContents -> Addr# -> Int# -> Int# -> (# Int#, T.Text #)
parseText# fpc addr# startOff# end# = go startOff# 0##
  where
    go off# orBits#
      | isTrue# (off# >=# end#) = (# -1#, T.empty #)
      | otherwise =
          let !b# = byteAt# addr# off#
           in if isTrue# (eqWord# b# 34##)
                then
                  let !len# = off# -# startOff#
                   in if isTrue# (len# ==# 0#)
                        then (# off# +# 1#, T.empty #)
                        else
                          if isTrue# (eqWord# (and# orBits# 0x80##) 0##)
                            then
                              let !txt = asciiAddrToText addr# startOff# len#
                               in (# off# +# 1#, txt #)
                            else
                              let !bs = PS (ForeignPtr addr# fpc) (I# startOff#) (I# len#)
                               in case decodeUtf8' bs of
                                    Left _ -> (# -1#, T.empty #)
                                    Right txt -> (# off# +# 1#, txt #)
                else
                  if isTrue# (eqWord# b# 92##)
                    then parseTextEscaped# fpc addr# startOff# off# end#
                    else
                      if isTrue# (ltWord# b# 32##)
                        then (# -1#, T.empty #)
                        else go (off# +# 1#) (or# orBits# b#)
{-# INLINE parseText# #-}

-- | Construct a Text from a known-valid ASCII slice in Addr#.
asciiAddrToText :: Addr# -> Int# -> Int# -> T.Text
asciiAddrToText addr# off# len# =
#if MIN_VERSION_text(2,0,0)
  let !arr = runST $ ST $ \s0 ->
        case newByteArray# len# s0 of
          (# s1, marr# #) ->
            case copyAddrToByteArray# (plusAddr# addr# off#) marr# 0# len# s1 of
              s2 ->
                case unsafeFreezeByteArray# marr# s2 of
                  (# s3, arr# #) -> (# s3, TA.ByteArray arr# #)
   in TI.Text arr 0 (I# len#)
#else
  case decodeUtf8' (BS.pack [W8# (indexWord8OffAddr# addr# (off# +# i#)) | I# i# <- [0 .. I# len# - 1]]) of
    Right t -> t
    Left _ -> T.empty
#endif
{-# INLINE asciiAddrToText #-}

-- | Parse a JSON string that contains at least one backslash escape.
-- @startOff#@ is right after opening '"', @escOff#@ is the offset of the first '\'.
parseTextEscaped# :: ForeignPtrContents -> Addr# -> Int# -> Int# -> Int# -> (# Int#, T.Text #)
parseTextEscaped# fpc addr# startOff# escOff# end# =
  case decodeSlice startOff# (escOff# -# startOff#) of
    Nothing -> (# -1#, T.empty #)
    Just prefix -> go (escOff# +# 1#) [prefix]
  where
    decodeSlice s# l#
      | isTrue# (l# ==# 0#) = Just T.empty
      | otherwise =
          case decodeUtf8' (PS (ForeignPtr addr# fpc) (I# s#) (I# l#)) of
            Left _ -> Nothing
            Right t -> Just t

    go off# acc =
      case parseEscapeAt# addr# off# end# of
        (# nextOff#, escTxt #)
          | isTrue# (nextOff# <# 0#) -> (# -1#, T.empty #)
          | otherwise -> scanPlain nextOff# nextOff# (escTxt : acc)

    scanPlain segStart# off# acc
      | isTrue# (off# >=# end#) = (# -1#, T.empty #)
      | otherwise =
          let !b# = byteAt# addr# off#
           in if isTrue# (eqWord# b# 34##)
                then case decodeSlice segStart# (off# -# segStart#) of
                  Nothing -> (# -1#, T.empty #)
                  Just seg -> (# off# +# 1#, T.concat (reverse (seg : acc)) #)
                else
                  if isTrue# (eqWord# b# 92##)
                    then case decodeSlice segStart# (off# -# segStart#) of
                      Nothing -> (# -1#, T.empty #)
                      Just seg -> go (off# +# 1#) (seg : acc)
                    else
                      if isTrue# (ltWord# b# 32##)
                        then (# -1#, T.empty #)
                        else scanPlain segStart# (off# +# 1#) acc

-- | Parse one escape sequence starting right AFTER '\'.
-- Handles UTF-16 surrogate pairs.
parseEscapeAt# :: Addr# -> Int# -> Int# -> (# Int#, T.Text #)
parseEscapeAt# addr# off# end#
  | isTrue# (off# >=# end#) = (# -1#, T.empty #)
  | otherwise =
      case byteAt# addr# off# of
        34## -> (# off# +# 1#, T.singleton '"' #)
        92## -> (# off# +# 1#, T.singleton '\\' #)
        47## -> (# off# +# 1#, T.singleton '/' #)
        98## -> (# off# +# 1#, T.singleton '\b' #)
        102## -> (# off# +# 1#, T.singleton '\f' #)
        110## -> (# off# +# 1#, T.singleton '\n' #)
        114## -> (# off# +# 1#, T.singleton '\r' #)
        116## -> (# off# +# 1#, T.singleton '\t' #)
        117## -> -- \uXXXX
          let !cp# = parseHex4# addr# (off# +# 1#) end#
           in if isTrue# (cp# <# 0#)
                then (# -1#, T.empty #)
                else
                  let !after1# = off# +# 5#
                   in -- Check for UTF-16 high surrogate (0xD800..0xDBFF)
                      if isTrue# (cp# >=# 0xD800#) && isTrue# (cp# <=# 0xDBFF#)
                        then
                          if isTrue# ((after1# +# 5#) <# end#)
                            && isTrue# (eqWord# (byteAt# addr# after1#) 92##)
                            && isTrue# (eqWord# (byteAt# addr# (after1# +# 1#)) 117##)
                            then
                              let !cp2# = parseHex4# addr# (after1# +# 2#) end#
                               in if isTrue# (cp2# >=# 0xDC00#) && isTrue# (cp2# <=# 0xDFFF#)
                                    then
                                      let !combined = 0x10000 + (I# (cp# -# 0xD800#) `shiftL` 10) + I# (cp2# -# 0xDC00#)
                                       in (# after1# +# 6#, T.singleton (chr combined) #)
                                    else (# -1#, T.empty #)
                            else (# -1#, T.empty #)
                        else
                          if isTrue# (cp# >=# 0xDC00#) && isTrue# (cp# <=# 0xDFFF#)
                            then (# -1#, T.empty #)
                            else (# after1#, T.singleton (chr (I# cp#)) #)
        _ -> (# -1#, T.empty #)

parseHex4# :: Addr# -> Int# -> Int# -> Int#
parseHex4# addr# off# end#
  | isTrue# ((off# +# 3#) >=# end#) = -1#
  | otherwise =
      let !a# = hexVal# (byteAt# addr# off#)
          !b# = hexVal# (byteAt# addr# (off# +# 1#))
          !c# = hexVal# (byteAt# addr# (off# +# 2#))
          !d# = hexVal# (byteAt# addr# (off# +# 3#))
       in if isTrue# (a# >=# 0#) && isTrue# (b# >=# 0#) && isTrue# (c# >=# 0#) && isTrue# (d# >=# 0#)
            then (((a# *# 16#) +# b#) *# 16# +# c#) *# 16# +# d#
            else -1#
{-# INLINE parseHex4# #-}

-- | Fast-path check for a specific expected JSON string constant (already UTF-8 encoded).
-- @allowRawShortcut@ must only be True when @expectedBS@ contains no backslash,
-- quote, or control byte (< 0x20), so a raw byte match cannot misinterpret escapes.
-- Expects opening '"' at off#.
-- Returns new offset after closing '"', or -1# if it didn't match (or invalid).
parseTextConstant# :: ForeignPtrContents -> Bool -> BS.ByteString -> T.Text -> Addr# -> Int# -> Int# -> Int#
parseTextConstant# fpc !allowRawShortcut expectedBS expectedTxt addr# off# end#
  | isTrue# (off# >=# end#) || isTrue# (neWord# (byteAt# addr# off#) 34##) = -1#
  | otherwise =
      let !keyStart# = off# +# 1#
          !(I# expLen#) = BS.length expectedBS
          !closeOff# = keyStart# +# expLen#
       in -- Fast path: raw bytes match directly AND followed by closing '"'
          if allowRawShortcut
            && isTrue# (closeOff# <# end#)
            && isTrue# (eqWord# (byteAt# addr# closeOff#) 34##)
            && bytesEqualAddrBS# addr# keyStart# expLen# expectedBS
            then closeOff# +# 1#
            else -- Slow path: might be escaped (e.g. "\u0050olygon") or contain special chars
              case parseText# fpc addr# keyStart# end# of
                (# newOff#, parsed #)
                  | isTrue# (newOff# >=# 0#) && parsed == expectedTxt -> newOff#
                  | otherwise -> -1#
{-# INLINE parseTextConstant# #-}

-- | Exact powers of 10 in IEEE-754 Double (10^0 .. 10^22 are all exact).
pow10# :: Int# -> Double#
pow10# n# = case n# of
  0# -> 1.0##
  1# -> 1e1##
  2# -> 1e2##
  3# -> 1e3##
  4# -> 1e4##
  5# -> 1e5##
  6# -> 1e6##
  7# -> 1e7##
  8# -> 1e8##
  9# -> 1e9##
  10# -> 1e10##
  11# -> 1e11##
  12# -> 1e12##
  13# -> 1e13##
  14# -> 1e14##
  15# -> 1e15##
  16# -> 1e16##
  17# -> 1e17##
  18# -> 1e18##
  19# -> 1e19##
  20# -> 1e20##
  21# -> 1e21##
  _ -> 1e22##
{-# INLINE pow10# #-}

-- | Fast-path exact IEEE-754 Double parser directly from Addr#.
-- Returns:
--   (# newOff#, val# #) with newOff# >= 0 on fast-path hit
--   (# -2#, 0.0## #) if number needs slow Scientific fallback (>15 digits or |exp| > 22)
--   (# -1#, 0.0## #) on syntax error
parseDouble# :: Addr# -> Int# -> Int# -> (# Int#, Double# #)
parseDouble# addr# startOff# end#
  | isTrue# (startOff# >=# end#) = (# -1#, 0.0## #)
  | otherwise =
      let !b0# = byteAt# addr# startOff#
          !neg = isTrue# (eqWord# b0# 45##)
          !o0# = if neg then startOff# +# 1# else startOff#
       in if isTrue# (o0# >=# end#)
            then (# -1#, 0.0## #)
            else
              let !d0# = byteAt# addr# o0#
               in if isTrue# (eqWord# d0# 48##)
                    then
                      let !o1# = o0# +# 1#
                       in if isTrue# (o1# <# end#)
                            && isTrue# (geWord# (byteAt# addr# o1#) 48##)
                            && isTrue# (leWord# (byteAt# addr# o1#) 57##)
                            then (# -1#, 0.0## #)
                            else afterInt neg o1# 0# 0#
                    else
                      if isTrue# (geWord# d0# 49##) && isTrue# (leWord# d0# 57##)
                        then scanInt neg (o0# +# 1#) (word2Int# (minusWord# d0# 48##)) 1#
                        else (# -1#, 0.0## #)
  where
    -- Accumulate up to 15 digits (<= 999,999,999,999,999 < 2^53)
    scanInt !neg o# acc# digits#
      | isTrue# (o# >=# end#) = finish neg o# acc# 0#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)
                then
                  if isTrue# (digits# >=# 15#)
                    then (# -2#, 0.0## #)
                    else scanInt neg (o# +# 1#) (acc# *# 10# +# word2Int# (minusWord# b# 48##)) (digits# +# 1#)
                else afterInt neg o# acc# digits#

    afterInt !neg o# acc# digits#
      | isTrue# (o# >=# end#) = finish neg o# acc# 0#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (eqWord# b# 46##) -- '.'
                then
                  let !o1# = o# +# 1#
                   in if isTrue# (o1# >=# end#)
                        then (# -1#, 0.0## #)
                        else
                          let !d# = byteAt# addr# o1#
                           in if isTrue# (geWord# d# 48##) && isTrue# (leWord# d# 57##)
                                then
                                  if isTrue# (digits# >=# 15#)
                                    then (# -2#, 0.0## #)
                                    else
                                      let !dVal# = word2Int# (minusWord# d# 48##)
                                          !digits'# = if isTrue# (acc# ==# 0#) && isTrue# (dVal# ==# 0#) then 0# else digits# +# 1#
                                       in scanFrac neg (o1# +# 1#) (acc# *# 10# +# dVal#) digits'# (-1#)
                                else (# -1#, 0.0## #)
                else afterFrac neg o# acc# 0#

    scanFrac !neg o# acc# digits# exp10#
      | isTrue# (o# >=# end#) = finish neg o# acc# exp10#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)
                then
                  if isTrue# (digits# >=# 15#)
                    then (# -2#, 0.0## #)
                    else
                      let !dVal# = word2Int# (minusWord# b# 48##)
                          !digits'# = if isTrue# (acc# ==# 0#) && isTrue# (dVal# ==# 0#) then 0# else digits# +# 1#
                       in scanFrac neg (o# +# 1#) (acc# *# 10# +# dVal#) digits'# (exp10# -# 1#)
                else afterFrac neg o# acc# exp10#

    afterFrac !neg o# acc# exp10#
      | isTrue# (o# >=# end#) = finish neg o# acc# exp10#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (eqWord# b# 101##) || isTrue# (eqWord# b# 69##)
                then (# -2#, 0.0## #) -- let Scientific handle exponents
                else finish neg o# acc# exp10#

    finish !neg o# acc# exp10#
      | isTrue# (exp10# <# (-22#)) || isTrue# (exp10# ># 22#) = (# -2#, 0.0## #)
      | otherwise =
          let !d# = int2Double# acc#
              !scaled# =
                if isTrue# (exp10# ==# 0#)
                  then d#
                  else
                    if isTrue# (exp10# ># 0#)
                      then d# *## pow10# exp10#
                      else d# /## pow10# (negateInt# exp10#)
              !signed# = if neg then negateDouble# scaled# else scaled#
           in (# o#, signed# #)
{-# INLINE parseDouble# #-}

-- | Fast-path exact Int parser directly from Addr#.
-- Also fast-paths ".0" (which Jordan's ToJSON emits for Int).
-- Returns:
--   (# newOff#, val# #) with newOff# >= 0 on fast-path hit
--   (# -2#, 0# #) if number needs slow Scientific fallback (fractional/exponent/large)
--   (# -1#, 0# #) on syntax error
parseInt# :: Addr# -> Int# -> Int# -> (# Int#, Int# #)
parseInt# addr# startOff# end#
  | isTrue# (startOff# >=# end#) = (# -1#, 0# #)
  | otherwise =
      let !b0# = byteAt# addr# startOff#
          !neg = isTrue# (eqWord# b0# 45##)
          !o0# = if neg then startOff# +# 1# else startOff#
       in if isTrue# (o0# >=# end#)
            then (# -1#, 0# #)
            else
              let !d0# = byteAt# addr# o0#
               in if isTrue# (eqWord# d0# 48##)
                    then
                      let !o1# = o0# +# 1#
                       in if isTrue# (o1# <# end#)
                            && isTrue# (geWord# (byteAt# addr# o1#) 48##)
                            && isTrue# (leWord# (byteAt# addr# o1#) 57##)
                            then (# -1#, 0# #)
                            else checkEnd neg o1# 0#
                    else
                      if isTrue# (geWord# d0# 49##) && isTrue# (leWord# d0# 57##)
                        then scanDigits neg (o0# +# 1#) (word2Int# (minusWord# d0# 48##)) 1#
                        else (# -1#, 0# #)
  where
    -- Up to 18 digits safely fits in signed 64-bit Int without overflow
    scanDigits !neg o# acc# digits#
      | isTrue# (o# >=# end#) = (# o#, if neg then negateInt# acc# else acc# #)
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)
                then
                  if isTrue# (digits# >=# 18#)
                    then (# -2#, 0# #)
                    else scanDigits neg (o# +# 1#) (acc# *# 10# +# word2Int# (minusWord# b# 48##)) (digits# +# 1#)
                else checkEnd neg o# acc#

    checkEnd !neg o# acc#
      | isTrue# (o# >=# end#) = (# o#, if neg then negateInt# acc# else acc# #)
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (eqWord# b# 46##) -- '.'
                then
                  -- Fast-path ".0" followed by non-digit non-exponent
                  let !o1# = o# +# 1#
                   in if isTrue# (o1# <# end#)
                        && isTrue# (eqWord# (byteAt# addr# o1#) 48##)
                        && ( isTrue# ((o1# +# 1#) >=# end#)
                               || ( let !b2# = byteAt# addr# (o1# +# 1#)
                                     in not (isTrue# (geWord# b2# 48##) && isTrue# (leWord# b2# 57##))
                                          && isTrue# (neWord# b2# 101##)
                                          && isTrue# (neWord# b2# 69##)
                                  )
                           )
                        then (# o1# +# 1#, if neg then negateInt# acc# else acc# #)
                        else (# -2#, 0# #)
                else
                  if isTrue# (eqWord# b# 101##) || isTrue# (eqWord# b# 69##)
                    then (# -2#, 0# #)
                    else (# o#, if neg then negateInt# acc# else acc# #)
{-# INLINE parseInt# #-}

-- | Parse a JSON Scientific directly from Addr#.
-- Returns (# newOff#, sci #), or (# -1#, 0 #) on syntax error.
parseScientific# :: ForeignPtrContents -> Addr# -> Int# -> Int# -> (# Int#, Scientific #)
parseScientific# fpc addr# startOff# end#
  | isTrue# (startOff# >=# end#) = (# -1#, 0 #)
  | otherwise =
      let !b0# = byteAt# addr# startOff#
          !neg = isTrue# (eqWord# b0# 45##)
          !o0# = if neg then startOff# +# 1# else startOff#
       in if isTrue# (o0# >=# end#)
            then (# -1#, 0 #)
            else
              let !d0# = byteAt# addr# o0#
               in if isTrue# (eqWord# d0# 48##)
                    then
                      let !o1# = o0# +# 1#
                       in if isTrue# (o1# <# end#)
                            && isTrue# (geWord# (byteAt# addr# o1#) 48##)
                            && isTrue# (leWord# (byteAt# addr# o1#) 57##)
                            then (# -1#, 0 #)
                            else afterInt neg o1# 0
                    else
                      if isTrue# (geWord# d0# 49##) && isTrue# (leWord# d0# 57##)
                        then scanIntFast neg o0# (o0# +# 1#) (word2Int# (minusWord# d0# 48##)) 1#
                        else (# -1#, 0 #)
  where
    scanIntFast !neg intStart# o# acc# digits#
      | isTrue# (o# >=# end#) =
          let !c = if neg then negate (toInteger (I# acc#)) else toInteger (I# acc#)
           in (# o#, Scientific.scientific c 0 #)
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)
                then
                  if isTrue# (digits# >=# 18#)
                    then
                      let !oEnd# = skipDigits (o# +# 1#)
                          !bs = PS (ForeignPtr addr# fpc) (I# intStart#) (I# (oEnd# -# intStart#))
                       in afterInt neg oEnd# (bsToInteger bs)
                    else scanIntFast neg intStart# (o# +# 1#) (acc# *# 10# +# word2Int# (minusWord# b# 48##)) (digits# +# 1#)
                else afterInt neg o# (toInteger (I# acc#))

    skipDigits o#
      | isTrue# (o# >=# end#) = o#
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)
                then skipDigits (o# +# 1#)
                else o#

    afterInt !neg o# !intVal
      | isTrue# (o# >=# end#) =
          let !c = if neg then negate intVal else intVal
           in (# o#, Scientific.scientific c 0 #)
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (eqWord# b# 46##) -- '.'
                then
                  let !o1# = o# +# 1#
                   in if isTrue# (o1# >=# end#)
                        then (# -1#, 0 #)
                        else
                          let !d# = byteAt# addr# o1#
                           in if isTrue# (geWord# d# 48##) && isTrue# (leWord# d# 57##)
                                then
                                  let !oFracEnd# = skipDigits (o1# +# 1#)
                                      !fracLen = I# (oFracEnd# -# o1#)
                                      !fracBS = PS (ForeignPtr addr# fpc) (I# o1#) fracLen
                                      !coeff = BS.foldl' (\a w -> a * 10 + fromIntegral (w - 48)) intVal fracBS
                                   in afterFrac neg oFracEnd# coeff (negate fracLen)
                                else (# -1#, 0 #)
                else afterFrac neg o# intVal 0

    afterFrac !neg o# !coeff !e
      | isTrue# (o# >=# end#) =
          let !c = if neg then negate coeff else coeff
           in (# o#, Scientific.scientific c e #)
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (eqWord# b# 101##) || isTrue# (eqWord# b# 69##)
                then
                  let !o1# = o# +# 1#
                   in if isTrue# (o1# >=# end#)
                        then (# -1#, 0 #)
                        else
                          let !sb# = byteAt# addr# o1#
                              !eNeg = isTrue# (eqWord# sb# 45##)
                              !o2# = if eNeg || isTrue# (eqWord# sb# 43##) then o1# +# 1# else o1#
                           in if isTrue# (o2# >=# end#)
                                then (# -1#, 0 #)
                                else
                                  let !d# = byteAt# addr# o2#
                                   in if isTrue# (geWord# d# 48##) && isTrue# (leWord# d# 57##)
                                        then scanExp neg eNeg (o2# +# 1#) coeff e (word2Int# (minusWord# d# 48##))
                                        else (# -1#, 0 #)
                else
                  let !c = if neg then negate coeff else coeff
                   in (# o#, Scientific.scientific c e #)

    scanExp !neg !eNeg o# !coeff !e expAcc#
      | isTrue# (o# >=# end#) =
          let !c = if neg then negate coeff else coeff
              !expVal = if eNeg then negate (I# expAcc#) else I# expAcc#
           in (# o#, Scientific.scientific c (e + expVal) #)
      | otherwise =
          let !b# = byteAt# addr# o#
           in if isTrue# (geWord# b# 48##) && isTrue# (leWord# b# 57##)
                then scanExp neg eNeg (o# +# 1#) coeff e (expAcc# *# 10# +# word2Int# (minusWord# b# 48##))
                else
                  let !c = if neg then negate coeff else coeff
                      !expVal = if eNeg then negate (I# expAcc#) else I# expAcc#
                   in (# o#, Scientific.scientific c (e + expVal) #)
{-# INLINE parseScientific# #-}

-- | Convert a ByteString of ASCII digits to Integer (sub-quadratic for >40 digits).
bsToInteger :: BS.ByteString -> Integer
bsToInteger bs
  | l > 40 = valInteger 10 l [fromIntegral (w - 48) | w <- BS.unpack bs]
  | otherwise = BS.foldl' (\a b -> a * 10 + fromIntegral (b - 48)) 0 bs
  where
    l = BS.length bs

valInteger :: Integer -> Int -> [Integer] -> Integer
valInteger = go
  where
    go _ _ [] = 0
    go _ _ [d] = d
    go b l ds
      | l > 40 = b' `seq` go b' l' (combine b ds')
      | otherwise = valSimple b ds
      where
        ds' = if even l then ds else 0 : ds
        b' = b * b
        l' = (l + 1) `quot` 2
    combine b (d1 : d2 : ds) = d `seq` (d : combine b ds)
      where
        d = d1 * b + d2
    combine _ [] = []
    combine _ [_] = errorWithoutStackTrace "valInteger: impossible"

valSimple :: Integer -> [Integer] -> Integer
valSimple base = go 0
  where
    go r [] = r
    go r (d : ds) = r' `seq` go r' ds
      where
        r' = r * base + d
