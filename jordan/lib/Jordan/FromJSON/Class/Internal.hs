{-# LANGUAGE OverloadedStrings #-}

-- | Internal helpers for standard 'Jordan.FromJSON.Class.FromJSON' and
-- 'Jordan.ToJSON.Class.ToJSON' instances.
module Jordan.FromJSON.Class.Internal
  ( parseUUIDText,
    parseUTCTimeRFC3339,
    formatUTCTimeRFC3339,
  )
where

import Control.Monad (guard)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Builder.Int as TBi
import Data.Time.Calendar (addDays, fromGregorianValid, toGregorian)
import Data.Time.Clock (UTCTime (..), diffTimeToPicoseconds, picosecondsToDiffTime)
import Data.UUID.Types (UUID)
import qualified Data.UUID.Types as UUID

parseUUIDText :: Text -> Either Text UUID
parseUUIDText t = case UUID.fromText t of
  Just u -> Right u
  Nothing -> Left ("Invalid UUID: " <> t)
{-# INLINE parseUUIDText #-}

-- | Parse an RFC 3339 / ISO-8601 UTC timestamp from 'Text'.
--
-- Supports standard 4-digit years as well as ISO-8601 negative and >4-digit
-- years, @T@/@t@ separators, arbitrary fractional seconds (truncated to
-- picosecond precision), @Z@/@z@ or @±HH:MM@/@±HHMM@/@±HH@ timezone offsets,
-- and UTC leap seconds (@23:59:60Z@ and equivalent offset forms).
parseUTCTimeRFC3339 :: Text -> Either Text UTCTime
parseUTCTimeRFC3339 input =
  case parseBody input of
    Just t -> Right t
    Nothing -> Left ("Invalid RFC 3339 UTCTime: " <> input)
  where
    parseBody s0 = do
      (year, s1) <- parseYear s0
      s2 <- T.stripPrefix "-" s1
      (month, s3) <- parseDigits 2 s2
      s4 <- T.stripPrefix "-" s3
      (dayNum, s5) <- parseDigits 2 s4
      day <- fromGregorianValid year month dayNum
      (sep, s6) <- T.uncons s5
      guard (sep == 'T' || sep == 't')
      (hh, s7) <- parseDigits 2 s6
      s8 <- T.stripPrefix ":" s7
      (mm, s9) <- parseDigits 2 s8
      s10 <- T.stripPrefix ":" s9
      (ss, s11) <- parseDigits 2 s10
      guard (hh <= 23 && mm <= 59 && ss <= 60)
      (picos, s12) <- case T.uncons s11 of
        Just ('.', fracRest) -> do
          let (fracDigits, afterFrac) = T.span isAsciiDigit fracRest
          guard (not (T.null fracDigits))
          pure (parseFractionPicos fracDigits, afterFrac)
        _ -> pure (0, s11)
      tzMins <- parseTZ s12
      let localMins = hh * 60 + mm
          (dayDelta, utcMins) = divMod (localMins - tzMins) 1440
          utcDay = addDays (toInteger dayDelta) day
      guard (ss /= 60 || utcMins == 1439)
      let secsTotal = toInteger (utcMins * 60 + ss)
          dt = picosecondsToDiffTime (secsTotal * 1000000000000 + picos)
      pure (UTCTime utcDay dt)

    isAsciiDigit c = c >= '0' && c <= '9'

    parseYear t =
      let (neg, rest0) = case T.uncons t of
            Just ('-', r) -> (True, r)
            _ -> (False, t)
          (digits, rest) = T.span isAsciiDigit rest0
       in if T.length digits >= 4
            then
              let val = T.foldl' (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0 digits
               in Just (if neg then negate val else val, rest)
            else Nothing

    parseDigits n t
      | T.length prefix == n && T.all isAsciiDigit prefix =
          Just (T.foldl' (\acc c -> acc * 10 + (fromEnum c - fromEnum '0')) 0 prefix, rest)
      | otherwise = Nothing
      where
        (prefix, rest) = T.splitAt n t

    parseFractionPicos :: Text -> Integer
    parseFractionPicos ds =
      let top12 = T.take 12 ds
          len = T.length top12
          val = T.foldl' (\acc c -> acc * 10 + toInteger (fromEnum c - fromEnum '0')) 0 top12
       in val * (10 ^ (12 - len))

    parseTZ t = case T.uncons t of
      Just ('Z', rest) | T.null rest -> Just 0
      Just ('z', rest) | T.null rest -> Just 0
      Just (sign, rest)
        | sign == '+' || sign == '-' -> do
            (tzh, rest1) <- parseDigits 2 rest
            (tzm, rest2) <- case T.uncons rest1 of
              Nothing -> Just (0, rest1)
              Just (':', r) -> parseDigits 2 r
              _ -> parseDigits 2 rest1
            guard (T.null rest2 && tzh <= 23 && tzm <= 59)
            let total = tzh * 60 + tzm
            pure (if sign == '+' then total else negate total)
      _ -> Nothing

-- | Format a 'UTCTime' as an ISO-8601 / RFC 3339 UTC timestamp ('Z' suffix).
--
-- Total across all 'UTCTime' values, including negative and >4-digit years,
-- picosecond fractional seconds (with trailing zeroes stripped), and leap seconds.
formatUTCTimeRFC3339 :: UTCTime -> Text
formatUTCTimeRFC3339 (UTCTime day dt) =
  LT.toStrict . TB.toLazyText $
    yearB
      <> TB.singleton '-'
      <> pad2 m
      <> TB.singleton '-'
      <> pad2 d
      <> TB.singleton 'T'
      <> pad2 hh
      <> TB.singleton ':'
      <> pad2 mm
      <> TB.singleton ':'
      <> pad2 ss
      <> fracB
      <> TB.singleton 'Z'
  where
    (y, m, d) = toGregorian day
    yearB
      | y < 0 = TB.singleton '-' <> padYear (negate y)
      | otherwise = padYear y
    padYear n
      | n < 10 = TB.fromString "000" <> TBi.decimal n
      | n < 100 = TB.fromString "00" <> TBi.decimal n
      | n < 1000 = TB.singleton '0' <> TBi.decimal n
      | otherwise = TBi.decimal n
    pad2 n
      | n < 10 = TB.singleton '0' <> TBi.decimal n
      | otherwise = TBi.decimal n
    picosTotal = diffTimeToPicoseconds dt
    (secsTotal, picos) = picosTotal `quotRem` 1000000000000
    (hh, mm, ss)
      | secsTotal >= 86400 = (23 :: Int, 59 :: Int, 60 :: Int)
      | otherwise =
          let s = fromIntegral secsTotal :: Int
              (h, r) = s `quotRem` 3600
              (mi, sc) = r `quotRem` 60
           in (h, mi, sc)
    fracB
      | picos == 0 = mempty
      | otherwise = TB.singleton '.' <> TB.fromString (stripTrailingZeros (pad12 picos))
    pad12 n =
      let s = show n
       in replicate (12 - length s) '0' <> s
    stripTrailingZeros = reverse . dropWhile (== '0') . reverse
