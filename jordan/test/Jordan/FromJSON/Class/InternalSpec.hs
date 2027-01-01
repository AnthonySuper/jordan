{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Jordan.FromJSON.Class.InternalSpec
  ( spec,
  )
where

import Data.Either (isLeft)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..), picosecondsToDiffTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)
import Data.Time.LocalTime (ZonedTime, minutesToTimeZone, utcToZonedTime, zonedTimeToUTC)
import Jordan.FromJSON.Class.Internal
  ( formatUTCTimeRFC3339,
    parseUTCTimeRFC3339,
  )
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess, prop)
import Test.QuickCheck

genStandardUTCTime :: Gen UTCTime
genStandardUTCTime = do
  year <- choose (1, 9998)
  month <- choose (1, 12)
  dayNum <- choose (1, 28)
  secs <- choose (0, 86399)
  picos <- oneof [pure 0, choose (1, 999999999999)]
  pure $ UTCTime (fromGregorian year month dayNum) (picosecondsToDiffTime (secs * 1000000000000 + picos))

genAnyUTCTime :: Gen UTCTime
genAnyUTCTime = do
  year <-
    oneof
      [ choose (-100000, -1),
        choose (0, 9999),
        choose (10000, 100000)
      ]
  month <- choose (1, 12)
  dayNum <- choose (1, 31)
  secs <-
    frequency
      [ (9, choose (0, 86399)),
        (1, pure 86400)
      ]
  picos <- oneof [pure 0, choose (1, 999999999999)]
  pure $ UTCTime (fromGregorian year month dayNum) (picosecondsToDiffTime (secs * 1000000000000 + picos))

formatOffset :: Bool -> Int -> T.Text
formatOffset useColon mins =
  let sign = if mins < 0 then "-" else "+"
      a = abs mins
      (h, m) = a `quotRem` 60
      pad2 n = T.pack (if n < 10 then '0' : show n else show n)
   in sign <> pad2 h <> (if useColon then ":" else "") <> pad2 m

spec :: Spec
spec = describe "Jordan.FromJSON.Class.Internal" $ do
  describe "parseUTCTimeRFC3339 unit edge cases" $ do
    it "validates leap years and month lengths strictly" $ do
      parseUTCTimeRFC3339 "2000-02-29T00:00:00Z" `shouldBe` Right (UTCTime (fromGregorian 2000 2 29) 0)
      parseUTCTimeRFC3339 "2024-02-29T23:59:59Z" `shouldBe` Right (UTCTime (fromGregorian 2024 2 29) 86399)
      parseUTCTimeRFC3339 "1900-02-29T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2023-02-29T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-04-30T00:00:00Z" `shouldBe` Right (UTCTime (fromGregorian 2026 4 30) 0)
      parseUTCTimeRFC3339 "2026-04-31T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-06-31T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-09-31T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-11-31T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-00-10T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-13-10T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-00T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-32T00:00:00Z" `shouldSatisfy` isLeft

    it "handles 4-digit, extended (>9999), and negative years and rejects <4 digits" $ do
      parseUTCTimeRFC3339 "0000-01-01T00:00:00Z" `shouldBe` Right (UTCTime (fromGregorian 0 1 1) 0)
      parseUTCTimeRFC3339 "9999-12-31T23:59:59Z" `shouldBe` Right (UTCTime (fromGregorian 9999 12 31) 86399)
      parseUTCTimeRFC3339 "10000-01-01T00:00:00Z" `shouldBe` Right (UTCTime (fromGregorian 10000 1 1) 0)
      parseUTCTimeRFC3339 "-0001-01-01T00:00:00Z" `shouldBe` Right (UTCTime (fromGregorian (-1) 1 1) 0)
      parseUTCTimeRFC3339 "-12345-06-15T12:00:00Z" `shouldBe` Right (UTCTime (fromGregorian (-12345) 6 15) 43200)
      parseUTCTimeRFC3339 "202-01-01T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "-202-01-01T00:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "+2026-01-01T00:00:00Z" `shouldSatisfy` isLeft

    it "handles timezone offsets and day/month/year/leap-day rollovers" $ do
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+00:00" `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) 43200)
      parseUTCTimeRFC3339 "2026-01-15T12:00:00-00:00" `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) 43200)
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+05" `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) (7 * 3600))
      parseUTCTimeRFC3339 "2026-01-15T12:00:00-05" `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) (17 * 3600))
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+0530" `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) (6 * 3600 + 30 * 60))
      parseUTCTimeRFC3339 "2024-03-01T00:30:00+02:00" `shouldBe` Right (UTCTime (fromGregorian 2024 2 29) (22 * 3600 + 30 * 60))
      parseUTCTimeRFC3339 "2023-12-31T23:30:00-02:00" `shouldBe` Right (UTCTime (fromGregorian 2024 1 1) (1 * 3600 + 30 * 60))
      parseUTCTimeRFC3339 "2026-01-15T00:00:00+23:59" `shouldBe` Right (UTCTime (fromGregorian 2026 1 14) 60)
      parseUTCTimeRFC3339 "2026-01-15T23:59:00-23:59" `shouldBe` Right (UTCTime (fromGregorian 2026 1 16) (23 * 3600 + 58 * 60))

    it "rejects invalid timezone offsets and separators" $ do
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+24:00" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15T12:00:00-24:00" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+00:60" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+2:00" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+02:0" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15T12:00:00+02:00:00" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15 12:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026/01/15T12:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 " 2026-01-15T12:00:00Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15T12:00:00Z " `shouldSatisfy` isLeft

    it "handles fractional seconds from 1 digit through >12 digits" $ do
      parseUTCTimeRFC3339 "2026-01-15T00:00:00.5Z"
        `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) (picosecondsToDiffTime 500000000000))
      parseUTCTimeRFC3339 "2026-01-15T00:00:00.100000Z"
        `shouldBe` parseUTCTimeRFC3339 "2026-01-15T00:00:00.1Z"
      parseUTCTimeRFC3339 "2026-01-15T00:00:00.123456789012Z"
        `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) (picosecondsToDiffTime 123456789012))
      parseUTCTimeRFC3339 "2026-01-15T00:00:00.123456789012999Z"
        `shouldBe` Right (UTCTime (fromGregorian 2026 1 15) (picosecondsToDiffTime 123456789012))
      parseUTCTimeRFC3339 "2026-01-15T00:00:00.Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2026-01-15T00:00:00.12aZ" `shouldSatisfy` isLeft

    it "validates leap seconds against UTC 23:59 with and without offsets and fractions" $ do
      parseUTCTimeRFC3339 "2016-12-31T23:59:60Z"
        `shouldBe` Right (UTCTime (fromGregorian 2016 12 31) 86400)
      parseUTCTimeRFC3339 "2016-12-31T23:59:60.5Z"
        `shouldBe` Right (UTCTime (fromGregorian 2016 12 31) (picosecondsToDiffTime 86400500000000000))
      parseUTCTimeRFC3339 "2016-12-31T18:59:60-05:00"
        `shouldBe` Right (UTCTime (fromGregorian 2016 12 31) 86400)
      parseUTCTimeRFC3339 "2017-01-01T00:59:60+01:00"
        `shouldBe` Right (UTCTime (fromGregorian 2016 12 31) 86400)
      parseUTCTimeRFC3339 "2016-12-31T23:58:60Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2016-12-31T00:00:60Z" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2016-12-31T23:59:60+01:00" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2016-12-31T23:59:60-01:00" `shouldSatisfy` isLeft
      parseUTCTimeRFC3339 "2016-12-31T23:59:61Z" `shouldSatisfy` isLeft

  describe "formatUTCTimeRFC3339 & parseUTCTimeRFC3339 QuickCheck properties" $ do
    modifyMaxSuccess (const 500) $
      prop "round-trips arbitrary UTCTime (negative, standard, >9999 years, leap seconds, picoseconds)" $
        forAll genAnyUTCTime $ \t ->
          parseUTCTimeRFC3339 (formatUTCTimeRFC3339 t) === Right t

    modifyMaxSuccess (const 500) $
      prop "formatUTCTimeRFC3339 agrees with time's iso8601Show for 4-digit years" $
        forAll genStandardUTCTime $ \t ->
          formatUTCTimeRFC3339 t === T.pack (iso8601Show t)

    modifyMaxSuccess (const 500) $
      prop "parseUTCTimeRFC3339 agrees with time's iso8601ParseM @ZonedTime across arbitrary offsets" $
        forAll ((,) <$> genStandardUTCTime <*> choose (-1439, 1439)) $ \(t, tzMins) ->
          let zt :: ZonedTime
              zt = utcToZonedTime (minutesToTimeZone tzMins) t
              rendered = iso8601Show zt
              expected = zonedTimeToUTC <$> (iso8601ParseM rendered :: Maybe ZonedTime)
           in parseUTCTimeRFC3339 (T.pack rendered) === maybe (Left "oracle failed") Right expected

    modifyMaxSuccess (const 500) $
      prop "parseUTCTimeRFC3339 recovers exact UTCTime across Z, +HH:MM, +HHMM, and lowercase t/z" $
        forAll ((,,,) <$> genStandardUTCTime <*> choose (-1439, 1439) <*> arbitrary <*> arbitrary) $
          \(t, tzMins, useColon, lowerCase) ->
            let zt = utcToZonedTime (minutesToTimeZone tzMins) t
                base = T.pack (iso8601Show zt)
                -- iso8601Show ZonedTime ends with +HH:MM or -HH:MM (6 chars) or Z (1 char)
                withoutTz =
                  if T.isSuffixOf "Z" base
                    then T.dropEnd 1 base
                    else T.dropEnd 6 base
                withTz =
                  if tzMins == 0 && not useColon
                    then withoutTz <> "Z"
                    else withoutTz <> formatOffset useColon tzMins
                rendered = if lowerCase then T.toLower withTz else withTz
             in parseUTCTimeRFC3339 rendered === Right t

    modifyMaxSuccess (const 200) $
      prop "rejects truncated or trailing-garbage timestamps" $
        forAll ((,) <$> genAnyUTCTime <*> choose (1, 18)) $ \(t, dropN) ->
          let valid = formatUTCTimeRFC3339 t
              truncated = T.dropEnd dropN valid
              withJunk = valid <> "x"
           in isLeft (parseUTCTimeRFC3339 truncated) .&&. isLeft (parseUTCTimeRFC3339 withJunk)
