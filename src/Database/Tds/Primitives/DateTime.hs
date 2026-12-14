{-# OPTIONS_HADDOCK hide #-}
-- https://msdn.microsoft.com/en-us/library/ee780895.aspx

module Database.Tds.Primitives.DateTime ( bytesToUtc4
                                        , bytesToUtc8
                                        , utcToBytes4
                                        , utcToBytes8

                                        , timeLength
                                        , getDate
                                        , dateOfDays
                                        , putDate
                                        , getTime
                                        , putTime
                                        , getDateTime2
                                        , putDateTime2
                                        , getDateTimeOffset
                                        , putDateTimeOffset
                                        ) where


import Data.Word (Word16(..),Word32(..))
import Data.Int (Int32(..))

import Data.Word (Word8, Word64)
import Data.Int (Int16)
import Data.Bits (shiftL,shiftR,(.&.),(.|.))
import qualified Data.ByteString as B

import Data.Binary.Get (Get)
import qualified Data.Binary.Get as Get
import Data.Binary.Put (Put)
import qualified Data.Binary.Put as Put

import Data.Time (UTCTime(..),Day,TimeOfDay,LocalTime(..),ZonedTime(..),TimeZone(..)
                 ,minutesToTimeZone,timeToTimeOfDay,timeOfDayToTime
                 ,localTimeToUTC,utcToLocalTime,utc)
import Data.Time.Calendar (Day(..),addDays,diffDays,fromGregorian)

bytesToUtc4 :: Word16 -> Word16 -> UTCTime
bytesToUtc4 wday wmin =
  -- date: the number of days since January 1, 1900.
  -- time: the number of minutes elapsed since 12 AM that day.
  let
    date = addDays (fromIntegral wday) (fromGregorian 1900 1 1)
    time = (fromIntegral wmin) * 60
  in UTCTime date time

bytesToUtc8 :: Int32 -> Word32 -> UTCTime
bytesToUtc8 iday w3hsec =
  -- date: the number of days since January 1, 1900.
  -- time: the number of one three-hundredths of a second (300 counts per second) elapsed since 12 AM that day.
  let
    date = addDays (fromIntegral iday) (fromGregorian 1900 1 1)
    time = (fromIntegral w3hsec) / 300
  in UTCTime date time


utcToBytes4 :: UTCTime -> (Word16,Word16)
utcToBytes4 (UTCTime date time) =
  let
    wday = fromIntegral $ diffDays date (fromGregorian 1900 1 1)
    wmin = truncate $ time / 60
  in (wday,wmin)

utcToBytes8 :: UTCTime -> (Int32,Word32)
utcToBytes8 (UTCTime date time) =
  let
    iday = fromIntegral $ diffDays date (fromGregorian 1900 1 1)
    w3hsec = truncate $ time * 300
  in (iday,w3hsec)

       



-- TDS 7.3 date and time types
-- https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/786f5b8a-f87d-4980-9070-b9b7274c681d

-- | Length in bytes of a time(n) value.
timeLength :: Word8 -> Int
timeLength scale
  | scale <= 2 = 3
  | scale <= 4 = 4
  | otherwise  = 5

day1 :: Day
day1 = fromGregorian 1 1 1

getUIntLE :: Int -> Get Integer
getUIntLE n = do
  bs <- Get.getByteString n
  -- at most 5 bytes (time(7)): a Word64 holds them
  let w = B.foldr' (\b acc -> acc `shiftL` 8 .|. fromIntegral b) (0 :: Word64) bs
  return $! toInteger w

putUIntLE :: Int -> Integer -> Put
putUIntLE n i = mapM_ (\k -> Put.putWord8 $ fromIntegral $ (i `shiftR` (8*k)) .&. 0xff) [0..n-1]

-- | date: the number of days since 0001-01-01 (3 bytes).
getDate :: Get Day
getDate = do
  b0 <- Get.getWord8
  b1 <- Get.getWord8
  b2 <- Get.getWord8
  return $! dateOfDays (fromIntegral b0 .|. fromIntegral b1 `shiftL` 8 .|. fromIntegral b2 `shiftL` 16)

-- | The date of a number of days since 0001-01-01.
dateOfDays :: Int -> Day
dateOfDays n = ModifiedJulianDay (fromIntegral n + mjdDay1)
  where mjdDay1 = -678575 -- toModifiedJulianDay (fromGregorian 1 1 1)

putDate :: Day -> Put
putDate d = putUIntLE 3 $ diffDays d day1

-- | time(n): the number of 10^-n second units since 12 AM.
getTime :: Word8 -> Get TimeOfDay
getTime scale = do
  units <- getUIntLE (timeLength scale)
  return $ timeToTimeOfDay $ fromRational (fromIntegral units / 10 ^ scale)

putTime :: Word8 -> TimeOfDay -> Put
putTime scale tod =
  let units = truncate (toRational (timeOfDayToTime tod) * 10 ^ scale) :: Integer
  in putUIntLE (timeLength scale) units

getDateTime2 :: Word8 -> Get LocalTime
getDateTime2 scale = do
  t <- getTime scale
  d <- getDate
  return $ LocalTime d t

putDateTime2 :: Word8 -> LocalTime -> Put
putDateTime2 scale (LocalTime d t) = putTime scale t >> putDate d

-- | datetimeoffset(n): the date and time in UTC followed by the offset in minutes.
getDateTimeOffset :: Word8 -> Get ZonedTime
getDateTimeOffset scale = do
  lt <- getDateTime2 scale
  off <- Get.getInt16le
  let tz = minutesToTimeZone (fromIntegral off)
  return $ ZonedTime (utcToLocalTime tz (localTimeToUTC utc lt)) tz

putDateTimeOffset :: Word8 -> ZonedTime -> Put
putDateTimeOffset scale (ZonedTime lt tz) = do
  putDateTime2 scale $ utcToLocalTime utc $ localTimeToUTC tz lt
  Put.putInt16le (fromIntegral (timeZoneMinutes tz) :: Int16)
