module Data.Time.Calendar where

-- A day, as upstream counts it: from the 17th of November 1858.

newtype Day = ModifiedJulianDay Integer
  deriving (Eq, Ord)

toModifiedJulianDay :: Day -> Integer
toModifiedJulianDay (ModifiedJulianDay n) = n

-- The year, month and day of a day, in the calendar that repeats every 400
-- years (Howard Hinnant's algorithm), with years that start in March.
toGregorian :: Day -> (Integer, Int, Int)
toGregorian (ModifiedJulianDay n) =
  let shifted = n - 40587 + 719468
      era = div shifted 146097
      dayOfEra = shifted - era * 146097
      yearOfEra = div (dayOfEra - div dayOfEra 1460 + div dayOfEra 36524 - div dayOfEra 146096) 365
      dayOfYear = dayOfEra - (365 * yearOfEra + div yearOfEra 4 - div yearOfEra 100)
      shiftedMonth = div (5 * dayOfYear + 2) 153
      day = dayOfYear - div (153 * shiftedMonth + 2) 5 + 1
      month = if shiftedMonth < 10 then shiftedMonth + 3 else shiftedMonth - 9
      year = yearOfEra + era * 400 + (if month <= 2 then 1 else 0)
   in (year, fromInteger month, fromInteger day)

-- The day of a year, month and day, which must be a real date.
fromGregorian :: Integer -> Int -> Int -> Day
fromGregorian year month day =
  let y = if month <= 2 then year - 1 else year
      era = div y 400
      yearOfEra = y - era * 400
      m = toInteger month
      dayOfYear = div (153 * (if m > 2 then m - 3 else m + 9) + 2) 5 + toInteger day - 1
      dayOfEra = yearOfEra * 365 + div yearOfEra 4 - div yearOfEra 100 + dayOfYear
   in ModifiedJulianDay (era * 146097 + dayOfEra - 719468 + 40587)

isLeapYear :: Integer -> Bool
isLeapYear year = mod year 4 == 0 && (mod year 100 /= 0 || mod year 400 == 0)

gregorianMonthLength :: Integer -> Int -> Int
gregorianMonthLength year month
  | month == 2 = if isLeapYear year then 29 else 28
  | month `elem` [4, 6, 9, 11] = 30
  | otherwise = 31

-- Months later; a day past the end of the month becomes its last day.
addGregorianMonthsClip :: Integer -> Day -> Day
addGregorianMonthsClip months day =
  let (year, month, dayOfMonth) = toGregorian day
      total = year * 12 + toInteger month - 1 + months
      year' = div total 12
      month' = fromInteger (mod total 12) + 1
   in fromGregorian year' month' (min dayOfMonth (gregorianMonthLength year' month'))
