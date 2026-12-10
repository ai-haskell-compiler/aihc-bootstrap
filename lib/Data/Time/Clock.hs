module Data.Time.Clock where

import Data.Ratio (denominator, numerator, (%))
import Data.Time.Calendar (Day (..), toGregorian)

-- A moment, as upstream has it: the day, and the time since its start.
-- Here the time is in nanoseconds, not picoseconds.

data UTCTime = UTCTime {utctDay :: Day, utctDayTime :: DiffTime}
  deriving (Eq, Ord)

-- A length of time, in nanoseconds.
newtype DiffTime = DiffTime Integer
  deriving (Eq, Ord)

-- The moment that many nanoseconds after the start of 1970.
fromNanoseconds :: Integer -> UTCTime
fromNanoseconds nanoseconds = case divMod nanoseconds 86400000000000 of
  (days, rest) -> UTCTime (ModifiedJulianDay (days + 40587)) (DiffTime rest)

-- The nanoseconds since the start of 1970.
toNanoseconds :: UTCTime -> Integer
toNanoseconds (UTCTime (ModifiedJulianDay day) (DiffTime nanoseconds)) =
  (day - 40587) * 86400000000000 + nanoseconds

-- 2026-11-11 13:15:00.123456789 UTC
instance Show UTCTime where
  show time = case civil time of
    (year, month, day, hour, minute, second, nanoseconds) ->
      show year ++ "-" ++ two month ++ "-" ++ two day ++ " " ++ two hour ++ ":" ++ two minute ++ ":" ++ two second
        ++ fraction nanoseconds
        ++ " UTC"

-- The digits of the part of a second, after a point, or nothing.
fraction :: Integer -> String
fraction nanoseconds =
  if nanoseconds == 0
    then ""
    else '.' : reverse (dropWhile (== '0') (reverse (pad 9 (show nanoseconds))))

two :: Integer -> String
two n = pad 2 (show n)

pad :: Int -> String -> String
pad width digits = replicate (width - length digits) '0' ++ digits

-- The year, month, day, hour, minute, second and nanoseconds of a moment.
civil :: UTCTime -> (Integer, Integer, Integer, Integer, Integer, Integer, Integer)
civil (UTCTime day (DiffTime nanoseconds)) =
  let (year, month, dayOfMonth) = toGregorian day
      (seconds, rest) = divMod nanoseconds 1000000000
   in (year, toInteger month, toInteger dayOfMonth, div seconds 3600, mod (div seconds 60) 60, mod seconds 60, rest)

-- A length of time, in nanoseconds. A number literal is seconds.
newtype NominalDiffTime = NominalDiffTime Integer
  deriving (Eq, Ord)

instance Num NominalDiffTime where
  (+) (NominalDiffTime a) (NominalDiffTime b) = NominalDiffTime (a + b)
  (-) (NominalDiffTime a) (NominalDiffTime b) = NominalDiffTime (a - b)
  (*) (NominalDiffTime a) (NominalDiffTime b) = NominalDiffTime (div (a * b) 1000000000)
  negate (NominalDiffTime a) = NominalDiffTime (negate a)
  abs (NominalDiffTime a) = NominalDiffTime (abs a)
  signum (NominalDiffTime a) = NominalDiffTime (signum a * 1000000000)
  fromInteger seconds = NominalDiffTime (seconds * 1000000000)

instance Real NominalDiffTime where
  toRational (NominalDiffTime a) = a % 1000000000

instance Fractional NominalDiffTime where
  (/) (NominalDiffTime a) (NominalDiffTime b) = NominalDiffTime (div (a * 1000000000) b)
  fromRational r = NominalDiffTime (div (numerator r * 1000000000) (denominator r))

instance RealFrac NominalDiffTime where
  properFraction (NominalDiffTime a) = case quotRem a 1000000000 of
    (seconds, rest) -> (fromInteger seconds, NominalDiffTime rest)

-- The time now, on the clock of the wall.
getCurrentTime :: IO UTCTime
getCurrentTime = fmap (fromNanoseconds . toInteger) realNanoseconds

foreign import prim "realNanoseconds" realNanoseconds :: IO Int

diffUTCTime :: UTCTime -> UTCTime -> NominalDiffTime
diffUTCTime a b = NominalDiffTime (toNanoseconds a - toNanoseconds b)

addUTCTime :: NominalDiffTime -> UTCTime -> UTCTime
addUTCTime (NominalDiffTime d) t = fromNanoseconds (toNanoseconds t + d)
