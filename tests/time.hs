module Main where

import Data.List (zipWith4)
import Data.Time.Calendar (addGregorianMonthsClip, fromGregorian, toGregorian)
import Data.Time.Clock (UTCTime (..), addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Data.Time.Format.ISO8601 (iso8601Show)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (getModificationTime)
import System.Environment (getEnvironment, getExecutablePath)
main :: IO ()
main = do
  print (map (posixSecondsToUTCTime . fromInteger) [0, 951782400, 1709251199, 1794402900, -1, 4102444800])
  putStrLn (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (posixSecondsToUTCTime 1794402900))
  time <- getModificationTime "tests/time.hs"
  print (time == time, length (show time) >= 23)
  env <- getEnvironment
  print (lookup "HOME" env /= Nothing, zipWith4 (\a b c d -> a + b + c + d) [1, 2] [10, 20] [100, 200] [1000, 2000 :: Int])
  path <- getExecutablePath
  print (take 1 path)
  -- The calendar, as AIHC's remote cache and its statistics use it.
  let moment = posixSecondsToUTCTime 1794402900.25
  print (toGregorian (utctDay moment), iso8601Show moment, iso8601Show (posixSecondsToUTCTime 0))
  print [toGregorian (addGregorianMonthsClip n (fromGregorian 2024 1 31)) | n <- [-13, -1, 0, 1, 2, 13, 25]]
  print (map (\(y, m, d) -> toGregorian (fromGregorian y m d)) [(1858, 11, 17), (2000, 2, 29), (2026, 12, 10), (1969, 12, 31)])
  putStrLn (formatTime defaultTimeLocale "%Y-%m" (addGregorianMonthsClip 1 (utctDay moment)))
  print (floor (utcTimeToPOSIXSeconds moment) :: Integer, diffUTCTime (addUTCTime 90 moment) moment > 60)
  print (diffUTCTime (addUTCTime (fromInteger (negate 3600)) moment) moment < 0, addUTCTime 0 moment == moment)
  now <- getCurrentTime
  print (now > moment || now <= moment, floor (utcTimeToPOSIXSeconds now) > (1765000000 :: Integer))
