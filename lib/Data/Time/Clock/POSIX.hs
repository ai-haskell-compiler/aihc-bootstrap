module Data.Time.Clock.POSIX where

import Data.Time.Clock (NominalDiffTime (..), UTCTime, fromNanoseconds, toNanoseconds)

-- Time since the start of 1970.
type POSIXTime = NominalDiffTime

posixSecondsToUTCTime :: POSIXTime -> UTCTime
posixSecondsToUTCTime (NominalDiffTime nanoseconds) = fromNanoseconds nanoseconds

utcTimeToPOSIXSeconds :: UTCTime -> POSIXTime
utcTimeToPOSIXSeconds time = NominalDiffTime (toNanoseconds time)
