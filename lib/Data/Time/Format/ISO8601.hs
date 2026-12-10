module Data.Time.Format.ISO8601 where

import Data.Time.Clock (UTCTime, civil, fraction, pad, two)

-- 2026-11-11T13:15:00.123456789Z, as upstream writes a UTCTime. AIHC
-- writes no other type in this format.
iso8601Show :: UTCTime -> String
iso8601Show time = case civil time of
  (year, month, day, hour, minute, second, nanoseconds) ->
    pad 4 (show year) ++ "-" ++ two month ++ "-" ++ two day ++ "T" ++ two hour ++ ":" ++ two minute ++ ":" ++ two second
      ++ fraction nanoseconds
      ++ "Z"
