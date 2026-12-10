module Data.Time.Format where

import Data.Time.Calendar (Day, toGregorian)
import Data.Time.Clock (UTCTime, civil, pad)

data TimeLocale = TimeLocale

defaultTimeLocale :: TimeLocale
defaultTimeLocale = TimeLocale

-- What can be formatted: the year, month, day, hour, minute and second.
class FormatTime t where
  timeParts :: t -> (Integer, Integer, Integer, Integer, Integer, Integer)

instance FormatTime UTCTime where
  timeParts time = case civil time of
    (year, month, day, hour, minute, second, _) -> (year, month, day, hour, minute, second)

-- A day is at midnight.
instance FormatTime Day where
  timeParts day = case toGregorian day of
    (year, month, dayOfMonth) -> (year, toInteger month, toInteger dayOfMonth, 0, 0, 0)

-- The moment written as the format says. Of upstream's directives, these
-- are known: %Y %m %d %H %M %S and %%.
formatTime :: FormatTime t => TimeLocale -> String -> t -> String
formatTime _ format time = case timeParts time of
  (year, month, day, hour, minute, second) -> go format
    where
      go text = case text of
        '%' : c : rest -> directive c ++ go rest
        c : rest -> c : go rest
        [] -> []
      directive c = case c of
        'Y' -> show year
        'm' -> pad 2 (show month)
        'd' -> pad 2 (show day)
        'H' -> pad 2 (show hour)
        'M' -> pad 2 (show minute)
        'S' -> pad 2 (show second)
        '%' -> "%"
        _ -> interpreterTodo ("Data.Time.Format.formatTime: %" ++ [c])

foreign import prim "interpreterTodo" interpreterTodo :: String -> a
