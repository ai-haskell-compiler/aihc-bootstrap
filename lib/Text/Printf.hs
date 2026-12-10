module Text.Printf where

-- printf, for a result that is a String. Of upstream's formats, these are
-- known: %d %x %s %c and %%, with a width and the flags 0 and -.

import Numeric (showHex)

-- A value to format: a number or a string.
data UPrintf = UInteger Integer | UString String | UChar Char

class PrintfArg a where
  formatArg :: a -> UPrintf

instance PrintfArg Int where
  formatArg n = UInteger (toInteger n)

instance PrintfArg Integer where
  formatArg = UInteger

instance PrintfArg Char where
  formatArg = UChar

instance IsChar c => PrintfArg [c] where
  formatArg s = UString (map toChar s)

class IsChar c where
  toChar :: c -> Char
  fromChar :: Char -> c

instance IsChar Char where
  toChar c = c
  fromChar c = c

class PrintfType r where
  -- The format and the values so far, the last one first.
  collect :: String -> [UPrintf] -> r

instance IsChar c => PrintfType [c] where
  collect format values = map fromChar (render format (reverse values))

instance (PrintfArg a, PrintfType r) => PrintfType (a -> r) where
  collect format values = \a -> collect format (formatArg a : values)

printf :: PrintfType r => String -> r
printf format = collect format []

render :: String -> [UPrintf] -> String
render format values = case format of
  [] -> []
  '%' : '%' : rest -> '%' : render rest values
  '%' : rest ->
    let (flags, afterFlags) = span (`elem` "0-") rest
        (digits, afterWidth) = span (`elem` "0123456789") afterFlags
        width = if null digits then 0 else read digits
     in case (afterWidth, values) of
          (c : more, value : others) -> padded flags width (conversion c value) ++ render more others
          _ -> error ("printf: bad format " ++ format)
  c : rest -> c : render rest values

padded :: String -> Int -> String -> String
padded flags width text
  | length text >= width = text
  | '-' `elem` flags = text ++ replicate (width - length text) ' '
  | '0' `elem` flags = case text of
      '-' : digits -> '-' : replicate (width - length text) '0' ++ digits
      _ -> replicate (width - length text) '0' ++ text
  | otherwise = replicate (width - length text) ' ' ++ text

conversion :: Char -> UPrintf -> String
conversion c value = case (c, value) of
  ('d', UInteger n) -> show n
  ('x', UInteger n) -> if n < 0 then '-' : showHex (negate n) "" else showHex n ""
  ('s', UString s) -> s
  ('c', UChar ch) -> [ch]
  ('v', UInteger n) -> show n
  _ -> error ("printf: bad conversion %" ++ [c])
