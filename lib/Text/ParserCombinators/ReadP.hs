module Text.ParserCombinators.ReadP where

-- ReadP of base, as a list of successes: a parser gives every way it can
-- read a prefix of the input, with the rest. Of upstream's functions, those
-- that AIHC uses (to read hpc's .tix and .mix files).

import Data.Char (isSpace)
import Text.Read (ReadS)

newtype ReadP a = R (String -> [(a, String)])

readP_to_S :: ReadP a -> ReadS a
readP_to_S (R parse) = parse

readS_to_P :: ReadS a -> ReadP a
readS_to_P = R

instance Functor ReadP where
  fmap f (R parse) = R (\input -> [(f a, rest) | (a, rest) <- parse input])

instance Applicative ReadP where
  pure a = R (\input -> [(a, input)])
  R pf <*> R pa = R (\input -> [(f a, rest') | (f, rest) <- pf input, (a, rest') <- pa rest])

instance Monad ReadP where
  R parse >>= k = R (\input -> concat [readP_to_S (k a) rest | (a, rest) <- parse input])

instance MonadFail ReadP where
  fail _ = pfail

pfail :: ReadP a
pfail = R (const [])

-- Every way of either parser.
(+++) :: ReadP a -> ReadP a -> ReadP a
R p +++ R q = R (\input -> p input ++ q input)

infixr 5 +++

choice :: [ReadP a] -> ReadP a
choice = foldr (+++) pfail

get :: ReadP Char
get = R (\input -> case input of
  c : rest -> [(c, rest)]
  [] -> [])

satisfy :: (Char -> Bool) -> ReadP Char
satisfy p = do
  c <- get
  if p c then pure c else pfail

char :: Char -> ReadP Char
char c = satisfy (== c)

string :: String -> ReadP String
string s = R (\input -> case splitAt (length s) input of
  (prefix, rest) | prefix == s -> [(s, rest)]
  _ -> [])

eof :: ReadP ()
eof = R (\input -> if null input then [((), input)] else [])

-- The longest prefix whose characters all satisfy p: one way only.
munch :: (Char -> Bool) -> ReadP String
munch p = R (\input -> [span p input])

munch1 :: (Char -> Bool) -> ReadP String
munch1 p = do
  s <- munch p
  if null s then pfail else pure s

skipSpaces :: ReadP ()
skipSpaces = () <$ munch isSpace

many :: ReadP a -> ReadP [a]
many p = pure [] +++ many1 p

many1 :: ReadP a -> ReadP [a]
many1 p = (:) <$> p <*> many p

sepBy :: ReadP a -> ReadP sep -> ReadP [a]
sepBy p sep = sepBy1 p sep +++ pure []

sepBy1 :: ReadP a -> ReadP sep -> ReadP [a]
sepBy1 p sep = (:) <$> p <*> many (sep >> p)

-- p, as many times as it takes for end to succeed.
manyTill :: ReadP a -> ReadP end -> ReadP [a]
manyTill p end = go
  where
    go = ([] <$ end) +++ ((:) <$> p <*> go)
