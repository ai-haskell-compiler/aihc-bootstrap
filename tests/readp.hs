-- ReadP, as AIHC reads hpc's .tix and .mix files with it.

import Data.Char (isDigit, isSpace)
import GHC.Profiling.Eras (getUserEra, incrementUserEra)
import Text.ParserCombinators.ReadP qualified as P

token :: String -> P.ReadP ()
token text = P.skipSpaces >> () <$ P.string text

number :: P.ReadP Integer
number = P.skipSpaces >> read <$> P.munch1 isDigit

stringLiteral :: P.ReadP String
stringLiteral = P.skipSpaces >> P.readS_to_P reads

list :: P.ReadP a -> P.ReadP [a]
list element = do
  token "["
  elements <- P.sepBy element (token ",")
  token "]"
  pure elements

bool :: P.ReadP Bool
bool = P.choice [True <$ token "True", False <$ token "False"]

entry :: P.ReadP (String, Integer, [Integer])
entry = do
  token "Entry"
  name <- stringLiteral
  count <- number
  counts <- list number
  if length counts == fromInteger count then pure (name, count, counts) else P.pfail

stamped :: P.ReadP Integer
stamped = do
  _ <- P.manyTill (P.satisfy (const True)) (P.string "UTC")
  number

run :: P.ReadP a -> String -> [a]
run parser text = [result | (result, rest) <- P.readP_to_S (parser <* P.skipSpaces <* P.eof) text, all isSpace rest]

main :: IO ()
main = do
  print (run (list entry) " [ Entry \"a\" 2 [1, 2], Entry \"b\\\"c\" 0 [] ] ")
  print (run (list entry) "[Entry \"a\" 3 [1, 2]]")
  print (run (list bool) "[True,False , True]")
  print (run stamped "2026-12-18 10:00:00.5 UTC 42")
  print (run number "12x", run (list number) "[]", run (list number) "[1,]")
  print (P.readP_to_S (P.many (P.satisfy isDigit)) "12a")
  print (P.readP_to_S (P.munch isDigit) "12a", P.readP_to_S (P.string "ab" P.+++ P.string "b") "abc")
  era <- getUserEra
  era' <- incrementUserEra 1
  print (era, era')
