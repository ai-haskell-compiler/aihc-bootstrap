module GHC.Read (module GHC.Read, module Text.Read) where

-- The pieces of a Read instance of a record that is written by hand.

import Text.Read

-- Reads the lexeme, and nothing else.
expectP :: Lexeme -> ReadPrec ()
expectP lexeme = lexP >>= \found -> if found == lexeme then pure () else pfail

-- name = value, the field of a record.
readField :: String -> ReadPrec a -> ReadPrec a
readField name reader = expectP (Ident name) >> expectP (Punc "=") >> reader
