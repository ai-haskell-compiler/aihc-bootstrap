module Foreign.C.Types where

-- The C types that a foreign import of AIHC passes. The interpreter's
-- builtins stand in for the C functions, so a C int is an Int.

newtype CInt = CInt Int
  deriving (Eq, Ord, Show)

instance Num CInt where
  (+) (CInt a) (CInt b) = CInt (a + b)
  (-) (CInt a) (CInt b) = CInt (a - b)
  (*) (CInt a) (CInt b) = CInt (a * b)
  negate (CInt a) = CInt (negate a)
  abs (CInt a) = CInt (abs a)
  signum (CInt a) = CInt (signum a)
  fromInteger n = CInt (fromInteger n)

newtype CChar = CChar Int
  deriving (Eq, Ord, Show)
