module Data.Array.Base (module Data.Array.Base, module Data.Array.IArray, module Data.Array.ST) where

-- The constructors of the arrays, with the fields of upstream's: the
-- bounds, the number of elements and the elements.

import Data.Array.IArray
import Data.Array.ST
import Interpreter.Array (MutableArray)

data UArray i e = UArray i i Int (MutableArray e)

instance IArray UArray where
  fromParts = UArray
  limitsOf (UArray low high _ _) = (low, high)
  elementsOf (UArray _ _ _ elements) = elements
