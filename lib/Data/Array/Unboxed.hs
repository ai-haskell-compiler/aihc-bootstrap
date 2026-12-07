module Data.Array.Unboxed (UArray, module Data.Array.IArray) where

-- Nothing is unboxed in the interpreter: an unboxed array has the fields
-- of GHC's own (Data.Array.Base), and its elements are those of any array.

import Data.Array.Base (UArray (..))
import Data.Array.IArray
