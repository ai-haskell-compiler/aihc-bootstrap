module Data.Array.IArray where

-- An array is its bounds, its number of elements and its elements, the
-- fields of GHC's own (GHC.Arr).
--
-- Upstream indexes with the class Ix. AIHC only indexes with Int, so here
-- an index is anything that can be enumerated: the element at index i is
-- the one at position fromEnum i - fromEnum low.
--
-- These functions work for every array of the class IArray, as upstream's
-- of this module; those of Data.Array work for Array alone. Here an array
-- of the class is one with the four fields of Array: that, and the unboxed
-- array, UArray (lib/Data/Array/Base.hs).

import Interpreter.Array (MutableArray)
import qualified Interpreter.Array as A
import System.IO.Unsafe (unsafePerformIO)

infixl 9 !

data Array i e = Array i i Int (MutableArray e)

class IArray a where
  -- An array from its four fields.
  fromParts :: i -> i -> Int -> MutableArray e -> a i e
  -- The bounds and the elements of an array.
  limitsOf :: a i e -> (i, i)
  elementsOf :: a i e -> MutableArray e

instance IArray Array where
  fromParts = Array
  limitsOf (Array low high _ _) = (low, high)
  elementsOf (Array _ _ _ elements) = elements

-- How many elements an array with those bounds has.
rangeSize :: Enum i => (i, i) -> Int
rangeSize (low, high) = max 0 (fromEnum high - fromEnum low + 1)

position :: Enum i => (i, i) -> i -> Int
position (low, _) i = fromEnum i - fromEnum low

fromLimits :: (IArray a, Enum i) => (i, i) -> MutableArray e -> a i e
fromLimits (low, high) elements = fromParts low high (rangeSize (low, high)) elements

array :: (IArray a, Enum i) => (i, i) -> [(i, e)] -> a i e
array limits associations = accumArray (\_ e -> e) A.uninitialised limits associations

listArray :: (IArray a, Enum i) => (i, i) -> [e] -> a i e
listArray limits list = fromLimits limits (A.fromListN (rangeSize limits) list)

-- Every index starts at `initial`; then each (index, value) of the list is
-- combined into the element at its index, in the order of the list.
accumArray :: (IArray a, Enum i) => (e -> b -> e) -> e -> (i, i) -> [(i, b)] -> a i e
accumArray combine initial limits associations = unsafePerformIO (do
  elements <- A.new (rangeSize limits) initial
  mapM_
    (\(i, b) -> A.read elements (position limits i) >>= \e -> A.write elements (position limits i) (combine e b))
    associations
  pure (fromLimits limits elements))

(!) :: (IArray a, Enum i) => a i e -> i -> e
(!) a i = A.index (elementsOf a) (position (limitsOf a) i)

bounds :: IArray a => a i e -> (i, i)
bounds = limitsOf

indices :: (IArray a, Enum i) => a i e -> [i]
indices a = case limitsOf a of
  (low, high) -> [low .. high]

elems :: IArray a => a i e -> [e]
elems a = A.toList (elementsOf a)

assocs :: (IArray a, Enum i) => a i e -> [(i, e)]
assocs a = zip (indices a) (elems a)

instance Functor (Array i) where
  fmap f (Array low high count elements) =
    Array low high count (A.fromListN (A.length elements) (map f (A.toList elements)))
