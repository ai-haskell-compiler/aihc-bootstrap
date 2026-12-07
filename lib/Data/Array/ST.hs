module Data.Array.ST where

-- Arrays that are changed in place, in ST. Upstream these functions work
-- for several kinds of array in several monads; AIHC uses the unboxed kind
-- in ST, and nothing is unboxed here. An STUArray has the fields of GHC's
-- own (Data.Array.Base): its bounds, its number of elements and its
-- elements.

import Control.Monad.ST (ST, unsafeIOToST)
import Data.Array.IArray (IArray (..), rangeSize, position)
import Interpreter.Array (MutableArray)
import qualified Interpreter.Array as A

data STUArray s i e = STUArray i i Int (MutableArray e)

type STArray = STUArray

fromElements :: Enum i => (i, i) -> MutableArray e -> STUArray s i e
fromElements (low, high) elements = STUArray low high (rangeSize (low, high)) elements

newArray :: Enum i => (i, i) -> e -> ST s (STUArray s i e)
newArray limits initial = unsafeIOToST (fmap (fromElements limits) (A.new (rangeSize limits) initial))

newArray_ :: Enum i => (i, i) -> ST s (STUArray s i e)
newArray_ limits = newArray limits A.uninitialised

newListArray :: Enum i => (i, i) -> [e] -> ST s (STUArray s i e)
newListArray limits list = unsafeIOToST (pure (fromElements limits (A.fromListN (rangeSize limits) list)))

readArray :: Enum i => STUArray s i e -> i -> ST s e
readArray (STUArray low high _ elements) i = unsafeIOToST (A.read elements (position (low, high) i))

writeArray :: Enum i => STUArray s i e -> i -> e -> ST s ()
writeArray (STUArray low high _ elements) i e = unsafeIOToST (A.write elements (position (low, high) i) e)

modifyArray :: Enum i => STUArray s i e -> i -> (e -> e) -> ST s ()
modifyArray array i f = readArray array i >>= \e -> writeArray array i (f e)

getBounds :: STUArray s i e -> ST s (i, i)
getBounds (STUArray low high _ _) = pure (low, high)

getNumElements :: STUArray s i e -> ST s Int
getNumElements (STUArray _ _ _ elements) = pure (A.length elements)

getElems :: STUArray s i e -> ST s [e]
getElems (STUArray _ _ _ elements) = unsafeIOToST (mapM (A.read elements) [0 .. A.length elements - 1])

-- A copy that is not changed any more.
freeze :: IArray a => STUArray s i e -> ST s (a i e)
freeze (STUArray low high count elements) =
  unsafeIOToST (fmap (fromParts low high count) (A.clone elements 0 (A.length elements)))

thaw :: IArray a => a i e -> ST s (STUArray s i e)
thaw a = case limitsOf a of
  (low, high) -> unsafeIOToST (fmap (STUArray low high (A.length (elementsOf a)))
    (A.clone (elementsOf a) 0 (A.length (elementsOf a))))

-- The same elements, on the promise that they are not changed any more.
unsafeFreeze :: IArray a => STUArray s i e -> ST s (a i e)
unsafeFreeze (STUArray low high count elements) = pure (fromParts low high count elements)

unsafeThaw :: IArray a => a i e -> ST s (STUArray s i e)
unsafeThaw a = case limitsOf a of
  (low, high) -> pure (STUArray low high (A.length (elementsOf a)) (elementsOf a))
