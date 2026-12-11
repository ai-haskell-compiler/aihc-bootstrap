{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- GHC's primitive operations as AIHC's register allocator uses them
-- (Aihc.Lir.Flat): ST with its constructor, byte arrays of Ints, the
-- fields of the arrays, I#, unboxed tuples and literals.

import Control.Monad (when)
import Control.Monad.ST (ST, runST)
import Data.Array.Base (STUArray (..), UArray (..))
import Data.Array.Unboxed (Array, elems, listArray)
import Data.STRef (newSTRef, readSTRef, writeSTRef)
import GHC.Arr qualified as Arr
import GHC.Exts (Int (..), indexArray#, indexIntArray#, newByteArray#, readIntArray#, setByteArray#, unsafeFreezeByteArray#, writeIntArray#, (*#))
import GHC.ST (ST (..))

boxedAt :: Array Int e -> Int -> e
boxedAt (Arr.Array _ _ size array) index@(I# index#) =
  checkIndex index size (case indexArray# array index# of (# element #) -> element)

checkIndex :: Int -> Int -> a -> a
checkIndex index size answer
  | index >= 0 && index < size = answer
  | otherwise = error ("index " <> show index <> " is outside " <> show size)

newInts :: Int -> Int -> ST s (STUArray s Int Int)
newInts size value = do
  let !count@(I# count#) = max 0 size
  array <- ST $ \state -> case newByteArray# (count# *# 8#) state of
    (# state', bytes #) -> (# state', STUArray 0 (count - 1) count bytes #)
  forUpTo count (\index -> writeInt array index value)
  pure array

-- Sets each byte of an array of integers to the same value, as
-- Aihc.Lir.Flat does to start an array at 0 or -1.
fillBytes :: STUArray s Int Int -> Int -> ST s ()
fillBytes (STUArray _ _ (I# count#) bytes) (I# byte#) =
  ST $ \state -> case setByteArray# bytes 0# (count# *# 8#) byte# state of
    state' -> (# state', () #)

filled :: Int -> [Int]
filled byte = elems (runST (newInts 3 7 >>= \array -> fillBytes array byte >> freezeInts array))

readInt :: STUArray s Int Int -> Int -> ST s Int
readInt (STUArray _ _ size bytes) index@(I# index#) =
  checkIndex index size $ ST $ \state -> case readIntArray# bytes index# state of
    (# state', element #) -> (# state', I# element #)

writeInt :: STUArray s Int Int -> Int -> Int -> ST s ()
writeInt (STUArray _ _ size bytes) index@(I# index#) (I# element) =
  checkIndex index size $ ST $ \state -> case writeIntArray# bytes index# element state of
    state' -> (# state', () #)

freezeInts :: STUArray s Int Int -> ST s (UArray Int Int)
freezeInts (STUArray low high size bytes) = ST $ \state -> case unsafeFreezeByteArray# bytes state of
  (# state', frozen #) -> (# state', UArray low high size frozen #)

(!) :: UArray Int Int -> Int -> Int
(!) (UArray _ _ size bytes) index@(I# index#) = checkIndex index size (I# (indexIntArray# bytes index#))

lengthOf :: UArray Int Int -> Int
lengthOf (UArray _ _ size _) = size

forUpTo :: Int -> (Int -> ST s ()) -> ST s ()
forUpTo limit act = go 0
  where
    go index = when (index < limit) (act index >> go (index + 1))

-- The sums of the numbers below each index, in place.
sums :: Int -> UArray Int Int
sums count = runST $ do
  array <- newInts count 0
  forUpTo count (\index -> writeInt array index index)
  forUpTo (count - 1) (\index -> do
    here <- readInt array index
    next <- readInt array (index + 1)
    writeInt array (index + 1) (here + next))
  total <- newSTRef (0 :: Int)
  forUpTo count (\index -> readInt array index >>= \value -> readSTRef total >>= writeSTRef total . max value)
  biggest <- readSTRef total
  writeInt array 0 biggest
  freezeInts array

main :: IO ()
main = do
  let boxed = listArray (0, 2) ["zero", "one", "two"] :: Array Int String
  print (map (boxedAt boxed) [2, 1, 0])
  let summed = sums 6
  print (lengthOf summed, map (summed !) [0 .. 5])
  print (elems summed)
  let table = listArray (0, 3) [7, 8, 9, 10] :: UArray Int Int
  print (table ! 2, elems table)
  print (I# 41# + 1, case 5 of I# n -> I# (n *# 2#))
  print (filled 0, filled 255, filled 1, filled 128)
