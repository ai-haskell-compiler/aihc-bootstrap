module Data.Text.Array where

-- The array of a text in the package text: its bytes in UTF-8. Here a
-- text is a ByteString (Data.Text), which is the array. AIHC also asks,
-- with reallyUnsafePtrEquality#, whether two texts share their array. The
-- answer is always no, which is correct: the texts are then compared.

import Control.Monad.ST (ST, runST, unsafeIOToST)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word8)
import Interpreter.Array (MutableArray)
import qualified Interpreter.Array as A

data Array = ByteArray ByteString

unsafeIndex :: Array -> Int -> Word8
unsafeIndex (ByteArray bytes) = B.index bytes

-- An array that is being filled: one element for each byte.
newtype MArray s = MArray (MutableArray Word8)

new :: Int -> ST s (MArray s)
new count = unsafeIOToST (fmap MArray (A.new count 0))

unsafeWrite :: MArray s -> Int -> Word8 -> ST s ()
unsafeWrite (MArray array) i byte = unsafeIOToST (A.write array i byte)

-- Copies count bytes of an array to a place in an array being filled.
copyI :: Int -> MArray s -> Int -> Array -> Int -> ST s ()
copyI count (MArray target) at (ByteArray bytes) from =
  unsafeIOToST (mapM_ (\i -> A.write target (at + i) (B.index bytes (from + i))) [0 .. count - 1])

-- The array that the action fills.
run :: ST s (MArray s) -> Array
run action = runST (action >>= \(MArray array) -> pure (ByteArray (B.pack (A.toList array))))
