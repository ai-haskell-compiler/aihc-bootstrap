module Data.Text.Array where

-- The array of a text in the package text: its bytes in UTF-8. Here a
-- text is a ByteString (Data.Text), which is the array. AIHC also asks,
-- with reallyUnsafePtrEquality#, whether two texts share their array. The
-- answer is always no, which is correct: the texts are then compared.

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word8)

data Array = ByteArray ByteString

unsafeIndex :: Array -> Int -> Word8
unsafeIndex (ByteArray bytes) = B.index bytes
