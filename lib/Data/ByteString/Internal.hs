module Data.ByteString.Internal where

-- A ByteString made by writing into its memory. A Ptr is not memory in the
-- interpreter (Foreign.Ptr), so this cannot be done. AIHC does it only to
-- load object files into its WebAssembly engine, for Template Haskell in
-- its sandbox, which the bootstrap does not use.

import Data.ByteString (ByteString)
import Data.Word (Word8)
import Foreign.Ptr (Ptr)

unsafeCreate :: Int -> (Ptr Word8 -> IO ()) -> ByteString
unsafeCreate _ _ = interpreterTodo "Data.ByteString.Internal.unsafeCreate"

foreign import prim "interpreterTodo" interpreterTodo :: String -> a
