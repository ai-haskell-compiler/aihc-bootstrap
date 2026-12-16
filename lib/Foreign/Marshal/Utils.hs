module Foreign.Marshal.Utils where

-- Writing to memory: see Data.ByteString.Internal.

import Data.Word (Word8)
import Foreign.Ptr (Ptr)

copyBytes :: Ptr a -> Ptr a -> Int -> IO ()
copyBytes _ _ _ = interpreterTodo "Foreign.Marshal.Utils.copyBytes"

fillBytes :: Ptr a -> Word8 -> Int -> IO ()
fillBytes _ _ _ = interpreterTodo "Foreign.Marshal.Utils.fillBytes"

foreign import prim "interpreterTodo" interpreterTodo :: String -> a
