module Codec.Compression.Zstd where

-- zstd compresses the blobs of a remote build cache, which the bootstrap
-- does not have.

import Data.ByteString (ByteString)

data Decompress = Skip | Error String | Decompress ByteString

compress :: Int -> ByteString -> ByteString
compress _ _ = interpreterTodo "Codec.Compression.Zstd.compress"

decompress :: ByteString -> Decompress
decompress _ = interpreterTodo "Codec.Compression.Zstd.decompress"

decompressedSize :: ByteString -> Maybe Int
decompressedSize _ = interpreterTodo "Codec.Compression.Zstd.decompressedSize"

foreign import prim "interpreterTodo" interpreterTodo :: String -> a
