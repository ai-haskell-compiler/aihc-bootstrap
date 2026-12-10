module Crypto.Hash.SHA256 where

-- SHA-256 (src/sha256.c). A context is the pieces given so far: the hash
-- is computed when it is asked for.

import Data.Bits (xor)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Prelude hiding (init)

newtype Ctx = Ctx [ByteString]

-- The 32 bytes of the hash.
foreign import prim "sha256" hash :: ByteString -> ByteString

-- Lazy byte strings are strict ones here (Data.ByteString.Lazy).
hashlazy :: ByteString -> ByteString
hashlazy = hash

init :: Ctx
init = Ctx []

update :: Ctx -> ByteString -> Ctx
update (Ctx pieces) bytes = Ctx (bytes : pieces)

updates :: Ctx -> [ByteString] -> Ctx
updates = foldl update

finalize :: Ctx -> ByteString
finalize (Ctx pieces) = hash (B.concat (reverse pieces))

-- HMAC-SHA-256 (RFC 2104) of a message with a key.
hmac :: ByteString -> ByteString -> ByteString
hmac secret message =
  let short = if B.length secret > 64 then hash secret else secret
      key = short <> B.replicate (64 - B.length short) 0
      pad byte = B.map (xor byte) key
   in hash (pad 0x5c <> hash (pad 0x36 <> message))
