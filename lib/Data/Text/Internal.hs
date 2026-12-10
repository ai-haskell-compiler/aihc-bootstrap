module Data.Text.Internal (Text, pattern Text) where

-- The constructor of the package text, as a pattern: the array, the offset
-- and the length in bytes. See Data.Text.Array. A text that is built with
-- it is the bytes of that part of the array, which must be UTF-8.

import qualified Data.ByteString as B
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Array (Array (..))
import Data.Text.Encoding (encodeUtf8)

pattern Text :: Array -> Int -> Int -> Text
pattern Text array offset count <- (internals -> (array, offset, count))
  where
    Text (ByteArray bytes) offset count = T.Text (B.take count (B.drop offset bytes))

internals :: Text -> (Array, Int, Int)
internals text = let bytes = encodeUtf8 text in (ByteArray bytes, 0, B.length bytes)
