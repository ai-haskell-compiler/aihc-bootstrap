module Data.Text.Foreign where

-- Of the package text's interface to C, the one function AIHC uses.

import qualified Data.ByteString as B
import Data.Text (Text (..))

-- The length of the text in bytes of UTF-8.
lengthWord8 :: Text -> Int
lengthWord8 (Text bytes) = B.length bytes
