module Foreign.C.String where

import qualified Data.ByteString.Char8 as BS8
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr (..))

-- A C string is the bytes of the string: see Foreign.Ptr. A builtin that
-- takes one reads them.
type CString = Ptr CChar

-- Upstream encodes the string as the locale says. AIHC passes file paths,
-- which the interpreter takes to be ASCII.
withCString :: String -> (CString -> IO a) -> IO a
withCString string action = action (Ptr (BS8.pack string))
