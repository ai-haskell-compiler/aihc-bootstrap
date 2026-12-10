module Main where

-- A foreign import of a C function of AIHC, which the interpreter has as a
-- builtin. GHC cannot run this without AIHC's C file, so the expected
-- output was written by hand: the interpreter cannot clone a file, and
-- answers 1 as AIHC's C function does where it cannot.

import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))

foreign import ccall unsafe "aihc_clone_file"
  c_aihc_clone_file :: CString -> CString -> IO CInt

main :: IO ()
main = do
  result <- withCString "tests/ccall.hs" $ \source -> withCString "build/ccall-clone" $ \destination -> c_aihc_clone_file source destination
  print (result /= 0, result == 1)
