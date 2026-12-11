module Main where

import Text.Printf (printf)

main :: IO ()
main = do
  putStrLn (printf "\\u%04x" (7 :: Int))
  putStrLn (printf "[%d|%5d|%-5d|%05d|%x|%%]" (42 :: Int) (-7 :: Int) (3 :: Int) (-12 :: Int) (255 :: Int))
  putStrLn (printf "%c and %s" 'x' "text")
  putStrLn (printf "%d of %d" (1 :: Integer) (2 :: Integer))
