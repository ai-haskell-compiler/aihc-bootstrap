module Main where

import Data.Traversable (mapAccumM)

-- Numbers each element with a running total, and logs each step.
step :: Int -> Char -> IO (Int, (Int, Char))
step total c = do
  putStrLn ("at " ++ show total ++ ": " ++ [c])
  pure (total + fromEnum c - fromEnum 'a', (total, c))

main :: IO ()
main = do
  print =<< mapAccumM step 0 "abcd"
  print =<< mapAccumM step 5 (Just 'z')
  print (mapAccumM (\s x -> if x > 0 then Just (s + x, s) else Nothing) 0 [1, 2, 3 :: Int])
  print (mapAccumM (\s x -> if x > 0 then Just (s + x, s) else Nothing) 0 [1, -2, 3 :: Int])
