{-# LANGUAGE GADTs, ScopedTypeVariables, TypeApplications #-}
-- One equation with a pattern guard on eqT for each of several types, as
-- AIHC's Aihc.Th.Convert has: each guard knows only its own type.
module Main where

import Control.Exception
import qualified Data.Map as Map
import Data.Typeable (Typeable, eqT, (:~:) (Refl))

data Box = Box {boxSize :: Int, boxName :: String}

data Pair = Pair {first :: Bool, second :: Char}

data Odd = Odd Int deriving (Show)

instance Exception Odd

describe :: forall a. Typeable a => a -> String
describe value
  | Just Refl <- eqT @a @Box =
      let size = boxSize value + 1
       in boxName value ++ " " ++ show size
  | Just Refl <- eqT @a @Pair = show (not (first value), second value)
  | Just Refl <- eqT @a @Int = show (value * 2)
  | otherwise = "something else"

main :: IO ()
main = do
  putStrLn (describe (Box 41 "box"))
  putStrLn (describe (Pair True 'x'))
  putStrLn (describe (21 :: Int))
  putStrLn (describe "text")
  print (Map.toAscList (Map.takeWhileAntitone (< 3) (Map.fromList [(n, show n) | n <- [1 .. 5 :: Int]])))
  print (Map.toAscList (Map.takeWhileAntitone (< 0) (Map.fromList [(1 :: Int, 'a')])))
  let (below, above) = Map.split 3 (Map.fromList [(n, n * n) | n <- [1 .. 5 :: Int]])
  print (Map.toAscList below, Map.toAscList above, Map.split 9 (Map.empty :: Map.Map Int Int) == (Map.empty, Map.empty))
  let handlers = [Handler (\(ErrorCall message) -> pure ("error: " ++ message)), Handler (\(Odd n) -> pure ("odd: " ++ show n))]
  r1 <- (evaluate (error "boom") >> pure "none") `catches` handlers
  putStrLn r1
  r2 <- (throwIO (Odd 3) >> pure "none") `catches` handlers
  putStrLn r2
  r3 <- pure "fine" `catches` handlers
  putStrLn r3
  r4 <- try ((ioError (userError "io") >> pure "none") `catches` handlers) :: IO (Either IOException String)
  putStrLn (either (\e -> "rethrown: " ++ show e) id r4)
