{-# LANGUAGE DeriveDataTypeable, RankNTypes, ScopedTypeVariables, TypeApplications #-}
-- A parameter that works at every type, in a function with guards or with
-- several clauses, as gmapM in Aihc.Th.Walk.
module Main where

import Data.Data (Data, eqT)
import qualified Data.Data as Data
import Data.Maybe (isJust)

data Node = Node String Int [Node] deriving (Data, Show)

gmapM :: forall value m. (Data value, Monad m) => (forall field. (Data field) => field -> m field) -> value -> m value
gmapM visit value
  | isString value = pure value
  | otherwise = Data.gmapM visit value

isString :: forall value. (Data value) => value -> Bool
isString _ = isJust (eqT @value @String)

bump :: forall a. Data a => a -> Maybe a
bump x = case eqT @a @Int of
  Just _ -> fmap (fromJust' . Data.cast . (+ (1 :: Int))) (Data.cast x)
  Nothing -> gmapM bump x
  where
    fromJust' (Just y) = y
    fromJust' Nothing = x

-- Several clauses, each with the parameter under a name of its own.
twice :: Bool -> (forall t. [t] -> [t]) -> ([Int], String)
twice False f = (f [1, 2, 3], f "abc")
twice True g = (g (g [1, 2, 3]), g (g "abc"))

main :: IO ()
main = do
  print (gmapM bump (Node "a" 1 [Node "b" 2 []]))
  print (bump (Just (1 :: Int), [Node "c" 3 []]))
  print (gmapM (\x -> Just x) "leaf")
  print (twice False reverse)
  print (twice True (take 2))
