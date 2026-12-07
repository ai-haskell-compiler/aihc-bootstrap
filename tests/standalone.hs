{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving #-}

-- Instances that are derived apart from their types, as AIHC's parser
-- derives Data, Generic and NFData for its syntax tree.
module Main where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.DeepSeq (NFData, rnf)
import Data.Data (Data, gmapQ, gmapT)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Typeable (cast)
import GHC.Generics (Generic)
import GHC.Read (expectP, readField)
import Text.Read (Lexeme (..), Read (..), parens, prec, readMaybe, reset)

data Colour = Red | Green | Blue

data Tree a = Leaf | Node (Tree a) a (Tree a)

data Pair a b = Pair a b

newtype Count = Count Int

deriving instance Eq Colour

deriving instance Ord Colour

deriving stock instance Show Colour

deriving instance Enum Colour

deriving instance Bounded Colour

deriving instance (Eq a) => Eq (Tree a)

deriving instance (Show a) => Show (Tree a)

deriving instance Functor Tree

deriving instance Foldable Tree

deriving instance (Show a, Show b) => Show (Pair a b)

deriving instance (Eq a, Eq b) => Eq (Pair a b)

deriving instance Data Colour

deriving instance (Data a) => Data (Tree a)

deriving instance Generic (Tree a)

deriving anyclass instance (NFData a) => NFData (Tree a)

deriving newtype instance Num Count

deriving newtype instance Show Count

deriving instance Eq Count

-- A record whose Read instance is written by hand, as that of AIHC's
-- names is.
data Point = Point {px :: Int, py :: Int}
  deriving (Show)

instance Read Point where
  readPrec =
    parens $
      prec 11 $ do
        expectP (Ident "Point")
        expectP (Punc "{")
        x <- readField "px" (reset readPrec)
        expectP (Punc ",")
        y <- readField "py" (reset readPrec)
        expectP (Punc "}")
        pure (Point x y)

tree :: Tree Int
tree = Node (Node Leaf 1 Leaf) 2 (Node Leaf 3 Leaf)

increment :: (Data d) => d -> d
increment d = case cast d of
  Just n -> maybe d id (cast (n + 1 :: Int))
  Nothing -> gmapT increment d

main :: IO ()
main = do
  print ([minBound .. maxBound :: Colour], Red < Blue, Green == Green, succ Red)
  print (tree, fmap (* 2) tree == tree, sum tree, length tree)
  print (Pair 'a' Red, Pair 1 "x" == Pair (1 :: Int) "x")
  print (increment tree, length (gmapQ (const ()) tree), length (gmapQ (const ()) Blue))
  print (rnf tree, Count 2 + Count 3, Count 1 == Count 1)
  print (readMaybe "Point {px = 1, py = -2}" :: Maybe Point, readMaybe " ( Point{px=3,py=4} ) " :: Maybe Point)
  print (readMaybe "Point {px = 1}" :: Maybe Point, readMaybe "Just (Point {px = 5, py = 6})" :: Maybe (Maybe Point))

  -- A thread that is waited for.
  done <- newEmptyMVar
  _ <- forkIO (putMVar done "forked")
  takeMVar done >>= putStrLn

  -- Containers
  let m = Map.fromList [(k, k * k) | k <- [1 .. 6 :: Int]]
  print (Map.mapAccum (\total a -> (total + a, total)) 0 m)
  print (Map.mapAccumWithKey (\total k a -> (total + k, a - total)) 0 m)
  print (Map.takeWhileAntitone (< 3) m, Map.dropWhileAntitone (< 5) m)
  let s = Set.fromList "bootstrap"
  print (Set.takeWhileAntitone (< 'p') s, Set.dropWhileAntitone (< 'p') s, Set.split 'p' s, Set.split 'c' s)
  let left = IntMap.fromList [(1, "a"), (2, "b"), (3, "c")]
      right = IntMap.fromList [(2, "B"), (3, "c"), (4, "D")]
      same = IntMap.mergeWithKey (\_ a b -> if a == b then Just a else Nothing)
  print (same (const IntMap.empty) (const IntMap.empty) left right)
  print (same id id left right, same (IntMap.map (++ "!")) (IntMap.filter (/= "D")) left right)
