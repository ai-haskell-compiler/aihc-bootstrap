module Data.Sequence where

-- A sequence as a queue of two lists, with only what hsc2hs and AIHC use
-- of the package containers: the items at the front, in order, and those
-- at the back, last first. Adding at the end, and appending a short
-- sequence, take time in what is added; AIHC uses a sequence as a queue
-- of work, which it takes from the front and adds to with <>.

import qualified Data.List as List

data Seq a = Seq [a] [a]

toList :: Seq a -> [a]
toList (Seq front back) = front ++ List.reverse back

instance Show a => Show (Seq a) where
  showsPrec d items = showParen (d > 10) (showString "fromList " . shows (toList items))

instance Eq a => Eq (Seq a) where
  (==) a b = toList a == toList b

instance Functor Seq where
  fmap f (Seq front back) = Seq (map f front) (map f back)

instance Foldable Seq where
  foldr f start items = List.foldr f start (toList items)

instance Semigroup (Seq a) where
  (<>) (Seq front back) items = Seq front (List.reverse (toList items) ++ back)

instance Monoid (Seq a) where
  mempty = empty

data ViewL a = EmptyL | a :< Seq a

infixr 5 :<
infixl 5 |>

empty :: Seq a
empty = Seq [] []

singleton :: a -> Seq a
singleton a = Seq [a] []

fromList :: [a] -> Seq a
fromList items = Seq items []

(|>) :: Seq a -> a -> Seq a
(|>) (Seq front back) a = Seq front (a : back)

viewl :: Seq a -> ViewL a
viewl (Seq front back) = case front of
  a : rest -> a :< Seq rest back
  [] -> case List.reverse back of
    [] -> EmptyL
    a : rest -> a :< Seq rest []
