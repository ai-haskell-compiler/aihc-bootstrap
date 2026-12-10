module Data.Monoid.Monus where

-- The class Monus of the package monoid-subclasses, which monoidmap's
-- monus needs, with its instance for sets (and so for IntSet).

import Data.Set (Set)
import qualified Data.Set as Set

class Monoid m => Monus m where
  -- What is left of the first after taking away what it has in common with
  -- the second.
  (<\>) :: m -> m -> m

instance Ord a => Monus (Set a) where
  a <\> b = Set.difference a b
