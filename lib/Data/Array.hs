module Data.Array
  ( Array (..),
    rangeSize,
    array,
    listArray,
    accumArray,
    (!),
    bounds,
    indices,
    elems,
    assocs,
  )
where

-- The functions of Data.Array.IArray for Array alone, as upstream has them.

import Data.Array.IArray (Array (..), rangeSize)
import qualified Data.Array.IArray as I

infixl 9 !

array :: Enum i => (i, i) -> [(i, e)] -> Array i e
array = I.array

listArray :: Enum i => (i, i) -> [e] -> Array i e
listArray = I.listArray

accumArray :: Enum i => (e -> b -> e) -> e -> (i, i) -> [(i, b)] -> Array i e
accumArray = I.accumArray

(!) :: Enum i => Array i e -> i -> e
(!) = (I.!)

bounds :: Array i e -> (i, i)
bounds = I.bounds

indices :: Enum i => Array i e -> [i]
indices = I.indices

elems :: Array i e -> [e]
elems = I.elems

assocs :: Enum i => Array i e -> [(i, e)]
assocs = I.assocs
