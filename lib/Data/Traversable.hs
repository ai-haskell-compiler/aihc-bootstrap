module Data.Traversable (module Data.Traversable, module Prelude, forM) where

import Control.Monad (forM)

for :: (Traversable t, Applicative f) => t a -> (a -> f b) -> f (t b)
for container f = traverse f container

-- Goes through the structure from left to right with a state, in a monad.
mapAccumM :: (Monad m, Traversable t) => (s -> a -> m (s, b)) -> s -> t a -> m (s, t b)
mapAccumM f start structure = runStateM (traverse (\a -> StateM (\s -> f s a)) structure) start

newtype StateM m s a = StateM (s -> m (s, a))

runStateM :: StateM m s a -> s -> m (s, a)
runStateM (StateM run) = run

instance Monad m => Functor (StateM m s) where
  fmap f (StateM run) = StateM (\s -> run s >>= \(s', a) -> pure (s', f a))

instance Monad m => Applicative (StateM m s) where
  pure a = StateM (\s -> pure (s, a))
  StateM runF <*> StateM runA = StateM (\s -> runF s >>= \(s', f) -> runA s' >>= \(s'', a) -> pure (s'', f a))
