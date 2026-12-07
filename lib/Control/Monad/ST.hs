{-# LANGUAGE MagicHash #-}

module Control.Monad.ST where

-- ST as upstream has it: a function from a token to a token and a result
-- (lib/GHC/Exts.hs), so that code with GHC's primitive operations can make
-- its own steps (GHC.ST's constructor). Its effects cannot be seen from
-- outside; the interpreter does not check that, so runST takes any ST
-- action.

import GHC.Exts (State#, runIO#)
import System.IO.Unsafe (realWorld)

newtype ST s a = ST (State# s -> (State# s, a))

data RealWorld

instance Functor (ST s) where
  fmap f (ST action) = ST (\state -> case action state of
    (state', a) -> (state', f a))

instance Applicative (ST s) where
  pure a = ST (\state -> (state, a))
  (<*>) function argument = function >>= \f -> fmap f argument

-- The token of a step is forced before the next step starts: that is
-- when the step has its effect.
instance Monad (ST s) where
  (>>=) (ST action) next = ST (\state -> case action state of
    (state', a) -> seq state' (case next a of
      ST continue -> continue state'))

runST :: ST s a -> a
runST (ST action) = case action realWorld of
  (state, a) -> seq state a

stToIO :: ST RealWorld a -> IO a
stToIO (ST action) = IO (\world -> case action world of
  (state, a) -> seq state (IOResult a))

unsafeIOToST :: IO a -> ST s a
unsafeIOToST action = ST (runIO# action)
