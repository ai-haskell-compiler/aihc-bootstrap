module Data.STRef where

import Control.Monad.ST (ST, unsafeIOToST)
import Data.IORef

newtype STRef s a = STRef (IORef a)

newSTRef :: a -> ST s (STRef s a)
newSTRef a = unsafeIOToST (fmap STRef (newIORef a))

readSTRef :: STRef s a -> ST s a
readSTRef (STRef ref) = unsafeIOToST (readIORef ref)

writeSTRef :: STRef s a -> a -> ST s ()
writeSTRef (STRef ref) a = unsafeIOToST (writeIORef ref a)

modifySTRef :: STRef s a -> (a -> a) -> ST s ()
modifySTRef (STRef ref) f = unsafeIOToST (modifyIORef ref f)

modifySTRef' :: STRef s a -> (a -> a) -> ST s ()
modifySTRef' (STRef ref) f = unsafeIOToST (modifyIORef' ref f)
