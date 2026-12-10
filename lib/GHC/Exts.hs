{-# LANGUAGE MagicHash #-}

module GHC.Exts (module GHC.Exts, Int) where

-- GHC's unboxed types and primitive operations, as far as AIHC uses them.
-- Nothing is unboxed in the interpreter: an Int# is an Int, I# is nothing
-- (src/parse.c), and an unboxed tuple is a tuple (src/lexer.c).
--
-- State# s is the world token of IO (lib/Prelude.hs). An operation in ST
-- forces the token it gets before it has its effect, and the token it
-- gives back is forced before the next one starts (lib/Control/Monad/ST.hs),
-- so the effects happen in order.
--
-- A byte array holds Ints only: an array of n bytes is an array of n / 8
-- Ints, read and written by the index of the Int.

import Interpreter.Array (MutableArray)
import qualified Interpreter.Array as A

type Int# = Int

type State# s = World

type MutableByteArray# s = MutableArray Int

type ByteArray# = MutableArray Int

type Array# e = MutableArray e

-- Runs an IO action as a step that gets and gives a token.
runIO# :: IO a -> State# s -> (State# s, a)
runIO# (IO action) state = seq state (case action state of
  IOResult a -> (state, a))

infixl 7 *#

infixl 6 +#, -#

(*#) :: Int# -> Int# -> Int#
(*#) = (*)

(+#) :: Int# -> Int# -> Int#
(+#) = (+)

(-#) :: Int# -> Int# -> Int#
(-#) = (-)

newByteArray# :: Int# -> State# s -> (State# s, MutableByteArray# s)
newByteArray# bytes = runIO# (A.new ((bytes + 7) `quot` 8) 0)

readIntArray# :: MutableByteArray# s -> Int# -> State# s -> (State# s, Int#)
readIntArray# array index = runIO# (A.read array index)

writeIntArray# :: MutableByteArray# s -> Int# -> Int# -> State# s -> State# s
writeIntArray# array index element state = case runIO# (A.write array index element) state of
  (state', _) -> state'

-- Sets count bytes from offset to the byte. AIHC sets whole Ints, so the
-- offset and the count are multiples of 8, and each Int gets the byte in
-- each of its 8 bytes.
setByteArray# :: MutableByteArray# s -> Int# -> Int# -> Int# -> State# s -> State# s
setByteArray# array offset count byte state =
  case runIO# (mapM_ (\i -> A.write array i element) [offset `quot` 8 .. (offset + count) `quot` 8 - 1]) state of
    (state', _) -> state'
  where
    repeated = sum [toInteger (byte `mod` 256) * 256 ^ k | k <- [0 .. 7 :: Int]]
    element = fromInteger (if repeated >= 2 ^ (63 :: Int) then repeated - 2 ^ (64 :: Int) else repeated)

unsafeFreezeByteArray# :: MutableByteArray# s -> State# s -> (State# s, ByteArray#)
unsafeFreezeByteArray# array state = seq state (state, array)

indexIntArray# :: ByteArray# -> Int# -> Int#
indexIntArray# = A.index

-- Upstream gives the element in an unboxed tuple of one, which is the
-- element here.
indexArray# :: Array# e -> Int# -> e
indexArray# = A.index

-- Two names AIHC uses to ask whether two values are the same object in
-- memory, as a shortcut before comparing them. Saying no is always a
-- correct answer: the comparison is then done in full.

reallyUnsafePtrEquality# :: a -> a -> Bool
reallyUnsafePtrEquality# _ _ = False

isTrue# :: Bool -> Bool
isTrue# b = b
