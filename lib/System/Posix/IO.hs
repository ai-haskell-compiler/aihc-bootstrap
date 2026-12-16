module System.Posix.IO where

-- The file descriptors of the standard handles. AIHC needs the one of
-- standard input to put the terminal of its REPL in raw mode.

newtype Fd = Fd Int
  deriving (Eq, Show)

stdInput :: Fd
stdInput = Fd 0

stdOutput :: Fd
stdOutput = Fd 1

stdError :: Fd
stdError = Fd 2
