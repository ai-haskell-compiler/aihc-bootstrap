module System.Posix.Terminal where

-- The settings of a terminal. Only AIHC's REPL changes them, which the
-- bootstrap does not run.

import System.Posix.IO (Fd)

data TerminalAttributes = TerminalAttributes

data TerminalMode
  = ProcessInput
  | EnableEcho
  | KeyboardInterrupts
  | ExtendedFunctions
  | StartStopOutput

data TerminalState = Immediately | WhenDrained | WhenFlushed

getTerminalAttributes :: Fd -> IO TerminalAttributes
getTerminalAttributes _ = interpreterTodo "System.Posix.Terminal.getTerminalAttributes"

setTerminalAttributes :: Fd -> TerminalAttributes -> TerminalState -> IO ()
setTerminalAttributes _ _ _ = interpreterTodo "System.Posix.Terminal.setTerminalAttributes"

withoutMode :: TerminalAttributes -> TerminalMode -> TerminalAttributes
withoutMode attributes _ = attributes

withMinInput :: TerminalAttributes -> Int -> TerminalAttributes
withMinInput attributes _ = attributes

withTime :: TerminalAttributes -> Int -> TerminalAttributes
withTime attributes _ = attributes

foreign import prim "interpreterTodo" interpreterTodo :: String -> a
