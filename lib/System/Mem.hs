module System.Mem where

-- The interpreter collects garbage when it needs to; asking it to do so
-- now does nothing.

performMajorGC :: IO ()
performMajorGC = pure ()

performGC :: IO ()
performGC = pure ()
