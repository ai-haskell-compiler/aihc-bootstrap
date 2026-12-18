module GHC.Profiling.Eras where

-- The heap eras of GHC's profiling runtime (ghc-experimental). The
-- interpreter keeps none: the era is zero, as in GHC's runtime without
-- profiling, and AIHC then never increments it.

getUserEra :: IO Word
getUserEra = pure 0

incrementUserEra :: Word -> IO Word
incrementUserEra _ = pure 0

setUserEra :: Word -> IO ()
setUserEra _ = pure ()
