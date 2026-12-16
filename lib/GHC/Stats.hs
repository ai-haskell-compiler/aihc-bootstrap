module GHC.Stats where

-- The statistics of GHC's runtime. The interpreter keeps none, as GHC's
-- runtime without the option -T; AIHC then measures no live heap.

import Data.Word (Word32, Word64)

data RTSStats = RTSStats {major_gcs :: Word32, gc :: GCDetails}

data GCDetails = GCDetails {gcdetails_live_bytes :: Word64}

getRTSStatsEnabled :: IO Bool
getRTSStatsEnabled = pure False

getRTSStats :: IO RTSStats
getRTSStats = interpreterTodo "GHC.Stats.getRTSStats"

foreign import prim "interpreterTodo" interpreterTodo :: String -> a
