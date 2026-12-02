module DiscreteLog.Benchmark (measure) where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import GHC.Clock (getMonotonicTimeNSec)
import System.Mem (performGC)

-- Time completed work, not merely construction of a lazy result. Every CLI
-- benchmark runs once in a fresh process; validation and printing are excluded.
measure :: NFData a => IO a -> IO (a, Double)
measure action = do
  performGC
  start <- getMonotonicTimeNSec
  result <- action >>= evaluate . force
  end <- getMonotonicTimeNSec
  pure (result, fromIntegral (end - start) / 1e9)
