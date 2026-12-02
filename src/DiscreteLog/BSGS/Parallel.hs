module DiscreteLog.BSGS.Parallel (solveParallel) where

import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.DeepSeq (force)
import Control.Exception (evaluate, mask, onException, throwIO)
import Data.Maybe (catMaybes)
import DiscreteLog.BSGS.Common (prepare, forceSearch, giantCount, searchRange)
import DiscreteLog.Partition (Workers, partitionRanges)
import DiscreteLog.Types (Problem)

-- Each worker performs CPU work on its range. GHC capabilities (-N) determine
-- how many workers can run simultaneously on different cores.
solveParallel :: Workers -> Problem -> IO (Maybe Integer)
solveParallel workers problem = do
  let search = prepare problem
  evaluate (forceSearch search)
  mask $ \restore -> do
    let launch (start, end) = do
          result <- newEmptyMVar
          thread <- forkFinally
            (restore (evaluate (force (searchRange search start end))))
            (putMVar result)
          pure (thread, result)
    running <- mapM launch (partitionRanges workers (giantCount search))
    let collect = do
          results <- mapM (takeMVar . snd) running
          values <- mapM (either throwIO pure) results
          -- All ranges participate; completion order cannot change minimum x.
          pure $ case catMaybes values of
            [] -> Nothing
            xs -> Just (minimum xs)
    restore collect `onException` mapM_ (killThread . fst) running
