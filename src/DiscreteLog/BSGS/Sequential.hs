module DiscreteLog.BSGS.Sequential (solveSequential) where

import DiscreteLog.BSGS.Common (prepare, searchRange, giantCount)
import DiscreteLog.Types (Problem)

solveSequential :: Problem -> Maybe Integer
solveSequential problem = searchRange search 0 (giantCount search - 1)
  where search = prepare problem
