module DiscreteLog.Partition
  ( Workers, makeWorkers, workerCount, partitionRanges ) where

newtype Workers = Workers Int deriving (Eq, Show)

makeWorkers :: Int -> Either String Workers
makeWorkers n
  | n <= 0 = Left "Worker count must be positive."
  | otherwise = Right (Workers n)

workerCount :: Workers -> Int
workerCount (Workers n) = n

-- Balanced, nonempty, inclusive ranges covering [0 .. total-1] exactly once.
-- There are never more tasks than elements, even for a large worker request.
partitionRanges :: Workers -> Integer -> [(Integer, Integer)]
partitionRanges (Workers requested) total
  | total <= 0 = []
  | otherwise = [(boundary i, boundary (i+1)-1) | i <- [0..count-1]]
  where
    count = min (toInteger requested) total
    boundary i = i * total `div` count
