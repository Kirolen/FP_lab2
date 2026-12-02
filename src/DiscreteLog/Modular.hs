{-# LANGUAGE BangPatterns #-}
module DiscreteLog.Modular (modPow, modInverse, ceilingSqrt) where

-- Invalid arithmetic arguments are represented explicitly.
modPow :: Integer -> Integer -> Integer -> Maybe Integer
modPow b e m
  | e < 0 || m <= 0 = Nothing
  | otherwise = Just (go (1 `mod` m) (b `mod` m) e)
  where
    go !acc !_ 0 = acc
    go !acc !factor !power =
      go (if odd power then acc * factor `mod` m else acc)
         (factor * factor `mod` m) (power `div` 2)

modInverse :: Integer -> Integer -> Maybe Integer
modInverse a m
  | m <= 1 = Nothing
  | otherwise = case egcd (a `mod` m) m of
      (1, x, _) -> Just (x `mod` m)
      _ -> Nothing
  where
    egcd 0 b = (b, 0, 1)
    egcd b c = let (d, x, y) = egcd (c `mod` b) b
              in (d, y - (c `div` b) * x, x)

-- Integer binary search avoids rounding errors from floating point conversion.
ceilingSqrt :: Integer -> Maybe Integer
ceilingSqrt n
  | n < 0 = Nothing
  | otherwise = Just (go 0 n)
  where
    go lo hi
      | lo >= hi = lo
      | mid * mid >= n = go lo mid
      | otherwise = go (mid + 1) hi
      where mid = (lo + hi) `div` 2
