module DiscreteLog.Types
  ( Problem, base, target, modulus, ValidationError (..), validateProblem
  ) where

data Problem = Problem
  { base :: Integer
  , target :: Integer
  , modulus :: Integer
  } deriving (Eq, Show)

data ValidationError
  = ModulusTooSmall
  | ModulusNotPrime
  | BaseOutOfRange
  | TargetOutOfRange
  deriving (Eq, Show)

-- The constructor stays private; every public Problem satisfies these checks.
validateProblem :: Integer -> Integer -> Integer -> Either ValidationError Problem
validateProblem g h p
  | p < 2 = Left ModulusTooSmall
  | not (isPrime p) = Left ModulusNotPrime
  | g < 1 || g >= p = Left BaseOutOfRange
  | h < 1 || h >= p = Left TargetOutOfRange
  | otherwise = Right (Problem g h p)

-- Exact trial division. Validation is intentionally separate from search timing.
isPrime :: Integer -> Bool
isPrime n
  | n == 2 = True
  | even n = False
  | otherwise = go 3
  where
    go d
      | d * d > n = True
      | n `mod` d == 0 = False
      | otherwise = go (d + 2)
