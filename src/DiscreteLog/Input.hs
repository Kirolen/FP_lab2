module DiscreteLog.Input (Command (..), parseCommand, parseWorkers, parseProblem, usage) where

import DiscreteLog.Partition (Workers, makeWorkers)
import DiscreteLog.Types (Problem)
import DiscreteLog.Validation (validateProblem, describeError)
import Text.Read (readMaybe)

usage :: String
usage = unlines
  [ "Usage: discrete-log [<g> <h> <prime-modulus>]"
  , "       discrete-log parallel <workers> <g> <h> <prime-modulus>"
  , "       discrete-log benchmark sequential <g> <h> <prime-modulus>"
  , "       discrete-log benchmark parallel <workers> <g> <h> <prime-modulus>"
  , "Run without arguments for interactive input."
  ]

data Command = Interactive | Sequential Problem | Parallel Workers Problem
  | BenchmarkSequential Problem | BenchmarkParallel Workers Problem
  deriving (Eq, Show)

parseCommand :: [String] -> Either String Command
parseCommand [] = Right Interactive
parseCommand ["benchmark", "sequential", g, h, p] = BenchmarkSequential <$> parseProblem [g,h,p]
parseCommand ["benchmark", "parallel", n, g, h, p] = BenchmarkParallel <$> parseWorkers n <*> parseProblem [g,h,p]
parseCommand ["parallel", n, g, h, p] = Parallel <$> parseWorkers n <*> parseProblem [g,h,p]
parseCommand args@[_,_,_] = Sequential <$> parseProblem args
parseCommand _ = Left usage

parseWorkers :: String -> Either String Workers
parseWorkers s = case readMaybe s :: Maybe Integer of
  Nothing -> Left ("Invalid worker count: " ++ s)
  Just n
    | n > toInteger (maxBound :: Int) -> Left "Worker count is too large."
    | n <= 0 -> Left "Worker count must be positive."
    | otherwise -> makeWorkers (fromInteger n)

parseProblem :: [String] -> Either String Problem
parseProblem [gText, hText, pText] = do
  g <- number gText
  h <- number hText
  p <- number pText
  either (Left . describeError) Right (validateProblem g h p)
  where
    number s = maybe (Left ("Invalid integer: " ++ s)) Right (readMaybe s)
parseProblem _ = Left usage
