module Main (main) where

import Control.Monad (forM_, unless)
import Control.Exception (SomeException, try)
import DiscreteLog.Benchmark (measure)
import Data.List (find)
import DiscreteLog.BSGS.Sequential (solveSequential)
import DiscreteLog.BSGS.Parallel (solveParallel)
import DiscreteLog.Input (Command (..), parseCommand, parseWorkers, parseProblem)
import DiscreteLog.Partition (makeWorkers, workerCount, partitionRanges)
import DiscreteLog.Modular (modPow, modInverse, ceilingSqrt)
import DiscreteLog.Types (ValidationError (..), validateProblem)
import System.Exit (die)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual = unless (expected == actual)
  (die (label ++ ": expected " ++ show expected ++ ", got " ++ show actual))

checkSolution :: Integer -> Integer -> Integer -> Maybe Integer -> IO ()
checkSolution g h p expected = case validateProblem g h p of
  Left err -> die ("Unexpected validation error: " ++ show err)
  Right problem -> do
    assertEqual (show (g, h, p)) expected (solveSequential problem)
    forM_ [1,2,3,8] $ \n -> case makeWorkers n of
      Left err -> die err
      Right workers -> do
        actual <- solveParallel workers problem
        assertEqual ("Parallel " ++ show (n,g,h,p)) expected actual

main :: IO ()
main = do
  (measured, seconds) <- measure (pure (Just (42 :: Integer)))
  assertEqual "Measured value" (Just 42) measured
  unless (seconds >= 0) (die "Negative elapsed time")
  forced <- try (measure (pure (Just (error "Lazy result was forced" :: Integer))))
    :: IO (Either SomeException (Maybe Integer, Double))
  case forced of
    Left _ -> pure ()
    Right _ -> die "Benchmark failed to force the nested result"
  case parseProblem ["2","8","13"] of
    Left err -> die err
    Right problem -> assertEqual "Sequential benchmark command"
      (Right (BenchmarkSequential problem))
      (parseCommand ["benchmark","sequential","2","8","13"])
  assertEqual "Interactive command" (Right Interactive) (parseCommand [])
  forM_ ["0", "-1", "bad", "1.5", show (toInteger (maxBound :: Int)+1)] $ \s ->
    case parseWorkers s of
      Left _ -> pure ()
      Right _ -> die ("Accepted invalid worker count: " ++ s)
  forM_ [0,-1,minBound] $ \n -> case makeWorkers n of
    Left _ -> pure ()
    Right _ -> die "Accepted nonpositive worker count"
  case parseWorkers "3" of
    Left err -> die err
    Right workers -> do
      assertEqual "Worker parsing" 3 (workerCount workers)
      assertEqual "Parallel command"
        (Parallel workers <$> parseProblem ["2","8","13"])
        (parseCommand ["parallel","3","2","8","13"])
      assertEqual "Parallel benchmark command"
        (BenchmarkParallel workers <$> parseProblem ["2","8","13"])
        (parseCommand ["benchmark","parallel","3","2","8","13"])
  forM_ [["parallel","0","2","8","13"], ["parallel","2"], ["extra"]] $ \args ->
    case parseCommand args of
      Left _ -> pure ()
      Right _ -> die "Accepted malformed command"
  forM_ [1,2,3,8,100,maxBound] $ \n -> case makeWorkers n of
    Left err -> die err
    Right workers -> forM_ [0..25] $ \total -> do
      let ranges = partitionRanges workers total
      assertEqual "Range coverage" [0..total-1] (concatMap (\(a,b) -> [a..b]) ranges)
      unless (all (\(a,b) -> a <= b) ranges) (die "Empty partition")
      unless (toInteger (length ranges) <= min (toInteger n) total)
        (die "Too many partitions")
      let sizes = map (\(a,b) -> b-a+1) ranges
      unless (null sizes || maximum sizes - minimum sizes <= 1)
        (die "Unbalanced partitions")
  checkSolution 2 8 13 (Just 3)
  checkSolution 5 17 23 (Just 7)
  checkSolution 2 1 13 (Just 0)
  checkSolution 1 1 7 (Just 0)
  checkSolution 1 2 7 Nothing
  checkSolution 1 1 2 (Just 0)
  checkSolution 4 2 7 (Just 2)
  checkSolution 4 3 7 Nothing
  checkSolution 2 6 11 (Just 9)
  forM_ [(2,1,1,ModulusTooSmall), (2,1,0,ModulusTooSmall),
         (2,1,-7,ModulusTooSmall), (2,1,9,ModulusNotPrime),
         (2,1,4,ModulusNotPrime), (0,1,7,BaseOutOfRange),
         (-1,1,7,BaseOutOfRange), (7,1,7,BaseOutOfRange),
         (2,0,7,TargetOutOfRange), (2,-1,7,TargetOutOfRange),
         (2,7,7,TargetOutOfRange)] $ \(g,h,p,err) ->
    assertEqual "Validation" (Left err) (validateProblem g h p)
  forM_ [[], ["2"], ["2","8","13","extra"], ["bad","8","13"],
         ["2","8.5","13"], ["2","8","9"]] $ \args ->
    case parseProblem args of
      Left _ -> pure ()
      Right _ -> die ("Accepted invalid input: " ++ show args)
  assertEqual "Valid CLI input" (validateProblem 2 8 13) (case parseProblem ["2","8","13"] of
    Right p -> Right p
    Left _ -> Left ModulusTooSmall)
  assertEqual "Modular power" (Just 8) (modPow 2 3 13)
  assertEqual "Zero exponent" (Just 1) (modPow 9 0 7)
  assertEqual "Modulus one" (Just 0) (modPow 9 0 1)
  assertEqual "Negative base" (Just 3) (modPow (-2) 3 11)
  assertEqual "Invalid exponent" Nothing (modPow 2 (-1) 7)
  assertEqual "Invalid modulus" Nothing (modPow 2 3 0)
  assertEqual "Inverse" (Just 5) (modInverse 3 7)
  assertEqual "Negative inverse" (Just 2) (modInverse (-3) 7)
  assertEqual "No inverse" Nothing (modInverse 2 4)
  assertEqual "Invalid inverse modulus" Nothing (modInverse 1 1)
  assertEqual "Negative square root" Nothing (ceilingSqrt (-1))
  forM_ [0..1000] $ \n -> case ceilingSqrt n of
    Just r -> unless (r*r >= n && (r == 0 || (r-1)*(r-1) < n))
      (die ("Incorrect square root: " ++ show n))
    Nothing -> die "Missing square root"
  let large = 10^(30 :: Int) :: Integer
  forM_ [(large*large-1,large), (large*large,large), (large*large+1,large+1)] $ \(n,r) ->
    assertEqual "Large exact square root" (Just r) (ceilingSqrt n)
  let primes = [2,3,5,7,11,13,17,19,23,29,31,37,41,43]
  forM_ primes $ \p -> forM_ [1..p-1] $ \g -> forM_ [1..p-1] $ \h -> do
    -- Direct powers deliberately avoid the production modular arithmetic.
    let expected = find (\x -> g^x `mod` p == h) [0..p-2]
    checkSolution g h p expected
  let count = sum [(p-1)*(p-1) | p <- primes]
  putStrLn ("All tests passed, including " ++ show count
    ++ " exhaustive cases for sequential search and each of 4 parallel worker counts.")
