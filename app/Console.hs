module Console (readCommand) where

import DiscreteLog.Input (Command (..), parseProblem, parseWorkers)
import System.Exit (die)
import System.IO (hFlush, isEOF, stdout)

prompt :: String -> IO String
prompt label = do
  putStr label
  hFlush stdout
  ended <- isEOF
  if ended then die "Input ended before all parameters were supplied." else getLine

readCommand :: IO Command
readCommand = do
  putStrLn "Discrete logarithm solver"
  problem <- readProblem
  chooseMode problem
  where
    readProblem = do
      g <- prompt "Base g: "
      h <- prompt "Target h: "
      p <- prompt "Prime modulus p: "
      case parseProblem [g,h,p] of
        Left err -> putStrLn ("Error: " ++ err ++ " Please enter the parameters again.") >> readProblem
        Right problem -> pure problem
    chooseMode problem = do
      mode <- prompt "Mode (1 = sequential, 2 = parallel): "
      case mode of
        "1" -> pure (Sequential problem)
        "2" -> Parallel <$> readWorkers <*> pure problem
        _ -> putStrLn "Error: enter 1 or 2." >> chooseMode problem
    readWorkers = do
      value <- prompt "Worker count: "
      case parseWorkers value of
        Left err -> putStrLn ("Error: " ++ err) >> readWorkers
        Right workers -> pure workers
