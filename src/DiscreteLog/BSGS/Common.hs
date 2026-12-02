{-# LANGUAGE BangPatterns #-}
module DiscreteLog.BSGS.Common (Search, prepare, forceSearch, searchRange, giantCount) where

import Control.DeepSeq (rnf)
import qualified Data.Map.Strict as Map
import DiscreteLog.Modular (ceilingSqrt, modInverse, modPow)
import DiscreteLog.Types (Problem, base, target, modulus)

data Search = Search !Integer !Integer !Integer !Integer !Integer !(Map.Map Integer Integer)

-- Finish the shared immutable table before any worker starts reading it.
forceSearch :: Search -> ()
forceSearch (Search p bound width h inverse table) =
  rnf (p, bound, width, h, inverse, table)

prepare :: Problem -> Search
prepare problem = Search p bound width (target problem) inverse table
  where
    p = modulus problem
    bound = p - 1
    width = require (ceilingSqrt bound)
    inverse = require (modPow (base problem) width p >>= (`modInverse` p))
    table = build 0 1 Map.empty
    build !j !value !entries
      | j >= width = entries
      | otherwise = build (j + 1) (value * base problem `mod` p)
          (Map.insertWith min value j entries)

-- These operations cannot fail for a validated Problem.
require :: Maybe a -> a
require (Just value) = value
require Nothing = error "Internal invariant violated: validated BSGS parameters"

giantCount :: Search -> Integer
giantCount (Search _ bound width _ _ _) = (bound + width - 1) `div` width

-- Inclusive range. Increasing i and minimum stored j guarantee minimum x.
searchRange :: Search -> Integer -> Integer -> Maybe Integer
searchRange search@(Search p bound width h inverse table) start end
  | start < 0 || start > end || start >= giantCount search = Nothing
  | otherwise = go start (h * require (modPow inverse start p) `mod` p)
  where
    go !i !gamma
      | i > end || i >= giantCount search = Nothing
      | otherwise = case Map.lookup gamma table of
          Just j | i * width + j < bound -> Just (i * width + j)
          _ -> go (i + 1) (gamma * inverse `mod` p)
