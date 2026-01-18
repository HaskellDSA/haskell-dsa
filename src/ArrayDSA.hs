module ArrayDSA
    ( findClosestNumber,
      maxProfit
    ) where

import Data.List (maximumBy)
import Data.Ord  (comparing)

findClosestNumber :: [Int] -> Int
findClosestNumber =
  maximumBy (comparing key)
  where
    key x = (-abs x, x)

maxProfit :: [Int] -> Int
maxProfit prices =
  maximum (0 : zipWith (-) prices mins)
  where
    mins = scanl1 min prices
