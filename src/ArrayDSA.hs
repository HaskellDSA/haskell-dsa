module ArrayDSA
    ( findClosestNumber,
      mergeAlternately,
      maxProfit
    ) where

import Data.List (maximumBy)
import Data.Ord  (comparing)

findClosestNumber :: [Int] -> Int
findClosestNumber =
  maximumBy (comparing key)
  where
    key x = (-abs x, x)

mergeAlternately :: String -> String -> String
mergeAlternately (x:xs) (y:ys) = x : y : mergeAlternately xs ys
mergeAlternately xs     ys     = xs ++ ys

maxProfit :: [Int] -> Int
maxProfit prices =
  maximum (0 : zipWith (-) prices mins)
  where
    mins = scanl1 min prices
