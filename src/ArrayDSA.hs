module ArrayDSA
    ( findClosestNumber
    ) where

import Data.List (maximumBy)
import Data.Ord  (comparing)

findClosestNumber :: [Int] -> Int
findClosestNumber =
  maximumBy (comparing key)
  where
    key x = (-abs x, x)
