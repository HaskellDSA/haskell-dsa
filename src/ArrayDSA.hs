module ArrayDSA
    ( findClosestNumber,
      mergeAlternately,
      maxProfit,
      summaryRanges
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

summaryRanges :: [Int] -> [String]
summaryRanges = map render . runs
  where
    -- Split into maximal consecutive runs
    runs :: [Int] -> [(Int, Int)]
    runs []     = []
    runs (x:xs) = go x x xs
      where
        go start end [] = [(start, end)]
        go start end (y:ys)
          | y == end + 1 = go start y ys
          | otherwise    = (start, end) : go y y ys

    render :: (Int, Int) -> String
    render (a,b)
      | a == b    = show a
      | otherwise = show a ++ "->" ++ show b