module ArrayDSA
    ( findClosestNumber
    ) where

findClosestNumber :: [Int] -> Int
findClosestNumber (x:xs) = foldl choose x xs
  where
    choose best cur
      | abs cur < abs best = cur
      | abs cur == abs best && cur > best = cur
      | otherwise = best
findClosestNumber [] =
  error "empty list"
