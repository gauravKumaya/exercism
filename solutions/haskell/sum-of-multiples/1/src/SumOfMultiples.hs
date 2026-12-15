module SumOfMultiples (sumOfMultiples) where

sumOfMultiples :: [Integer] -> Integer -> Integer
sumOfMultiples factors limit = go (limit-1) 0
    where
      go n acc
        | n < 1              = acc
        | hasValidFactor n   = go (n-1) (acc + n)
        | otherwise          = go (n-1) acc

      hasValidFactor x = any (\f -> f > 0 && x `mod` f == 0) factors
      