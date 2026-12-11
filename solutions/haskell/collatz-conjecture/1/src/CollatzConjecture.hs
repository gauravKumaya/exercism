module CollatzConjecture (collatz) where

collatz :: Integer -> Maybe Integer
collatz n 
  | n <= 0    = Nothing
  | otherwise = Just (go n 0)
      where 
        go 1 acc = acc
        go n acc 
          | even n    = go (n `div` 2) (acc + 1)
          | otherwise = go (3 * n + 1) (acc + 1)
