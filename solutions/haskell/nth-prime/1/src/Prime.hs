module Prime (nth) where

isPrime :: Int -> Bool
isPrime x
  | x < 2 = False
  | otherwise = all (\d -> x `mod` d /= 0) [2..floor (sqrt (fromIntegral x))]

nth :: Int -> Maybe Integer
nth n
  | n < 1       = Nothing
  | otherwise   = Just $ fromIntegral $ last $ take n $ filter isPrime [2..]
