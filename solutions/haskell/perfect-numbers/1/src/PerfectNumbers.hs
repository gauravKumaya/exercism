module PerfectNumbers (classify, Classification(..)) where

data Classification = Deficient | Perfect | Abundant 
  deriving (Eq, Show)

classify :: Int -> Maybe Classification
classify n
  | n <= 0      = Nothing
  | sumVal < n = Just Deficient
  | sumVal > n = Just Abundant
  | otherwise  = Just Perfect
  where
    sumVal = sum (filter (\x -> n `mod` x == 0) [1..n-1])
    
  
