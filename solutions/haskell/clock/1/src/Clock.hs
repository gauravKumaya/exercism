module Clock (addDelta, fromHourMin, toString) where

import Text.Printf (printf)

data Clock = Clock Int Int
  deriving Eq

fromHourMin :: Int -> Int -> Clock
fromHourMin hour min = Clock ((hour + (min `div` 60)) `mod` 24) (min `mod` 60)

toString :: Clock -> String
toString (Clock hr min) = printf "%02d:%02d" hr min

addDelta :: Int -> Int -> Clock -> Clock
addDelta hour min (Clock h m) = fromHourMin (hour + h) (min + m)
