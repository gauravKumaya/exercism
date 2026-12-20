module Anagram (anagramsFor) where

import Data.List (sort)
import Data.Char (toLower)

isAnagram :: String -> String -> Bool
isAnagram str1 str2 =  
  normalized str1 /= normalized str2 && 
  sort (normalized str1) == sort (normalized str2)
    where
      normalized = map toLower

anagramsFor :: String -> [String] -> [String]
anagramsFor xs xss = filter (isAnagram xs) xss
