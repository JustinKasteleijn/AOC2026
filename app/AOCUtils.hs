{-# LANGUAGE ScopedTypeVariables #-}

module AOCUtils where

import           Data.List (nub)

windows :: [a] -> [(a,a)]
windows xs = zip xs (tail xs)

hasNoDups :: forall a. Eq a => [a] -> Bool
hasNoDups = f []
  where
    f :: Eq a => [a] -> [a] -> Bool
    f _ []       = True
    f acc (x:xs) = x `notElem` acc
                 && f (x : acc) xs

atMostOne :: Eq a => [a] -> Bool
atMostOne []     = True
atMostOne (x:xs) = all (== x) xs
