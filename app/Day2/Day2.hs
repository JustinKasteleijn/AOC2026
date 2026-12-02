{-# LANGUAGE InstanceSigs #-}

module Day2.Day2 where

import Data.List

data Color
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Show, Eq, Bounded, Ord)

instance Enum Color where
  fromEnum :: Color -> Int
  fromEnum Red    = 1
  fromEnum Orange = 2
  fromEnum Yellow = 3
  fromEnum Green  = 4
  fromEnum Blue   = 5
  fromEnum Violet = 6

  toEnum :: Int -> Color
  toEnum 1 = Red
  toEnum 2 = Orange
  toEnum 3 = Yellow
  toEnum 4 = Green
  toEnum 5 = Blue
  toEnum 6 = Violet
  toEnum _ = error "undefined color"

toColor :: Char -> Color
toColor 'r' = Red
toColor 'o' = Orange
toColor 'y' = Yellow
toColor 'g' = Green
toColor 'b' = Blue
toColor 'v' = Violet
toColor _   = error "undefined color"

distance :: Color -> Color -> Int
distance x y
  | x == y = fromEnum (maxBound :: Color)
  | otherwise =
      let n  = fromEnum (maxBound :: Color)
          x' = fromEnum x
          y' = fromEnum y
       in (y' - x') `mod` n


solve1 :: IO ()
solve1 = do
  content <- readFile "app/Day2/input.txt"
  let input = map toColor (init content)
  print $ sum $ zipWith distance (Red : input) input


solve2 :: IO ()
solve2 = do
  content <- readFile "app/Day2/input.txt"
  let input = sortOn (negate . fromEnum) (map toColor (init ('r' : content)))
  print $ sum $ zipWith distance input (tail input)
