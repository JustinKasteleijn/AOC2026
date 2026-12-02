{-# LANGUAGE InstanceSigs #-}

module Day2.Day2 where

import           Control.Applicative       hiding (many, some)
import           Data.List
import           Parser
import           ParserJourney.ParserError (ParseError)
import           Part                      (Part (Part1, Part2))
import           Prelude                   hiding (lines)

data Color
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Show, Eq, Bounded, Ord, Enum)

distance :: Color -> Color -> Int
distance x y
  | x == y = fromEnum (maxBound :: Color) + 1
  | otherwise =
      let n  = fromEnum (maxBound :: Color) + 1
          x' = fromEnum x
          y' = fromEnum y
       in (y' - x') `mod` n

pColor :: Monad m => ParserT String ParseError m Color
pColor = (Red <$ char 'r')
         <|> (Orange <$ char 'o')
         <|> (Yellow <$ char 'y')
         <|> (Green <$ char 'g')
         <|> (Blue <$ char 'b')
         <|> (Violet <$ char 'v')

parseDay2 :: FilePath -> IO [Color]
parseDay2 file = fst
  <$> parseFile (some pColor <* newline <* eof) file

solve :: Part -> IO ()
solve part = do
  inp <- parseDay2 "app/Day2/input.txt"
  let inp' = case part of
             Part1 -> Red : inp
             Part2 -> sortOn (negate . fromEnum) (Red : inp)
  print $ sum $ zipWith distance inp' (tail inp')


-- solve2 :: IO ()
-- solve2 = do
--   content <- readFile "app/Day2/input.txt"
--   let input = sortOn (negate . fromEnum) (map toColor (init ('r' : content)))
--   print $ sum $ zipWith distance input (tail input)
