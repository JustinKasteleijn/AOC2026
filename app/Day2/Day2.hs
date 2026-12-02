{-# LANGUAGE ScopedTypeVariables #-}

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
  deriving (Show, Eq, Bounded, Enum)

distance
  :: forall a. (Bounded a, Eq a, Enum a)
  => a
  -> a
  -> Int
distance x y
  | x == y    = n
  | otherwise = (fromEnum y - fromEnum x) `mod` n
 where
   n = fromEnum (maxBound :: a) + 1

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
